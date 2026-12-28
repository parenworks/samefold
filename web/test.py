#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
# SPDX-FileCopyrightText: 2026 Glenn Thompson
"""Two real services and a real browser. Run bin/build first, then
uv run --no-project --with playwright python web/test.py [FOLDER-FOR-PICTURES]"""
import http.client
import json
import os
import random
import shutil
import socket
import subprocess
import sys
import tempfile
import time
from pathlib import Path

from playwright.sync_api import expect, sync_playwright

PROGRAM = Path(__file__).resolve().parent.parent / "build/samefold"
PICTURES = Path(sys.argv[1]) if len(sys.argv) > 1 else None
top = Path(tempfile.mkdtemp(prefix="samefold-web-"))
base = random.randrange(30000, 50000)
PASSWORD = "correct horse battery"
checks = 0


def check(true, what):
    global checks
    checks += 1
    assert true, what


class Service:
    def __init__(self, name, number):
        self.name, self.port, self.home = name, base + number * 10, top / name
        self.env = dict(os.environ, SAMEFOLD_HOME=str(self.home))
        self.start()
        self.ask("rename", name=name)
        self.ask("tell-me", on=False)  # Not on the desktop of whoever runs this.

    def start(self):
        self.process = subprocess.Popen([PROGRAM, "service", str(self.port)], env=self.env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        for _ in range(100):
            if (self.home / "control").exists():
                return
            time.sleep(.1)

    def stop(self):
        self.process.terminate()
        self.process.wait(20)

    def ask(self, what, **fields):
        with socket.socket(socket.AF_UNIX) as s:
            s.connect(str(self.home / "control"))
            s.sendall(json.dumps({"do": what, **fields}).encode() + b"\n")
            return json.loads(s.makefile().readline())

    def http(self, method, path, body=None, key=None, host=None, **headers):
        connection = http.client.HTTPConnection("127.0.0.1", self.port + 1, timeout=10)
        connection.putrequest(method, path, skip_host=True)
        data = json.dumps(body).encode() if body is not None else None
        for name, value in {"Host": host or f"localhost:{self.port + 1}", **({"Authorization": "Bearer " + key} if key else {}),
                            **({"Content-Type": "application/json", "Content-Length": str(len(data))} if data else {}),
                            **{k.replace("_", "-"): v for k, v in headers.items()}}.items():
            connection.putheader(name, value)
        connection.endheaders(data)
        reply = connection.getresponse()
        content = reply.read()
        connection.close()
        return reply.status, content, reply.headers


def until(what, true, seconds=25):
    for _ in range(seconds * 5):
        if true():
            return
        time.sleep(.2)
    raise AssertionError("Not in time: " + what)


def security(a):
    try:
        a.http("GET", "/")
        raise AssertionError("The page is on before anyone asked for it.")
    except ConnectionRefusedError:
        pass
    check("password" in a.ask("web", on=True)["error"], "no password")
    check("ten" in a.ask("web", on=True, password="short")["error"], "a short password")
    status = a.ask("web", on=True, password=PASSWORD)
    check(status["addresses"] == [f"http://localhost:{a.port + 1}/"], status)
    listening = subprocess.run(["ss", "-Hlnt", f"sport = :{a.port + 1}"], capture_output=True, text=True).stdout.split("\n")[:-1]
    check(len(listening) == 1 and "127.0.0.1" in listening[0], listening)
    check(PASSWORD not in (a.home / "settings.json").read_text(), "the password is not stored")
    code, page, headers = a.http("GET", "/")
    check(code == 200 and b"<title>Samefold" in page, "the page")
    check("default-src 'none'" in headers["Content-Security-Policy"] and headers["X-Content-Type-Options"] == "nosniff", headers)
    check(headers["Set-Cookie"] is None, "no cookies")
    for method, path in (("POST", "/ask"), ("GET", "/states"), ("GET", "/content?folder=x&name=y"), ("POST", "/log-out")):
        for key in (None, "0" * 64, "x"):
            check(a.http(method, path, {"do": "state"} if method == "POST" else None, key=key)[0] == 401, path)
    for bad in ("evil.example", "evil.example:80", "localhost.evil.example", "127.0.0.1.evil.example", "", "8.8.8.8", "a.b"):
        check(a.http("GET", "/", host=bad or " ")[0] in (400, 421), bad)
        check(a.http("POST", "/log-in", {"password": PASSWORD}, host=bad or " ")[0] in (400, 421), bad)
    check(a.http("POST", "/log-in", {"password": PASSWORD}, Origin="http://evil.example")[0] == 403, "another origin")
    check(a.http("POST", "/log-in", {"password": PASSWORD}, Origin="http://localhost:9999")[0] == 403, "another port")
    code, reply, _ = a.http("POST", "/log-in", {"password": PASSWORD}, Origin=f"http://localhost:{a.port + 1}")
    key = json.loads(reply)["key"]
    check(code == 200 and len(key) == 64 and key not in (a.home / "settings.json").read_text(), "a key, which is not stored")
    check(json.loads(a.http("POST", "/ask", {"do": "state"}, key=key)[1])["device"]["name"] == a.name, "logged in")
    for what in ("web", "follow"):
        check(a.http("POST", "/ask", {"do": what, "on": False}, key=key)[0] == 403, what)
    for body in ([1], "x", 5):
        check(a.http("POST", "/ask", body, key=key)[0] == 400, body)
    check(a.http("POST", "/ask", {"do": "state", "x": "y" * 70000}, key=key)[0] == 400, "a long request")
    check(a.http("GET", "/ask", key=key)[0] == 405, "the wrong method")
    for path in ("/../settings.json", "/%2e%2e/settings.json", "/settings.json", "/device.key", "//etc/passwd", "/app.js/x"):
        check(a.http("GET", path, key=key)[0] in (400, 404), path)
    for _ in range(4):
        check(a.http("POST", "/log-in", {"password": "wrong password"})[0] == 401, "a wrong password")
    a.http("POST", "/log-in", {"password": "wrong password"})
    code, reply, _ = a.http("POST", "/log-in", {"password": PASSWORD})
    check(code == 400 and b"Too many" in reply, "even the right one has to wait")
    time.sleep(3)
    check(a.http("POST", "/log-in", {"password": PASSWORD})[0] == 200, "after the wait")
    a.stop()
    a.start()
    check(a.http("POST", "/ask", {"do": "state"}, key=key)[0] == 200, "still logged in after a restart")
    a.http("POST", "/log-out", {}, key=key)
    check(a.http("POST", "/ask", {"do": "state"}, key=key)[0] == 401, "logged out")
    key = json.loads(a.http("POST", "/log-in", {"password": PASSWORD})[1])["key"]
    a.ask("web", password=PASSWORD + "!")
    check(a.http("POST", "/ask", {"do": "state"}, key=key)[0] == 401, "a new password logs everyone out")
    a.ask("web", password=PASSWORD)


def content(a, folder):
    files = Path(folder)
    (files / "page.html").write_text("<script>alert(1)</script>")
    (files / "drawing.svg").write_text("<svg xmlns='http://www.w3.org/2000/svg'/>")
    os.symlink("/etc/passwd", files / "link.txt")
    key = json.loads(a.http("POST", "/log-in", {"password": PASSWORD})[1])["key"]
    number = a.ask("state")["folders"][0]["id"]
    get = lambda name: a.http("GET", f"/content?folder={number}&name={name}", key=key)
    for name in ("page.html", "drawing.svg"):
        code, _, headers = get(name)
        check(code == 200 and headers["Content-Type"] == "application/octet-stream" and headers["Content-Disposition"] == "attachment", headers)
    check(get("harbour.png")[2]["Content-Type"] == "image/png", "a picture")
    for name in ("link.txt", "../a/device.key", ".samefold/record", "%2Fetc%2Fpasswd", "nothing.txt", "left%7E"):
        check(get(name)[0] == 400, name)


def browse(a, b, files, copy):
    with sync_playwright() as play:
        browser = play.chromium.launch(executable_path=shutil.which("chromium") or shutil.which("google-chrome-stable"))
        context = browser.new_context(viewport={"width": 1360, "height": 850}, color_scheme="dark")
        context.grant_permissions(["notifications"], origin=f"http://localhost:{a.port + 1}")
        page = context.new_page()
        # Headless pages always have the focus and show nothing, so keep what would be shown.
        page.add_init_script("""window.shown = []; document.hasFocus = () => false
            window.Notification = class { static permission = "granted"; static requestPermission = async () => "granted"
                constructor(title, more) { shown.push([title, more.body]); window.notice = this } close() {} }""")
        faults = []
        page.on("pageerror", lambda error: faults.append(str(error)))
        page.on("console", lambda message: faults.append(message.text) if message.type == "error" and "401" not in message.text else None)

        def picture(name):
            if PICTURES:
                page.wait_for_timeout(250)
                page.screenshot(path=PICTURES / f"web-{name}.png")

        def click(name, **more):
            page.get_by_role("button", name=name, exact=True, **more).last.click()

        def see(text):
            expect(page.get_by_text(text).filter(visible=True).first).to_be_visible(timeout=25000)

        page.goto(f"http://localhost:{a.port + 1}/")
        see("Log in to Samefold")
        picture("log-in")
        page.get_by_label("Password").fill("not this one")
        page.keyboard.press("Enter")
        see("That is not the password.")
        page.get_by_label("Password").fill(PASSWORD)
        page.keyboard.press("Enter")
        see("Welcome to Samefold")
        picture("welcome")
        click("Join a device")
        see("Type its address")
        until("waiting", lambda: (a.ask("state")["pairing"] or {}).get("phase") == "waiting")
        b.ask("pair", address=f"127.0.0.1:{a.port}")
        see("Do these numbers match?")
        code = b.ask("state")["pairing"]["code"]
        see(code[:3] + " " + code[3:])
        picture("digits")
        b.ask("pair-answer", match=True)
        click("They match")
        see("Other is added")
        click("Done")
        see("Connected now")

        page.locator(".rail").get_by_role("button", name="Add a folder").first.click()
        see("Pick a folder on")
        # Walk there through the folders, as a person would.
        page.locator("#place").wait_for()
        for part in ["Up one folder"] * len(Path.home().relative_to("/").parts):
            page.locator("dialog .pick", has_text=part).first.click()
            page.wait_for_timeout(200)
        for part in files.relative_to("/").parts:
            page.locator("dialog .pick").get_by_text(part, exact=True).click()
            page.wait_for_timeout(200)
        expect(page.locator("#place")).to_have_value(str(files))
        picture("add-folder")
        page.locator("dialog").get_by_role("button", name="Share it").click()
        see("Who should have Files?")
        page.locator("dialog").get_by_role("switch", name="Other").click()
        see("Waiting for Other to accept it")
        picture("who")
        click("Done")
        see("What crosses")
        until("an offer", lambda: b.ask("state")["offers"])
        offer = b.ask("state")["offers"][0]
        b.ask("accept", folder=offer["folder"], device=offer["device"], path=str(copy))
        see("Has the same files")
        picture("folder")
        until("the files", lambda: (copy / "plan.org").exists() and (copy / "harbour.png").exists())
        check(not (copy / "left~").exists(), "clutter is left out")
        content(a, files)

        click("Settings")
        see("Tell me in this browser")
        picture("settings")
        page.get_by_role("switch", name="Tell me in this browser").click()
        expect(page.get_by_role("switch", name="Tell me in this browser")).to_be_checked()
        page.locator("#own").fill("Desk")
        click("Done")
        until("the name", lambda: a.ask("state")["device"]["name"] == "Desk")
        a.ask("rename", name="Laptop")

        a.ask("pause", on=True)
        click("Home")
        see("Nothing is moving for now.")
        (files / "plan.org").write_text("# Plan\nWater the <b>figs</b>\nMine\n")
        (copy / "plan.org").write_text("# Plan\nWater the <b>figs</b>\nTheirs\n")
        time.sleep(7)
        click("Resume")
        see("plan.org was changed on two devices")
        picture("home")
        until("a notice", lambda: page.evaluate("shown.length") == 1)
        check(page.evaluate("shown[0][0]") == "plan.org was changed on two devices", "a notice")
        expect(page).to_have_title("(1) Samefold")
        page.evaluate("notice.onclick()")
        see("Which version do you want?")
        see("Water the <b>figs</b>")
        expect(page.locator(".version .changed")).to_have_count(2)
        picture("choice")
        page.locator(".version", has_text="Theirs").get_by_role("button", name="Use this one").click()
        see("Done. The other version is kept for 30 days.")
        until("one version", lambda: (files / "plan.org").read_text() == (copy / "plan.org").read_text() and "Theirs" in (files / "plan.org").read_text())

        page.locator(".change", has_text="harbour.png").click()
        expect(page.locator(".picture")).to_be_visible(timeout=10000)
        picture("picture")
        with page.expect_download() as got:
            click("Download")
        check(Path(got.value.path()).read_bytes() == (files / "harbour.png").read_bytes(), "the download")
        (copy / "harbour.png").unlink()
        see("Removed on Other")
        click("Restore")
        until("the restored file", lambda: (copy / "harbour.png").exists())
        see("Restored.")

        page.goto(f"http://localhost:{a.port + 1}/#/rules/" + a.ask("state")["folders"][0]["id"])
        see("Leaving a file out never deletes it")
        page.locator("#rule").press_sequentially("*.png")
        see("This would leave out 1 file")
        picture("rules")
        expect(page.locator("#rule")).to_be_focused()
        page.keyboard.press("Enter")
        see("harbour.png")
        until("the list on the other side", lambda: "*.png" in (copy / ".samefoldignore").read_text())
        check((copy / "harbour.png").exists(), "nothing was deleted")
        click("Remove *.png")
        page.get_by_role("switch", name="Git's own folders").click()
        until("a group", lambda: ".git/" in (copy / ".samefoldignore").read_text())

        page.locator("#search").press_sequentially("plan")
        expect(page.locator(".change")).to_have_count(1)
        page.locator("#search").fill("")
        page.go_back()

        # Names that try to be something else.
        (files / "<img src=x onerror=alert(1)>.txt").write_text("x")
        see("<img src=x onerror=alert(1)>.txt")
        check(page.locator("img[src=x]").count() == 0, "a name is only ever text")

        for width, height, look in ((390, 844, "dark"), (320, 640, "light"), (820, 1100, "dark"), (1040, 720, "light")):
            page.set_viewport_size({"width": width, "height": height})
            page.evaluate("look => localStorage.setItem('samefold-look', look)", look)
            for where in ("home", "list", "folder", "rules", "device"):
                state = a.ask("state")
                page.goto(f"http://localhost:{a.port + 1}/#/{where}/" + (state["devices"][0]["id"] if where == "device" else state["folders"][0]["id"]))
                page.reload()
                expect(page.locator(".desk")).to_be_visible(timeout=10000)
                page.wait_for_timeout(200)
                check(page.evaluate("document.documentElement.scrollWidth <= innerWidth"), f"{where} is too wide at {width}")
                if where in ("home", "list", "rules"):
                    picture(f"{width}-{where}")
        page.set_viewport_size({"width": 1360, "height": 850})
        page.goto(f"http://localhost:{a.port + 1}/#/home")
        a.stop()
        see("Connecting")
        a.start()
        see("1 of 1 device connected")
        click("Log out")
        see("Log in")
        check(page.evaluate("localStorage.getItem('samefold-key')") is None, "the key is gone")
        check(context.cookies() == [], "no cookies")
        faults = [fault for fault in faults if "ERR_CONNECTION" not in fault and "ERR_INCOMPLETE" not in fault and "network" not in fault.lower()]
        check(not faults, faults)
        browser.close()


services = []
try:
    files, copy = top / "Files", top / "Copy"
    files.mkdir()
    (files / "plan.org").write_text("# Plan\n")
    (files / "left~").write_text("clutter")
    shutil.copy(Path(__file__).resolve().parent.parent / "brand/icon.png", files / "harbour.png")
    services = [Service("Laptop", 0), Service("Other", 1)]
    security(services[0])
    browse(*services, files, copy)
    print(f"{checks} checks passed")
finally:
    for service in services:
        try:
            service.stop()
        except Exception:
            service.process.kill()
    shutil.rmtree(top, ignore_errors=True)
