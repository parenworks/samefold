#!/usr/bin/env python3
# SPDX-License-Identifier: AGPL-3.0-or-later
# SPDX-FileCopyrightText: 2026 Glenn Thompson
"""Two real services and a real browser. Run bin/build first, then
uv run --no-project --with playwright python web/test.py [FOLDER-FOR-PICTURES]"""
import http.client
import json
import os
import random
import re
import shutil
import socket
import subprocess
import sys
import tempfile
import time
import urllib.parse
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

    def http(self, method, path, form=None, key=None, host=None, **headers):
        """KEY is the browser's cookies, as one text."""
        connection = http.client.HTTPConnection("127.0.0.1", self.port + 1, timeout=10)
        connection.putrequest(method, path, skip_host=True)
        data = urllib.parse.urlencode(form).encode() if form is not None else None
        for name, value in {"Host": host or f"localhost:{self.port + 1}", **({"Cookie": key} if key else {}),
                            **({"Content-Type": "application/x-www-form-urlencoded", "Content-Length": str(len(data))} if data is not None else {}),
                            **{k.replace("_", "-"): v for k, v in headers.items()}}.items():
            connection.putheader(name, value)
        connection.endheaders(data)
        reply = connection.getresponse()
        content = reply.read()
        connection.close()
        return reply.status, content, reply.headers

    def log_in(self, password=None, **more):
        code, content, headers = self.http("POST", "/log-in", {"password": password or PASSWORD}, **more)
        return code, content, (headers["Set-Cookie"] or "").split(";")[0], headers

    def act(self, key, name, token=None, **fields):
        """Do what a click on the home page does. KEY has to be logged in."""
        code, page, headers = self.http("GET", "/needs", key=key)
        view = (headers["Set-Cookie"] or "").split(";")[0]
        found = re.search(rb'name="?fluxion-csrf"? content="?([0-9a-f]+)', page)
        return self.http("POST", "/action/desk/" + name, {"page": re.search(rb"page-[0-9]+", page)[0].decode(), **fields}, key=f"{key}; {view}",
                         X_CSRF_Token=token if token is not None else found[1].decode())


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
    check(status["password"] is True and status["on"] is True, status)
    listening = subprocess.run(["ss", "-Hlnt", f"sport = :{a.port + 1}"], capture_output=True, text=True).stdout.split("\n")[:-1]
    check(len(listening) == 1 and "127.0.0.1" in listening[0], listening)
    check(PASSWORD not in (a.home / "settings.json").read_text(), "the password is not stored")
    code, page, headers = a.http("GET", "/log-in")
    check(code == 200 and b"Log in to Samefold" in page, "the page")
    check("default-src 'none'" in headers["Content-Security-Policy"] and "unsafe" not in headers["Content-Security-Policy"], headers)
    check(headers["X-Content-Type-Options"] == "nosniff" and headers["Set-Cookie"] is None, headers)
    # Without a key there is nothing to see, and no session is made.
    for key in (None, f"samefold-key-{a.port + 1}={'0' * 64}", f"samefold-key-{a.port + 1}=", f"samefold-view-{a.port + 1}=x"):
        for path in ("/", "/needs", "/folder/x", "/content?folder=x&name=y", "/health", "/static/fluxion.js", "/nothing"):
            code, page, headers = a.http("GET", path, key=key)
            check(code == 303 and headers["Location"] == "/log-in" and not page and headers["Set-Cookie"] is None, path)
        code, page, _ = a.http("GET", "/sse?sync=1&since=", key=key)
        check(b"fluxion-expired" in page and len(page) < 80, page)
        check(a.http("POST", "/action/desk/pause", {"on": "true"}, key=key)[0] == 401, "an action")
    for bad in ("evil.example", "evil.example:80", "localhost.evil.example", "127.0.0.1.evil.example", "8.8.8.8", "a.b", " "):
        check(a.http("GET", "/", host=bad)[0] in (400, 421), bad)
        check(a.log_in(host=bad)[0] in (400, 421), bad)
    for origin in ("http://evil.example", "http://localhost:9999", "null"):
        check(a.log_in(Origin=origin)[0] == 403, origin)
    code, _, key, headers = a.log_in(Origin=f"http://localhost:{a.port + 1}")
    secret = key.split("=")[1]
    check(code == 303 and len(secret) == 64 and secret not in (a.home / "settings.json").read_text(), "a key, which is not stored")
    check("HttpOnly" in headers["Set-Cookie"] and "SameSite=Strict" in headers["Set-Cookie"], headers["Set-Cookie"])
    check(b"Welcome to Samefold" in a.http("GET", "/welcome", key=key)[1], "logged in")
    check(a.act(key, "pause", on="true")[0] == 200 and a.ask("state")["paused"], "an action")
    for token in ("", "0" * 32):
        check(a.act(key, "pause", token=token, on="false")[0] == 403 and a.ask("state")["paused"], "a wrong token")
    check(a.act(key, "pause", on="false")[0] == 200 and not a.ask("state")["paused"], "an action")
    for name in ("web", "follow", "state", "nothing"):
        a.act(key, name, on="false")
        check(a.ask("web")["on"], name)
    code, _, headers = a.http("GET", "/needs", key=key)
    check("*" not in str(headers.get("Access-Control-Allow-Origin")), "no other site may read it")
    check(a.http("POST", "/action/desk/pause", {"x": "y" * 70000}, key=key)[0] == 413, "a long request")
    check(a.http("PUT", "/", {"x": "y"}, key=key)[0] == 405, "the wrong method")
    for path in ("/../settings.json", "/%2e%2e/settings.json", "/settings.json", "/device.key", "//etc/passwd", "/app.css/x", "/static/../fluxion.asd", "/folder/a/b/c"):
        check(a.http("GET", path, key=key)[0] in (400, 404), path)
    for _ in range(4):
        check(a.log_in("wrong password")[0] == 401, "a wrong password")
    a.log_in("wrong password")
    code, reply, _, _ = a.log_in()
    check(code == 429 and b"Too many" in reply, "even the right one has to wait")
    time.sleep(3)
    check(a.log_in()[0] == 303, "after the wait")
    inside = lambda: a.http("GET", "/needs", key=key)[0] == 200
    a.stop()
    a.start()
    check(inside(), "still logged in after a restart")
    a.act(key, "log-out")
    check(not inside(), "logged out")
    key = a.log_in()[2]
    check(inside(), "logged in again")
    a.ask("web", password=PASSWORD + "!")
    check(not inside(), "a new password logs everyone out")
    a.ask("web", password=PASSWORD)


def content(a, folder):
    files = Path(folder)
    (files / "page.html").write_text("<script>alert(1)</script>")
    (files / "drawing.svg").write_text("<svg xmlns='http://www.w3.org/2000/svg'/>")
    os.symlink("/etc/passwd", files / "link.txt")
    key = a.log_in()[2]
    number = a.ask("state")["folders"][0]["id"]
    get = lambda name: a.http("GET", f"/content?folder={number}&name={name}", key=key)
    for name in ("page.html", "drawing.svg"):
        code, _, headers = get(name)
        check(code == 200 and headers["Content-Type"] == "application/octet-stream" and headers["Content-Disposition"].startswith("attachment;"), headers)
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
        address = lambda path: f"http://localhost:{a.port + 1}{path}"

        def picture(name):
            if PICTURES:
                page.wait_for_timeout(250)
                page.screenshot(path=PICTURES / f"web-{name}.png")

        def click(name, **more):
            page.get_by_role("button", name=name, exact=True, **more).or_(page.get_by_role("link", name=name, exact=True)).last.click()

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

        page.locator(".rail").get_by_role("link", name="Add a folder").first.click()
        see("Pick a folder on")
        # Walk there through the folders, as a person would.
        page.locator("#path").wait_for()
        for part in ["Up one folder"] * len(Path.home().relative_to("/").parts):
            page.locator(".sheet .pick", has_text=part).first.click()
            page.wait_for_timeout(200)
        for part in files.relative_to("/").parts:
            page.locator(".sheet .pick").get_by_text(part, exact=True).click()
            page.wait_for_timeout(200)
        expect(page.locator("#path")).to_have_value(str(files))
        picture("add-folder")
        page.locator(".sheet").get_by_role("button", name="Share it").click()
        see("Who should have Files?")
        page.locator(".sheet").get_by_role("switch", name="Other").click()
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
        page.locator("#name").fill("Desk")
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

        for number in range(5):
            os.symlink("/etc/passwd", files / f"link-{number}")
        page.goto(address("/folder/" + a.ask("state")["folders"][0]["id"]))
        see("6 items can't be shared")
        see("Everything else is shared, apart from the files you leave out.")
        see("6 links")
        see("And 3 more")
        picture("cannot")
        for number in range(5):
            (files / f"link-{number}").unlink()
        page.goto(address("/folder/" + a.ask("state")["folders"][0]["id"] + "/rules"))
        see("Leaving a file out never deletes it")
        page.locator("#line").press_sequentially("*.png")
        see("This would leave out 1 file")
        picture("rules")
        expect(page.locator("#line")).to_be_focused()
        page.keyboard.press("Enter")
        see("harbour.png")
        until("the list on the other side", lambda: "*.png" in (copy / ".samefoldignore").read_text())
        check((copy / "harbour.png").exists(), "nothing was deleted")
        click("Remove *.png")
        page.get_by_role("switch", name="Git's own folders").click()
        until("a group", lambda: ".git/" in (copy / ".samefoldignore").read_text())

        # The file, and the version that was not chosen, which can still be brought back.
        page.locator("#search").press_sequentially("plan")
        expect(page.locator(".change")).to_have_count(2)
        expect(page.locator(".change").first).to_contain_text("plan.org")
        expect(page.locator(".change").last).to_contain_text("Removed on")
        page.locator("#search").fill("")
        page.go_back()

        # A large clear-out must not hide what was there before it.
        (files / "research").mkdir()
        (files / "research/SAMEFOLD-ON-VALIS.org").write_text("page")
        (files / "bulk").mkdir()
        for number in range(260):
            (files / f"bulk/{number}.txt").write_text(str(number))
        until("many files", lambda: a.ask("state")["folders"][0]["files"] >= 261)
        shutil.rmtree(files / "bulk")
        page.goto(address("/changes"))
        see("260 files in bulk")
        see("Removed on this")
        page.locator("#search").press_sequentially("on valis samefold")
        expect(page.locator(".change")).to_have_count(1)
        see("research/SAMEFOLD-ON-VALIS.org")
        page.locator("#search").fill("")
        page.get_by_role("button", name="260 files in bulk").first.click()
        expect(page.locator("#search")).to_have_value("bulk/")
        see("And 60 more. Type more of the name.")
        picture("found")
        page.locator("#search").fill("no such thing")
        see("No file here has that name.")
        page.goto(address("/removed"))
        see("more. Type a name to find one.")
        page.goto(address("/changes"))

        # Names that try to be something else.
        (files / "<img src=x onerror=alert(1)>.txt").write_text("x")
        see("<img src=x onerror=alert(1)>.txt")
        check(page.locator("img[src=x]").count() == 0, "a name is only ever text")

        for width, height, look in ((390, 844, "dark"), (320, 640, "light"), (820, 1100, "dark"), (1040, 720, "light")):
            page.set_viewport_size({"width": width, "height": height})
            page.goto(address("/"))
            if page.evaluate("document.documentElement.dataset.look || 'dark'") != look:
                page.locator(".icon.in-dark" if look == "light" else ".icon.in-light").click()
                page.locator(f"html[data-look={look}]").wait_for()
            for where in ("home", "list", "folder", "rules", "device", "sheet"):
                state = a.ask("state")
                number = state["devices"][0]["id"] if where == "device" else state["folders"][0]["id"]
                page.goto(address({"home": "/", "list": "/changes", "folder": "/folder/" + number, "rules": f"/folder/{number}/rules", "device": "/device/" + number,
                                   "sheet": "/add-folder"}[where]))
                expect(page.locator(".desk")).to_be_visible(timeout=10000)
                page.wait_for_timeout(200)
                check(page.evaluate("document.documentElement.scrollWidth <= innerWidth"), f"{where} is too wide at {width}")
                # Where the browser puts things, because a missing end tag shows only there.
                check(page.evaluate("""() => [...document.querySelectorAll('p, .line, .search, .foot')].every(e =>
                    !e.matches('p') || !e.querySelector('div, p, section, input, svg:not(.gold svg)'))"""), f"{where} is nested wrongly")
                check(page.evaluate("""() => [...document.querySelectorAll('.line')].filter(e => e.offsetParent).every(line => line.children.length > 1 || line.querySelector(':scope > .grow > p'))"""), f"a row in {where} is split")
                if where in ("home", "list", "rules", "sheet"):
                    picture(f"{width}-{where}")
        page.set_viewport_size({"width": 1360, "height": 850})
        page.goto(address("/"))
        a.stop()
        see("Connection lost")
        a.start()
        # The page loads itself again.
        expect(page.locator("#fluxion-connection-banner")).to_have_count(0, timeout=40000)
        see("1 of 1 device connected")
        click("Log out")
        see("Log in")
        page.go_back()
        see("Log in to Samefold")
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
