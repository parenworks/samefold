"""Work through the two-device simulation at several widths. Usage: check.py URL"""
import shutil
import sys

from playwright.sync_api import expect, sync_playwright

with sync_playwright() as pw:
    browser = pw.chromium.launch(executable_path=shutil.which("chromium"))
    for width in (1440, 1024, 761, 760, 390, 320):
        errors = []
        page = browser.new_page(viewport={"width": width, "height": 900})
        page.on("pageerror", lambda e: errors.append(str(e)))
        page.on("console", lambda m: errors.append(m.text) if m.type == "error" else None)
        page.on("response", lambda r: errors.append(r.url) if r.status >= 400 else None)
        page.goto(sys.argv[1], wait_until="networkidle")
        # Pictures further down load as they come near. Nothing else may be asked for.
        page.on("request", lambda r: None if r.url.endswith(".webp") else errors.append("request: " + r.url))
        desktop, laptop = (page.get_by_label(name, exact=True) for name in ("Desktop", "Laptop"))
        link, said = page.locator("#connection"), page.locator("#said")

        def files(device):
            return [(f.locator("label").inner_text(), f.locator("textarea").input_value())
                    for f in device.locator(".file").all()]

        def agree(count):
            expect(desktop.locator(".file")).to_have_count(count)
            expect(laptop.locator(".file")).to_have_count(count)
            assert files(desktop) == files(laptop), (files(desktop), files(laptop))
            assert page.evaluate("document.documentElement.scrollWidth <= innerWidth"), width

        agree(1)
        laptop.locator("textarea").fill("Maps")
        expect(desktop.locator("textarea")).to_have_value("Maps")
        # One side changes while apart: no copy is needed.
        link.click()
        expect(link).to_have_attribute("aria-pressed", "false")
        laptop.locator("textarea").fill("Maps, torch")
        page.wait_for_timeout(500)
        expect(desktop.locator("textarea")).to_have_value("Maps")
        link.click()
        expect(desktop.locator("textarea")).to_have_value("Maps, torch")
        agree(1)
        # Both sides change while apart: both versions stay, on both devices.
        for count in (2, 3):
            link.click()
            desktop.locator("textarea").first.fill(f"desk {count}")
            laptop.locator("textarea").first.fill(f"lap {count}")
            link.click()
            expect(said).to_contain_text("both versions were kept")
            agree(count)
            texts = [text for _, text in files(desktop)]
            assert f"desk {count}" in texts and f"lap {count}" in texts, texts
        assert "lap 2" in texts, texts
        # The same change on both is not a conflict.
        link.click()
        desktop.locator("textarea").first.fill("same")
        laptop.locator("textarea").first.fill("same")
        link.click()
        agree(3)
        page.locator("#reset").click()
        agree(1)
        expect(desktop.locator("textarea")).to_have_value("Passport\nCharger\nRain jacket")
        assert not errors, errors
        page.close()
        print("ok", width)
