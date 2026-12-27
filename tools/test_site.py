"""Test the app in a web browser: verification, evaluation, and reports.

usage: python test_site.py <url> <folder for results>
Needs playwright and Google Chrome.
"""
import sys
import time
from pathlib import Path

from playwright.sync_api import sync_playwright

url, folder = sys.argv[1], Path(sys.argv[2])
folder.mkdir(parents=True, exist_ok=True)
messages = []


def find_app(page, timeout=600):
    """The published app is shown in a frame, starting R takes some time."""
    end = time.time() + timeout
    while time.time() < end:
        for frame in page.frames:
            try:
                if frame.locator("#verify").count() > 0:
                    return frame
            except Exception:  # the frame was replaced while loading
                pass
        page.wait_for_timeout(1000)
    raise TimeoutError("The app did not start.")


def save(page, app, button, name):
    with page.expect_download(timeout=120_000) as download:
        app.click(button)
    download.value.save_as(folder / name)
    text = (folder / name).read_text(encoding="utf-8")
    print(f"{name}: {len(text)} characters")
    return text


def run(page):
    start = time.time()
    page.goto(url)
    app = find_app(page)
    print(f"App started after {time.time() - start:.0f} s")

    app.click("#verify")
    result = app.locator(".modal .verdict")
    result.wait_for(timeout=120_000)
    page.wait_for_timeout(500)
    page.screenshot(path=folder / "verification.png")
    print(result.inner_text())
    print(app.locator(".modal-body p").first.inner_text())
    assert "Verification passed" in result.inner_text()
    assert app.locator(".modal .message.fail").count() == 0, "wrong version of sdarr"
    app.click(".modal-footer button")

    app.click("#example")
    app.locator("#preview img").wait_for(timeout=120_000)
    app.check("#fit")
    page.wait_for_timeout(1000)
    app.click("#evaluate")
    result = app.locator("#main .verdict")
    result.wait_for(timeout=120_000)
    app.locator("#plot_final img").wait_for(timeout=120_000)
    app.locator("#plot_fit img").wait_for(timeout=120_000)
    page.wait_for_timeout(1000)
    page.screenshot(path=folder / "evaluation.png")
    print(result.inner_text())
    assert result.inner_text() == "All quality metrics passed"

    app.check("#include_data")
    page.wait_for_timeout(1000)
    report = save(page, app, "#report", "report.html")
    assert "68974 MPa" in report and "Exponent n" in report
    assert report.count("data:image/png;base64,") == 5
    assert "data:text/csv;base64," in report
    assert "68973.8" in save(page, app, "#values", "values.csv")


with sync_playwright() as playwright:
    browser = playwright.chromium.launch(channel="chrome")
    page = browser.new_page(viewport={"width": 1400, "height": 1000})
    page.on("console", lambda message: messages.append(message.text))
    page.on("pageerror", lambda error: messages.append(str(error)))
    try:
        run(page)
        print("All tests passed")
    except Exception:
        page.screenshot(path=folder / "failure.png")
        raise
    finally:
        (folder / "console.txt").write_text("\n".join(messages), encoding="utf-8")
        browser.close()
