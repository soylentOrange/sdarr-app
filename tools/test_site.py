"""Test the app in a web browser: verification, evaluation, reports, and privacy.

The test fails when any other server is contacted.

usage: python test_site.py <url> <folder for results>
Needs playwright and Google Chrome.
"""
import sys
import time
from pathlib import Path
from urllib.parse import urlsplit

from playwright.sync_api import sync_playwright

url, folder = sys.argv[1], Path(sys.argv[2])
folder.mkdir(parents=True, exist_ok=True)
messages, requests = [], []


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
        text = page.locator("body").inner_text()
        if "Error starting app" in text:
            raise RuntimeError(text)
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

    notice = app.locator("#privacy", has_text="stay on this computer")
    notice.wait_for(timeout=60_000)
    started = len(requests)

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
    app.check("#yield")
    page.wait_for_timeout(1000)
    app.click("#evaluate")
    result = app.locator("#main .verdict")
    result.wait_for(timeout=120_000)
    app.locator("#plot_final img").wait_for(timeout=120_000)
    app.locator("#plot_yield img").wait_for(timeout=120_000)
    page.wait_for_timeout(1000)
    page.screenshot(path=folder / "evaluation.png")
    print(result.inner_text())
    assert result.inner_text() == "All quality metrics passed"

    # plots are drawn again for another size
    page.set_viewport_size({"width": 1200, "height": 1000})
    page.wait_for_timeout(3000)
    errors = app.locator(".shiny-output-error:visible")
    assert errors.count() == 0, errors.first.inner_text()

    app.check("#include_data")
    page.wait_for_timeout(1000)
    report = save(page, app, "#report", "report.html")
    assert "68974 MPa" in report and "Offset method" in report
    assert report.count("data:image/png;base64,") == 5
    assert "data:text/csv;base64," in report
    assert "68973.8" in save(page, app, "#values", "values.csv")

    # options beyond the standard
    app.locator("#options summary").click()
    app.fill("#lower_limit", "10")
    app.check("#downsample")
    page.wait_for_timeout(1000)
    app.click("#evaluate")
    notice = app.locator("#main .message.hint", has_text="Modified procedure")
    notice.wait_for(timeout=120_000)
    print(notice.inner_text())
    assert "above 10 MPa" in notice.inner_text() and "subsampling" in notice.inner_text()
    assert "with a modified procedure" in save(page, app, "#report", "report_options.html")
    app.fill("#lower_limit", "")
    app.uncheck("#downsample")

    # several files, with other names of the columns, one of them can not be read
    record = Path(__file__).parents[1] / "inst/app/data/verification_record.csv"
    files = [
        {"name": name, "mimeType": "text/csv", "buffer": content}
        for name, content in (
            ("first.csv", record.read_bytes()),
            ("second.csv", record.read_bytes().replace(b"strain", b"X").replace(b"stress", b"Y")),
            ("broken.csv", b"no numbers"),
        )
    ]
    app.locator("#file").set_input_files(files)
    app.locator("table.files").wait_for(timeout=60_000)
    app.locator(".group", has_text="second.csv").wait_for(timeout=60_000)
    page.wait_for_timeout(1000)
    app.click("#evaluate")
    result = app.locator("#main .verdict", has_text="test records")
    result.wait_for(timeout=120_000)
    page.screenshot(path=folder / "several.png")
    print(result.inner_text())
    assert result.inner_text() == "All quality metrics passed for 2 of 3 test records"
    combined = save(page, app, "#report", "results.html")
    assert "Not evaluated" in combined and combined.count("<article") == 2
    assert "second.csv" in save(page, app, "#values", "results.csv")
    app.locator(".record-link").nth(1).click()
    app.locator("#plot_final img").wait_for(timeout=120_000)
    page.wait_for_timeout(1000)
    errors = app.locator(".shiny-output-error:visible")
    assert errors.count() == 0, errors.first.inner_text()

    # requests to the app itself are answered by the service worker, not by the server
    hosts = {urlsplit(address).netloc for _, address in requests} - {""}
    print("Contacted:", ", ".join(sorted(hosts)))
    assert hosts == {urlsplit(url).netloc}, "other servers were contacted"
    print(f"{len(requests) - started} requests during the evaluation")


with sync_playwright() as playwright:
    browser = playwright.chromium.launch(channel="chrome")
    context = browser.new_context(viewport={"width": 1400, "height": 1000})
    # includes the requests of frames and service workers
    context.on("request", lambda request: requests.append((request.method, request.url)))
    page = context.new_page()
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
        (folder / "requests.txt").write_text(
            "\n".join(" ".join(request) for request in requests), encoding="utf-8"
        )
        browser.close()
