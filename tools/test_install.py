"""Test the installation of the web app: manifest, start without a network, and updates.

A new version must not replace the version in use until the user agrees.

usage: python test_install.py <folder of the site> <folder of a newer version> <folder for results>
Needs playwright and Google Chrome.
"""
import functools
import http.server
import json
import shutil
import sys
import tempfile
import threading
import time
from pathlib import Path

from playwright.sync_api import sync_playwright

site, newer, folder = (Path(path).resolve() for path in sys.argv[1:4])
folder.mkdir(parents=True, exist_ok=True)


class Handler(http.server.SimpleHTTPRequestHandler):
    def send_head(self):
        # both versions may have been built within the same second
        del self.headers["If-Modified-Since"]
        return super().send_head()

    def log_message(self, *arguments):
        pass


class QuietServer(http.server.ThreadingHTTPServer):
    allow_reuse_address = True

    def handle_error(self, request, client_address):
        pass  # the web browser may cancel requests


class Server:
    """Web server that can be stopped and started with another version for the same address."""

    def __init__(self):
        self.port = 0

    def start(self, directory):
        handler = functools.partial(Handler, directory=str(directory))
        self.server = QuietServer(("127.0.0.1", self.port), handler)
        self.port = self.server.server_address[1]
        threading.Thread(target=self.server.serve_forever, daemon=True).start()

    def stop(self):
        self.server.shutdown()
        self.server.server_close()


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


def version_of(path):
    return json.loads((path / "version.json").read_text("utf-8"))["version"]


def shown_version(page):
    return page.locator('meta[name="sdarr-app"]').get_attribute("data-version")


def complete_caches(page):
    return page.evaluate("""async () => {
      const found = [];
      for (const name of await caches.keys()) {
        const keys = await (await caches.open(name)).keys();
        if (keys.some((key) => key.url.endsWith("/__complete"))) found.push(name);
      }
      return found;
    }""")


def evaluate_example(page):
    app = find_app(page)
    app.click("#example")
    app.locator("#preview img").wait_for(timeout=120_000)
    page.wait_for_timeout(1000)
    app.click("#evaluate")
    app.locator("#main .verdict").wait_for(timeout=120_000)
    assert "All quality metrics passed" in app.locator("#main .verdict").inner_text()
    app.locator("#plot_final img").wait_for(timeout=120_000)


def run(context, server, url):
    old, new = version_of(site), version_of(newer)
    notice = '#notice:not([hidden])'

    page = context.new_page()
    page.goto(url)
    page.wait_for_function("navigator.serviceWorker.controller !== null", timeout=300_000)
    evaluate_example(page)
    assert len(complete_caches(page)) == 1
    print(f"Version {old} is stored")

    session = context.new_cdp_session(page)
    errors = session.send("Page.getInstallabilityErrors")["installabilityErrors"]
    # a private window can not install apps
    errors = [error["errorId"] for error in errors if error["errorId"] != "in-incognito"]
    assert not errors, errors
    manifest = json.loads(session.send("Page.getAppManifest")["data"])
    print(f"{manifest['name']} can be installed")

    server.stop()
    page.reload()
    evaluate_example(page)
    page.screenshot(path=folder / "offline.png")
    print("The app starts without a network")

    # a new version is offered, but not used
    server.start(newer)
    page.reload()
    page.locator(notice, has_text=new).wait_for(timeout=60_000)
    print(page.locator("#notice span").inner_text())
    page.screenshot(path=folder / "update.png")
    page.locator("#notice button", has_text="Later").click()
    assert page.locator(notice).count() == 0
    # a waiting service worker would be activated after all pages are closed
    page.close()
    page = context.new_page()
    page.wait_for_timeout(3000)
    page.goto(url)
    page.locator(notice, has_text=new).wait_for(timeout=60_000)
    assert shown_version(page) == old
    evaluate_example(page)
    print(f"Version {old} is still used after all windows were closed")

    # an incomplete update does not change anything
    # other files may be the same in both versions, they are not loaded again
    file = newer / "index.html"
    content = file.read_bytes()
    file.write_bytes(content + b"\n")
    page.locator("#notice button", has_text="Update").click()
    page.locator(notice, has_text="could not be downloaded").wait_for(timeout=120_000)
    file.write_bytes(content)
    page.reload()
    page.locator(notice, has_text=new).wait_for(timeout=60_000)
    assert shown_version(page) == old
    print("The version in use is kept when an update fails")

    page.locator("#notice button", has_text="Update").click()
    page.wait_for_function(
        """(version) => document.querySelector('meta[name="sdarr-app"]')?.dataset.version === version""",
        arg=new, timeout=300_000,
    )
    evaluate_example(page)
    assert len(complete_caches(page)) == 1
    server.stop()
    page.reload()
    evaluate_example(page)
    assert shown_version(page) == new
    page.wait_for_timeout(1000)
    assert page.locator(notice).count() == 0
    print(f"Updated to version {new}, which also starts without a network")
    server.start(newer)


if __name__ == "__main__":
    server = Server()
    server.start(site)
    profile = tempfile.mkdtemp()
    with sync_playwright() as playwright:
        context = playwright.chromium.launch_persistent_context(
            profile, channel="chrome", viewport={"width": 1300, "height": 950}
        )
        messages = []
        context.on("console", lambda message: messages.append(f"{message.type}: {message.text}"))
        try:
            run(context, server, f"http://127.0.0.1:{server.port}/")
        except BaseException:
            for number, page in enumerate(context.pages):
                page.screenshot(path=folder / f"failure_install_{number}.png")
            raise
        finally:
            (folder / "console_install.txt").write_text("\n".join(messages), encoding="utf-8")
            context.close()
    shutil.rmtree(profile, ignore_errors=True)
    print("All tests passed")
