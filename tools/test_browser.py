"""Test the app in another web browser: verification, plots, and the report.

Safari can only be tested on macOS, after `sudo safaridriver --enable`. The complete test with
Google Chrome is in test_site.py.

usage: python test_browser.py <safari or firefox> <url> <folder for results>
Needs selenium.
"""
import sys
import time
from pathlib import Path

from selenium import webdriver

# elements in the app and their properties, the published app is shown in a frame
APP = """
const frame = document.querySelector("iframe");
const page = document.querySelector("#verify") || !frame ? document : frame.contentDocument;
const find = (selector) => page ? [...page.querySelectorAll(selector)] : [];
"""


class App:
    def __init__(self, driver):
        self.driver = driver

    def run(self, code, *arguments):
        return self.driver.execute_script(APP + code, *arguments)

    def wait(self, code, *arguments, timeout=120):
        end = time.time() + timeout
        while time.time() < end:
            try:
                result = self.run(code, *arguments)
            except Exception:  # the frame is replaced while loading
                result = None
            if result:
                return result
            time.sleep(0.5)
        state = self.run("return page ? page.body.innerText : document.body.innerText;")
        raise TimeoutError(f"No result of: {code.strip()}\n{state[:2000]}")

    def click(self, selector):
        self.wait("return find(arguments[0]).length > 0;", selector)
        self.run("find(arguments[0])[0].click();", selector)

    def text(self, selector, timeout=120):
        return self.wait(
            "return find(arguments[0]).map((x) => x.innerText.trim()).find((x) => x);",
            selector, timeout=timeout,
        )

    def plot(self, name):
        size = self.wait(
            """const image = find("#" + arguments[0] + " img")[0];
            const busy = find("#" + arguments[0] + ".recalculating").length;
            return image && !busy && image.naturalWidth > 100 && [image.naturalWidth, image.naturalHeight];""",
            name,
        )
        print(f"{name}: {size[0]} x {size[1]} pixels", flush=True)


def test(driver, url):
    start = time.time()
    driver.set_window_size(1400, 1000)
    driver.get(url)
    app = App(driver)
    app.wait('return find("#privacy").some((x) => x.innerText.includes("stay on"));', timeout=600)
    print(f"App started after {time.time() - start:.0f} s", flush=True)

    app.click("#verify")
    result = app.text(".modal .verdict")
    print(result, flush=True)
    assert "Verification passed" in result
    app.click(".modal-footer button")

    app.click("#example")
    app.plot("preview")
    app.click("#yield")
    time.sleep(2)
    app.click("#evaluate")
    result = app.text("#main .verdict")
    print(result, flush=True)
    assert result == "All quality metrics passed"
    app.plot("plot_final")
    app.plot("plot_yield")
    for number, name in enumerate(("plot_residuals", "plot_tangency", "plot_record"), start=2):
        app.click(f"#plots li:nth-child({number}) a")
        app.plot(name)
    assert app.run('return find(".shiny-output-error").length;') == 0

    # get the report instead of opening the print dialog
    app.run("""const shiny = page.defaultView.Shiny;
        shiny.addCustomMessageHandler("print_report", (x) => { page.defaultView.reportHtml = x.html; });""")
    app.click("#print")
    report = app.wait("return page.defaultView.reportHtml;")
    images = report.count("data:image/png;base64,")
    print(f"Report: {len(report)} characters, {images} plots")
    assert images == 5 and "68974 MPa" in report
    return report


def main():
    name, url, folder = sys.argv[1], sys.argv[2], Path(sys.argv[3])
    folder.mkdir(parents=True, exist_ok=True)
    if name == "safari":
        driver = webdriver.Safari()
    else:
        options = webdriver.FirefoxOptions()
        options.add_argument("-headless")
        driver = webdriver.Firefox(options=options)
    print(driver.capabilities["browserName"], driver.capabilities["browserVersion"], flush=True)
    try:
        test(driver, url)
        print("All tests passed")
    finally:
        driver.save_screenshot(str(folder / f"{name}.png"))
        driver.quit()


if __name__ == "__main__":
    main()
