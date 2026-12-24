# /// script
# requires-python = ">=3.10"
# dependencies = ["playwright"]
# ///
"""Open every page of the built site in a browser and say what is broken.

Run from the site's root after `quarto render`:

    uv run dev/check_site.py

(The first time, `uv run --with playwright playwright install chromium` fetches the browser.)

A page fails if it doesn't load, asks for a file of the site's that isn't there, throws a script
error, should draw a chart or fill a table and doesn't, or has a Share button that makes no picture
or puts its buttons over the picture.
Each page is checked at a desktop's width and a phone's.
"""

from __future__ import annotations

import argparse
import contextlib
import functools
import http.server
import sys
import threading
from pathlib import Path

from playwright.sync_api import TimeoutError as PlaywrightTimeout
from playwright.sync_api import sync_playwright

# What a page must show once it has loaded: a CSS selector, and what it is.
CHART = ("#plot svg path", "the ownership chart")
PLOTLY = (".plotly .main-svg", "a Plotly chart")
TABLE = (".rt-tbody .rt-tr, .bf-table tbody tr", "a table's rows")
PAGES = {
    "index.html": [(".bf-card", "the home page's cards")],
    "404.html": [],
    "ownership/af.html": [CHART, TABLE],
    "ownership/sc.html": [CHART, TABLE],
    "ownership/comparison.html": [CHART, TABLE],
    "ownership/afl_fantasy_pricing.html": [PLOTLY, TABLE],
    "pricing/af_prices_2027.html": [TABLE],
    "pricing/af_price_projector.html": [PLOTLY],
    "pricing/magic_numbers.html": [PLOTLY],
}
# The ownership charts' Share button, and the picture it makes.
SHARE, PICTURE = ".bf-ticker-share", ".bf-share-picture img"
OVERLAP = """() => {
    const picture = document.querySelector(".bf-share-picture").getBoundingClientRect();
    return [...document.querySelectorAll(".bf-share button")].some(button => {
        const box = button.getBoundingClientRect();
        return box.top < picture.bottom && box.bottom > picture.top && box.left < picture.right && box.right > picture.left;
    });
}"""
SCREENS = {"desktop": (1280, 900), "phone": (390, 844)}


class QuietHandler(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *args) -> None:
        pass


class Server(http.server.ThreadingHTTPServer):
    # A page asks for more files at once than the usual queue of 5 holds, and Windows refuses the
    # rest, so a script would now and then go missing from a page that is fine.
    request_queue_size = 128


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--site", default="_site", type=Path, help="the built site")
    args = parser.parse_args()

    built = {str(page.relative_to(args.site).as_posix()) for page in args.site.rglob("*.html")}
    problems = [f"{page}: built, but this script doesn't check it" for page in sorted(built - set(PAGES))]

    server = Server(("127.0.0.1", 0), functools.partial(QuietHandler, directory=str(args.site)))
    threading.Thread(target=server.serve_forever, daemon=True).start()
    base = f"http://127.0.0.1:{server.server_port}/"

    with sync_playwright() as p:
        browser = p.chromium.launch()
        for screen, (width, height) in SCREENS.items():
            for path, wanted in PAGES.items():
                found = []
                page = browser.new_page(viewport={"width": width, "height": height})
                # Only the site's own files count: a font or a script from elsewhere can fail offline.
                page.on("response", lambda r, found=found: r.url.startswith(base) and r.status >= 400
                        and found.append(f"{r.url.removeprefix(base)} answered {r.status}"))
                page.on("pageerror", lambda error, found=found: found.append(f"script error: {error}"))
                response = page.goto(base + path, wait_until="load")
                if response.status != 200:
                    found.append(f"answered {response.status}")
                for selector, what in wanted:
                    try:
                        page.wait_for_selector(selector, state="attached", timeout=15000)
                    except PlaywrightTimeout:
                        found.append(f"no sign of {what} ({selector})")
                # A page still fetching after 5 seconds is checked as it stands.
                with contextlib.suppress(PlaywrightTimeout):
                    page.wait_for_load_state("networkidle", timeout=5000)
                if page.query_selector(".bf-ticker-failed"):
                    found.append("the ownership numbers didn't load")
                elif CHART in wanted:
                    try:
                        page.click(SHARE, timeout=15000)
                        page.wait_for_selector(PICTURE, timeout=15000)
                        if page.evaluate(OVERLAP):
                            found.append("Share's buttons are over its picture")
                    except PlaywrightTimeout:
                        found.append("Share made no picture of the chart")
                page.close()
                problems += [f"{path} ({screen}): {problem}" for problem in dict.fromkeys(found)]
                print(f"{'ok  ' if not found else 'FAIL'} {path} ({screen})")
        browser.close()
    server.shutdown()

    for problem in problems:
        print(problem, file=sys.stderr)
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())
