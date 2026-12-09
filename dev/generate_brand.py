"""The BIT Fantasy mark: the BIT molecule and the words BIT FANTASY, in red.

It is made the way the BIT site's own mark is (BIT/design/export/generate_brand.py):
from the masters in the BIT repo, never typed by hand.

    BIT/web/public/brand/bit-molecule.svg        the molecule
    BIT/web/public/brand/bit-wordmark.svg        BIT IN THAT; its first three paths are B, I and T
    BIT/web/app/fonts/PiegrafTest-Italic.otf     the word mark's font, for the letters of FANTASY

The word mark is Piegraf Test Italic drawn at 182.92 units of cap height (700 font units), on a
baseline at y = 243.53. The designer's B, I and T are kept exactly as drawn. FANTASY is set in the
same font at the same scale, starting where the word IN started (x = 817.52), so the gap between the
two words is the designer's own.

Run from the site's root:

    python dev/generate_brand.py

It writes, into assets/brand/:

    bit-fantasy-logo.svg    the molecule and BIT FANTASY, for the navbar
    bit-fantasy-mark.svg    the molecule alone, for small places
    favicon.png             the molecule at 96 px
    apple-touch-icon.png    the molecule at 180 px on white

Needs Python with fontTools and resvg-py (both installed on this laptop). The BIT repo is read only.
"""

from __future__ import annotations

import argparse
import math
import os
import xml.etree.ElementTree as ET
from pathlib import Path

from fontTools.pens.boundsPen import BoundsPen
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.svgLib.path import parse_path
from fontTools.ttLib import TTFont

SVG_NS = "{http://www.w3.org/2000/svg}"

# BIT's own brand red (--bit-red in BIT/web/app/globals.css). The BIT site's mark is maroon #68152a.
RED = "#EB2427"

# The word mark's geometry, measured off BIT's bit-wordmark.svg (its letter I is 182.92 tall).
CAP_HEIGHT_UNITS = 182.92
CAP_HEIGHT_FONT = 700
SCALE = CAP_HEIGHT_UNITS / CAP_HEIGHT_FONT
BASELINE_Y = 243.53
FRAME_HEIGHT = 295
# Where the second word starts: the origin of the I of IN in the master.
SECOND_WORD_X = 817.52
SECOND_WORD = "FANTASY"
# Font units added after every letter. The designer spaced BIT IN THAT by eye, 21 on average.
TRACKING = 20
# The font's own kerning for the pairs in FANTASY (its GPOS table, read once and written here).
KERNING = {"FA": -10, "AN": 0, "NT": -18, "TA": -14, "AS": -2, "SY": -44}
# The room right of the last letter, as the master leaves right of its last T.
RIGHT_MARGIN = 15.3
# The mark-only frame: the molecule's own bounds on whole units, widened by this much a side.
ICON_MARGIN = 4
APPLE_ICON_MARGIN = 40


def master_paths(path: str) -> list[str]:
    paths = [p.attrib["d"] for p in ET.parse(path).getroot().iter(f"{SVG_NS}path")]
    if not paths:
        raise SystemExit(f"{path} has no <path>")
    return paths


def path_bounds(d: str) -> tuple[float, float, float, float]:
    pen = BoundsPen(None)
    parse_path(d, pen)
    return pen.bounds


def glyph_path(font: TTFont, char: str, x: float) -> str:
    """One letter as SVG path data, its origin at (x, BASELINE_Y). A font's y runs up, an SVG's down."""
    glyphs = font.getGlyphSet()
    pen = SVGPathPen(glyphs, ntos=lambda v: f"{v:.2f}".rstrip("0").rstrip("."))
    glyphs[font.getBestCmap()[ord(char)]].draw(TransformPen(pen, (SCALE, 0, 0, -SCALE, x, BASELINE_Y)))
    return pen.getCommands()


def svg(view_box: str, paths: list[str], title: str) -> str:
    """An SVG of the paths in red. It states its width and height (the frame's own), because an
    <img> of an SVG that has only a viewBox has no size of its own and collapses to nothing
    inside the navbar's flex row."""
    width, height = view_box.split()[2:]
    body = "".join(f'<path d="{d}"/>' for d in paths)
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{view_box}" width="{width}" height="{height}" '
            f'fill="{RED}" role="img" aria-label="{title}"><title>{title}</title>{body}</svg>\n')


def write_png(svg_text: str, out: str, size: int, background: str | None = None) -> None:
    import resvg_py

    data = resvg_py.svg_to_bytes(svg_string=svg_text, width=size, height=size, background=background)
    with open(out, "wb") as f:
        f.write(bytes(data))


def default_bit_repo() -> str:
    env = os.environ.get("BIT_REPO_DIR")
    return env if env else str(Path(__file__).resolve().parent.parent.parent / "BIT")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--bit", default=default_bit_repo(), help="the BIT repo (read only)")
    parser.add_argument("--out", default="assets/brand", help="where to write")
    args = parser.parse_args()

    (molecule,) = master_paths(f"{args.bit}/web/public/brand/bit-molecule.svg")
    bit_letters = master_paths(f"{args.bit}/web/public/brand/bit-wordmark.svg")[:3]
    font = TTFont(f"{args.bit}/web/app/fonts/PiegrafTest-Italic.otf")
    glyphs, cmap = font.getGlyphSet(), font.getBestCmap()

    # The second word, letter by letter: each origin is the last one plus the letter's advance,
    # the pair's kerning and the tracking.
    letters: list[str] = []
    x = SECOND_WORD_X
    for i, char in enumerate(SECOND_WORD):
        letters.append(glyph_path(font, char, x))
        print(f"  {char}: origin x = {x:.2f}")
        pair = SECOND_WORD[i : i + 2]
        x += (glyphs[cmap[ord(char)]].width + KERNING.get(pair, 0) + TRACKING) * SCALE

    right = max(path_bounds(d)[2] for d in letters)
    width = math.ceil(right + RIGHT_MARGIN)
    logo = svg(f"0 0 {width} {FRAME_HEIGHT}", [molecule, *bit_letters, *letters], "BIT Fantasy")

    def mark_svg(margin: int) -> str:
        """The molecule alone in a square frame, centred, with `margin` units of room a side."""
        left, top, mol_right, bottom = path_bounds(molecule)
        left, top = math.floor(left) - margin, math.floor(top) - margin
        side_w, side_h = math.ceil(mol_right) + margin - left, math.ceil(bottom) + margin - top
        side = max(side_w, side_h)
        return svg(f"{left - (side - side_w) / 2:g} {top - (side - side_h) / 2:g} {side} {side}",
                   [molecule], "BIT Fantasy")

    mark = mark_svg(ICON_MARGIN)

    os.makedirs(args.out, exist_ok=True)
    for name, text in (("bit-fantasy-logo.svg", logo), ("bit-fantasy-mark.svg", mark)):
        with open(f"{args.out}/{name}", "w", encoding="utf-8", newline="\n") as f:
            f.write(text)
    write_png(mark, f"{args.out}/favicon.png", 96)
    # A home-screen icon sits in a rounded tile, so it gets more room than a tab's icon.
    write_png(mark_svg(APPLE_ICON_MARGIN), f"{args.out}/apple-touch-icon.png", 180, background="#ffffff")

    print(f"logo viewBox: 0 0 {width} {FRAME_HEIGHT} (last letter's right edge {right:.2f})")
    print(f"wrote bit-fantasy-logo.svg, bit-fantasy-mark.svg, favicon.png and apple-touch-icon.png to {args.out}")


if __name__ == "__main__":
    main()
