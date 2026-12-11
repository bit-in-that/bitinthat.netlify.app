# /// script
# requires-python = ">=3.10"
# dependencies = ["fonttools", "uharfbuzz", "resvg-py"]
# ///
"""The BIT Fantasy mark: the BIT molecule and the word BITFantasy, in red.

The molecule is BIT's own, read from its master in the BIT repo and never drawn by hand. The word
is set in Kanit Black Italic, so the site's logo doesn't read as Bit In That's. Kanit is free
to use in a logo (the SIL Open Font License, dev/fonts/Kanit-OFL.txt).

    BIT/web/public/brand/bit-molecule.svg        the molecule
    dev/fonts/Kanit-BlackItalic.ttf              the word's font

The word takes the place of BIT IN THAT in BIT's own logo: capitals the same height, on the same
baseline, the same gap after the molecule.

Run from the site's root (uv fetches the packages it needs):

    uv run dev/generate_brand.py

It writes, into assets/brand/:

    bit-fantasy-logo.svg    the molecule and BITFantasy, for the navbar
    bit-fantasy-mark.svg    the molecule alone, for small places
    favicon.png             the molecule at 96 px
    apple-touch-icon.png    the molecule at 180 px on white

The BIT repo is read only.
"""

from __future__ import annotations

import argparse
import math
import os
import xml.etree.ElementTree as ET
from pathlib import Path

import uharfbuzz as hb
from fontTools.pens.boundsPen import BoundsPen
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.svgLib.path import parse_path
from fontTools.ttLib import TTFont

SVG_NS = "{http://www.w3.org/2000/svg}"

# BIT's own brand red (--bit-red in BIT/web/app/globals.css). The BIT site's mark is maroon #68152a.
RED = "#EB2427"

WORDS = "BITFantasy"
FONT = Path(__file__).resolve().parent / "fonts" / "Kanit-BlackItalic.ttf"
# BIT's own logo, measured off its masters: how tall its capitals are, the line they sit on,
# where the first letter's ink starts, and the room right of the last.
CAP_HEIGHT = 182.92
BASELINE_Y = 243.53
WORDS_X = 338.02
RIGHT_MARGIN = 15.3
FRAME_HEIGHT = 295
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


def words_paths(text: str) -> list[str]:
    """The text as SVG path data, a path a letter, spaced and kerned as the font says. The first
    letter's ink starts at WORDS_X. A font's y runs up, an SVG's down."""
    font = TTFont(FONT)
    glyphs, names = font.getGlyphSet(), font.getGlyphOrder()
    scale = CAP_HEIGHT / font["OS/2"].sCapHeight

    buffer = hb.Buffer()
    buffer.add_str(text)
    buffer.guess_segment_properties()
    hb.shape(hb.Font(hb.Face(hb.Blob.from_file_path(str(FONT)))), buffer)

    placed = []
    x = 0
    for info, position in zip(buffer.glyph_infos, buffer.glyph_positions):
        placed.append((names[info.codepoint], x + position.x_offset))
        x += position.x_advance

    first = BoundsPen(glyphs)
    glyphs[placed[0][0]].draw(first)
    origin = WORDS_X - first.bounds[0] * scale

    paths = []
    for name, x in placed:
        pen = SVGPathPen(glyphs, ntos=lambda v: f"{v:.2f}".rstrip("0").rstrip("."))
        glyphs[name].draw(TransformPen(pen, (scale, 0, 0, -scale, origin + x * scale, BASELINE_Y)))
        if pen.getCommands():  # a space has no ink
            paths.append(pen.getCommands())
    return paths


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
    letters = words_paths(WORDS)

    right = max(path_bounds(d)[2] for d in letters)
    width = math.ceil(right + RIGHT_MARGIN)
    logo = svg(f"0 0 {width} {FRAME_HEIGHT}", [molecule, *letters], "BIT Fantasy")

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
