"""Write ownership-api/badges.json: the jumper badge each listed AFL player wears this season.

Run from the site's root once a season's player list is out, and again when numbers change:

    python dev/ownership_badges.py

The club comes from AFL Fantasy's player list and the number from the BIT app's badge map
(../BIT/web, or BIT_REPO_DIR / --bit). A player with no number at his club yet gets its blank jumper.
"""

from __future__ import annotations

import argparse
import gzip
import json
import urllib.request
from pathlib import Path

from prepare_data import default_bit_web

PLAYERS_URL = "https://fantasy.afl.com.au/json/fantasy/players.json"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--bit", default=default_bit_web(), type=Path)
    args = parser.parse_args()

    worn = json.loads((args.bit / "lib/generated/player-jumper-badges.json").read_text())["by_id"]["default"]
    request = urllib.request.Request(PLAYERS_URL, headers={"User-Agent": "Mozilla/5.0"})
    with urllib.request.urlopen(request, timeout=60) as response:
        # The file comes gzipped whatever the request accepts.
        players = json.loads(gzip.decompress(response.read()))

    badges = {}
    for player in sorted(players, key=lambda p: p["id"]):
        club = f"CD_T{player['squadId']}"
        badge = worn.get(f"CD_I{player['id']}", "")
        badges[player["id"]] = badge if badge.startswith(f"{club}_") else f"{club}_blank"

    out = Path("ownership-api/badges.json")
    out.write_text(json.dumps(badges, indent=0) + "\n", encoding="utf-8", newline="\n")
    print(f"wrote {out}: {len(badges)} players")


if __name__ == "__main__":
    main()
