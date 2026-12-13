"""Fill in the badge column of a season's player lists: the jumper badge each player wears.

Run from the site's root once the season's lists are in data/ownership/<season>/, and again when
numbers change:

    python dev/ownership_badges.py 2027

The club comes from AFL Fantasy's player list and the number from the BIT app's badge map
(../BIT/web, or BIT_REPO_DIR / --bit). A player with no number at his club yet gets its blank
jumper, and one AFL Fantasy doesn't list gets none.
"""

from __future__ import annotations

import argparse
import gzip
import json
import urllib.request
from pathlib import Path

import pyarrow as pa
import pyarrow.parquet as pq

from prepare_data import default_bit_web

PLAYERS_URL = "https://fantasy.afl.com.au/json/fantasy/players.json"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("season", type=int)
    parser.add_argument("--bit", default=default_bit_web(), type=Path)
    parser.add_argument("--data", default="data/ownership", type=Path, help="where the seasons' folders are")
    args = parser.parse_args()

    worn = json.loads((args.bit / "lib/generated/player-jumper-badges.json").read_text())["by_id"]["default"]
    request = urllib.request.Request(PLAYERS_URL, headers={"User-Agent": "Mozilla/5.0"})
    with urllib.request.urlopen(request, timeout=60) as response:
        # The file comes gzipped whatever the request accepts.
        players = json.loads(gzip.decompress(response.read()))

    # By Champion Data's id, which is AFL Fantasy's own and a list's feed_id.
    badges = {}
    for player in players:
        club = f"CD_T{player['squadId']}"
        badge = worn.get(f"CD_I{player['id']}", "")
        badges[player["id"]] = badge if badge.startswith(f"{club}_") else f"{club}_blank"

    for game in ("af", "sc"):
        path = args.data / str(args.season) / f"{game}_players.parquet"
        table = pq.read_table(path)
        badge = pa.array([badges.get(feed_id) for feed_id in table["feed_id"].to_pylist()], pa.string())
        pq.write_table(table.set_column(table.schema.get_field_index("badge"), "badge", badge), path)
        print(f"wrote {path}: {len(badge) - badge.null_count} of {len(badge)} players have a badge")


if __name__ == "__main__":
    main()
