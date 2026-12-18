"""Write data/jumper_badges.csv: the jumper badge of every player AFL Fantasy lists.

Run from the site's root, and again when numbers change (when the BIT app's badge map is
regenerated, or after the drafts):

    python dev/ownership_badges.py

The badge comes from the BIT app's badge map (../BIT/web, or BIT_REPO_DIR / --bit), which GitHub's
runners don't have, so the collector reads this file instead (collect/ownership.py). The collector
checks each badge against the club AFL Fantasy has the player at, and gives a player with no
number at his club, or no row here, his club's blank jumper.
"""

from __future__ import annotations

import argparse
import csv
import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
from prepare_data import default_bit_web

from collect.ownership import AF_PLAYERS, fetch_json


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--bit", default=default_bit_web(), type=Path)
    parser.add_argument("--out", default="data/jumper_badges.csv", type=Path)
    args = parser.parse_args()

    worn = json.loads((args.bit / "lib/generated/player-jumper-badges.json").read_text())["by_id"]["default"]
    # By Champion Data's id, which is AFL Fantasy's own and a list's feed_id.
    rows = sorted((p["id"], worn[f"CD_I{p['id']}"]) for p in fetch_json(AF_PLAYERS) if f"CD_I{p['id']}" in worn)
    with args.out.open("w", encoding="utf-8", newline="") as file:
        writer = csv.writer(file, lineterminator="\n")
        writer.writerow(["player_id", "badge"])
        writer.writerows(rows)
    print(f"wrote {args.out}: {len(rows)} players")


if __name__ == "__main__":
    main()
