"""Build the small data files and images the pricing pages read, into data/ and assets/.

Run from the site's root, after dev/fetch_fixture.R:

    python dev/prepare_data.py

Reads (never writes):
    ../bit-data (or BIT_DATA_DIR / --bit-data)    AFL Fantasy prices and magic numbers
    ../BIT/web (or BIT_REPO_DIR / --bit)          the club jumper shields and club logos

Writes:
    data/af_prices_2027.csv       every listed player's 2027 price and discount, his 2026 and 2025
                                  averages and games, and his club's id and badge
    data/af_magic_numbers.csv     every season's magic number by round, and as a share of its start
    data/af_magic_decay.csv       the share of its start a season's magic number keeps by each round:
                                  averaged over the last 3 seasons, the last 5, and every season
    data/afl_fantasy_pricing/players.csv
                                  the badge column: each player the article names, in the season
                                  it names him in (the rest of the file is written by hand)
    assets/badges/*.svg           the 18 clubs' blank jumper shields (deduplicated; modules/badges.R
                                  draws each player's number on top from shared digit glyphs)
    assets/team-logos/*.svg       the 18 clubs' bar logos

The pages read only these files, so the site renders on any machine with the repo.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
from pathlib import Path

import pandas as pd

REPO_ROOT = Path(__file__).resolve().parent.parent
SHADOW_PATH_RE = re.compile(
    r'<path d="([^"]+)" style="([^"]+)" transform="matrix\(1\.33333 0 0 -1\.33333 ([0-9.-]+) ([0-9.-]+)\)"/>'
)

# Champion Data's id for each club, by the club names the price list uses.
CLUB_IDS = {
    "Adelaide Crows": "CD_T10", "Brisbane Lions": "CD_T20", "Carlton": "CD_T30",
    "Collingwood": "CD_T40", "Essendon": "CD_T50", "Fremantle": "CD_T60",
    "Geelong Cats": "CD_T70", "Hawthorn": "CD_T80", "Melbourne": "CD_T90",
    "North Melbourne": "CD_T100", "Port Adelaide": "CD_T110", "Richmond": "CD_T120",
    "St Kilda": "CD_T130", "Western Bulldogs": "CD_T140", "West Coast Eagles": "CD_T150",
    "Sydney Swans": "CD_T160", "Gold Coast SUNS": "CD_T1000", "Gold Coast Suns": "CD_T1000",
    "GWS GIANTS": "CD_T1010", "GWS Giants": "CD_T1010",
}

# The short codes the site shows beside a club's logo.
CLUB_ABBRS = {
    "CD_T10": "ADE", "CD_T20": "BRL", "CD_T30": "CAR", "CD_T40": "COL", "CD_T50": "ESS",
    "CD_T60": "FRE", "CD_T70": "GEE", "CD_T80": "HAW", "CD_T90": "MEL", "CD_T100": "NTH",
    "CD_T110": "PTA", "CD_T120": "RIC", "CD_T130": "STK", "CD_T140": "WBD", "CD_T150": "WCE",
    "CD_T160": "SYD", "CD_T1000": "GCS", "CD_T1010": "GWS",
}

# A player needs this many games the season before for his average to set his price.
FULL_PRICE_GAMES = 10

# 2020's quarters were cut to 16 minutes, so its scores ran at about 80% of a normal
# season's. AFL Fantasy kept prices on the normal scale, so every price-to-score ratio
# from 2020 games reads 1.25 times too high: 2020's in-season magic numbers, and 2021's
# starting one (set from 2020 averages scaled back up). Dividing by this puts both on
# the scale of every other season.
SHORT_QUARTERS_SCALE = 1.25


def starting_magic_numbers(history: pd.DataFrame, prices_2027: pd.DataFrame) -> pd.DataFrame:
    """Each season's starting magic number: a full-price player's starting price over his
    average the season before. Every such player gives the same ratio to within a few
    dollars (prices are rounded to the thousand), so the median is the number."""
    played = history[history["score"].notna()]
    averages = played.groupby(["season", "player_id"])["score"].agg(["mean", "count"]).reset_index()
    first = (history.sort_values("round").groupby(["season", "player_id"], as_index=False)
             .first()[["season", "player_id", "price_before"]])
    rows = []
    for season in sorted(history["season"].unique()):
        before = averages[(averages["season"] == season - 1) & (averages["count"] >= FULL_PRICE_GAMES)]
        priced = first[first["season"] == season].merge(before, on="player_id")
        # A season needs round-by-round numbers to be charted (2014 on).
        if len(priced) < 100 or season < 2014:
            continue
        ratio = (priced["price_before"] / priced["mean"]).median()
        if season == 2021:
            ratio /= SHORT_QUARTERS_SCALE
        rows.append({"season": int(season), "start": round(float(ratio), 1), "players": len(priced)})
    full = prices_2027[prices_2027["rule_note"].str.startswith(f"{FULL_PRICE_GAMES}+ games")]
    rows.append({"season": 2027, "start": round(float((full["price_2027"] / full["priced_at"]).median()), 1),
                 "players": len(full)})
    return pd.DataFrame(rows)


def magic_numbers(bit_data: Path, prices_2027: pd.DataFrame) -> pd.DataFrame:
    history = pd.read_parquet(bit_data / "af_price_history.parquet")
    by_round = pd.read_parquet(bit_data / "af_magic_numbers.parquet").dropna(subset=["magic_number"])
    # Round 0 is the Opening Round (2024 and 2025). AFL Fantasy moves its prices
    # together with Round 1's, so its few games say little on their own: the chart's
    # Round 0 is the season's starting number instead.
    by_round = by_round[by_round["round"] >= 1].copy()
    by_round.loc[by_round["season"] == 2020, "magic_number"] /= SHORT_QUARTERS_SCALE

    starts = starting_magic_numbers(history, prices_2027)
    start_rows = starts.assign(round=0, magic_number=starts["start"])[["season", "round", "magic_number", "players"]]
    out = pd.concat([start_rows, by_round[["season", "round", "magic_number", "players"]]])
    out = out.merge(starts[["season", "start"]], on="season")
    out["share_of_start"] = (out["magic_number"] / out["start"]).round(5)
    out["magic_number"] = out["magic_number"].round(1)
    return out.sort_values(["season", "round"]).reset_index(drop=True)


def decay_averages(magic: pd.DataFrame, latest: int = 2026) -> pd.DataFrame:
    """The average share of its start a season keeps at each round, over the last 3 seasons,
    the last 5 and every season. A round is averaged only when at least half the window's
    seasons reached it, so a late round one long season had does not stand for them all."""
    seasons = magic[(magic["season"] <= latest)]
    out = pd.DataFrame({"round": sorted(seasons["round"].unique())})
    for name, first in (("last_3", latest - 2), ("last_5", latest - 4), ("all", seasons["season"].min())):
        window = seasons[seasons["season"] >= first]
        size = window["season"].nunique()
        stats = window.groupby("round")["share_of_start"].agg(["mean", "count"])
        stats.loc[stats["count"] * 2 < size, "mean"] = float("nan")
        out[name] = out["round"].map(stats["mean"].round(5))
    return out


def discount_of(rule_note: str) -> float:
    """The percentage AFL Fantasy's published rules take off a player's average to price him:
    none for 10 or more games in 2026, 3% for each game short of 10, 30% for missing 2026 and
    35% for two or more seasons out. A player with no average (a draftee) has none to discount."""
    if rule_note.startswith(f"{FULL_PRICE_GAMES}+ games"):
        return 0.0
    match = re.search(r"(\d+)% off", rule_note)
    return float(match.group(1)) if match else float("nan")


def season_averages(bit_data: Path, season: int) -> pd.DataFrame:
    """Each player's AFL Fantasy average and games in a season, from his score in each round
    he played. Worked out this way, 2026's averages match AFL Fantasy's own to within half a
    point for 98.7% of players."""
    history = pd.read_parquet(bit_data / "af_price_history.parquet", columns=["season", "player_id", "score"],
                              filters=[("season", "=", season)])
    played = history[history["score"].notna()].groupby("player_id")["score"]
    return pd.DataFrame({f"avg_{season}": played.mean().round(1), f"games_{season}": played.size()})


def season_badge(badge_maps: dict[str, dict[str, str]], player_id: int, season: int) -> str:
    """The player's jumper badge in a season, as the BIT app finds it: the season's own entry
    when his club or number that year differs from his career badge, else the career badge."""
    key = f"CD_I{player_id}"
    badge = badge_maps.get(str(season), {}).get(key) or badge_maps["default"].get(key)
    if badge is None:
        raise ValueError(f"no jumper badge for player {player_id} in {season}")
    return badge


def article_badges(badge_maps: dict[str, dict[str, str]], path: Path = Path("data/afl_fantasy_pricing/players.csv")) -> pd.DataFrame:
    """Fill in the badge of each player the pricing article names, for the season it names him in."""
    players = pd.read_csv(path)
    players["badge"] = [season_badge(badge_maps, int(row.player_id), int(row.season)) for row in players.itertuples()]
    players.to_csv(path, index=False)
    return players


def badge_for(row: pd.Series, badge_map: dict[str, str]) -> str:
    """The player's jumper badge: his latest club and number, when that is his 2027 club;
    otherwise (a new club, or a draftee) his 2027 club's jumper with no number yet."""
    club = CLUB_IDS[row["club_2027"]]
    if pd.notna(row["player_id"]):
        key = badge_map.get(f"CD_I{int(row['player_id'])}")
        if key and key.rsplit("_", 1)[0] == club:
            return key
    return f"{club}_blank"


def deduplicate_badge_svg(svg_text: str) -> str:
    """Collapse the repeated 1px-offset shield shadow paths into one <defs> path plus <use>."""
    text = svg_text.rstrip()
    matches = list(SHADOW_PATH_RE.finditer(text))
    if not matches:
        return text + "\n"
    shadow_d, shadow_style = matches[0].group(1), matches[0].group(2)
    shadow = [m for m in matches if m.group(1) == shadow_d and m.group(2) == shadow_style]
    if len(shadow) < 2:
        return text + "\n"
    defs = f'<defs><path id="s" d="{shadow_d}" style="{shadow_style}" transform="scale(1.33333 -1.33333)"/></defs>'
    uses = "".join(f'<use href="#s" x="{m.group(3)}" y="{m.group(4)}"/>' for m in shadow)
    return text[:shadow[0].start()] + defs + uses + text[shadow[-1].end():] + "\n"


def default_bit_data() -> Path:
    env = os.environ.get("BIT_DATA_DIR")
    return Path(env) if env else REPO_ROOT.parent / "bit-data"


def default_bit_web() -> Path:
    env = os.environ.get("BIT_REPO_DIR")
    return (Path(env) / "web") if env else REPO_ROOT.parent / "BIT" / "web"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--bit-data", default=default_bit_data(), type=Path)
    parser.add_argument("--bit", default=default_bit_web(), type=Path)
    args = parser.parse_args()

    Path("data").mkdir(exist_ok=True)
    prices = pd.read_parquet(args.bit_data / "af_prices_2027.parquet")

    badge_maps = json.loads((args.bit / "lib/generated/player-jumper-badges.json").read_text())["by_id"]
    badge_map = badge_maps["default"]
    prices["club_id"] = prices["club_2027"].map(CLUB_IDS)
    prices["club_abbr"] = prices["club_id"].map(CLUB_ABBRS)
    prices["badge"] = prices.apply(badge_for, axis=1, badge_map=badge_map)
    prices["discount"] = prices["rule_note"].map(discount_of)
    played_2025 = season_averages(args.bit_data, 2025)
    prices = prices.merge(played_2025, left_on="player_id", right_index=True, how="left")
    prices["games_2025"] = prices["games_2025"].astype("Int64")
    columns = ["player_id", "player", "club_2027", "club_id", "club_abbr", "badge", "position", "price_2027", "priced_at",
               "discount", "avg_2026", "games_2026", "avg_2025", "games_2025"]
    prices[columns].sort_values("price_2027", ascending=False).to_csv("data/af_prices_2027.csv", index=False)
    print(f"wrote data/af_prices_2027.csv: {len(prices)} players")

    magic = magic_numbers(args.bit_data, prices)
    magic.to_csv("data/af_magic_numbers.csv", index=False)
    decay_averages(magic).to_csv("data/af_magic_decay.csv", index=False)
    print("starting magic numbers:", magic[magic["round"] == 0].set_index("season")["magic_number"].to_dict())

    article = article_badges(badge_maps)
    print(f"wrote the badges of the {len(article)} players the pricing article names")

    badges_dir, logos_dir = Path("assets/badges"), Path("assets/team-logos")
    shutil.rmtree(badges_dir, ignore_errors=True)
    badges_dir.mkdir(parents=True)
    logos_dir.mkdir(parents=True, exist_ok=True)
    clubs = sorted(set(CLUB_IDS.values()))
    for club in clubs:
        raw = (args.bit / f"public/jumper-badges/{club}_blank.svg").read_text(encoding="utf-8")
        (badges_dir / f"{club}.svg").write_text(deduplicate_badge_svg(raw), encoding="utf-8", newline="\n")
        shutil.copy(args.bit / f"public/team-logos/{club}.svg", logos_dir / f"{club}.svg")
    print(f"wrote {len(clubs)} club shield badges and {len(clubs)} club logos")


if __name__ == "__main__":
    main()
