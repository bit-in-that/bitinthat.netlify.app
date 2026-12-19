# /// script
# requires-python = ">=3.12"
# dependencies = ["pyarrow"]
# ///
"""Collect the games' pre-season ownership, and turn it into the files the site reads.

    uv run collect/ownership.py snapshot [FOLDER]    save one snapshot of each game into FOLDER
    uv run collect/ownership.py pull [--final]       build data/ownership/<season>/ from the
                                                     ownership-data branch on GitHub

`snapshot` is what collect/collect_loop.sh (run by .github/workflows/collect-ownership.yml) runs every
half hour, in a checkout of the ownership-data branch. That branch holds only data, one folder a season:

    <season>/af_players.parquet           the game's player list, in the site's columns
    <season>/af_snapshots/<time>.parquet  one snapshot: id, snapshot_time, ownership
    <season>/sc_players.parquet  <season>/sc_snapshots/...

A snapshot is a new file that is never rewritten, so the branch only grows by what is new. The
player list is rewritten only when a player is added or his details change, and a player who
leaves the list keeps his row.

`pull` fetches the branch and joins each season's snapshots into the four files README.md
describes, in data/ownership/<season>/. The publish workflow runs it before every render. A
folder it writes ignores itself in Git (it holds a .gitignore of `*`), because a season still
being collected changes every half hour; `--final` leaves that out, for committing a finished season.

The pre-season runs until AFL Fantasy's first round of the season ends, and the season is that
round's year. Outside it, `snapshot` saves nothing.
"""

from __future__ import annotations

import argparse
import csv
import gzip
import io
import json
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
import urllib.error
import urllib.request
from datetime import UTC, datetime
from pathlib import Path

import pyarrow as pa
import pyarrow.parquet as pq

REPO_ROOT = Path(__file__).resolve().parent.parent
DATA_BRANCH = "ownership-data"

AF_PLAYERS = "https://fantasy.afl.com.au/json/fantasy/players.json"
AF_ROUNDS = "https://fantasy.afl.com.au/json/fantasy/rounds.json"
SC_PLAYERS = ("https://www.supercoach.com.au/{season}/api/afl/classic/v1/players-cf"
              "?year={season}&round={round}&embed=player_stats,positions")
GAME_NAMES = {"af": "AFL Fantasy", "sc": "SuperCoach"}
HEADERS = {
    "User-Agent": "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Safari/537.36",
    "Accept": "application/json",
}

PLAYERS_SCHEMA = pa.schema([
    ("id", pa.int32()), ("feed_id", pa.int32()), ("first_name", pa.string()), ("last_name", pa.string()),
    ("position", pa.string()), ("price", pa.int32()), ("badge", pa.string()),
])
SNAPSHOT_SCHEMA = pa.schema([
    ("id", pa.int32()), ("snapshot_time", pa.timestamp("us", tz="UTC")), ("ownership", pa.float64()),
])


# What `snapshot` exits with when the pre-season is over, so collect/collect_loop.sh can stop.
PRESEASON_OVER = 3


class NotOpen(Exception):
    """The game answered, but has no ownership for the season yet."""


def fetch_json(url: str):
    request = urllib.request.Request(url, headers=HEADERS)
    with urllib.request.urlopen(request, timeout=60) as response:
        body = response.read()
    # AFL Fantasy's files come gzipped whatever the request accepts.
    if body[:2] == b"\x1f\x8b":
        body = gzip.decompress(body)
    return json.loads(body)


# How SuperCoach is asked, in turn, until one is answered. Its site sits behind a bot filter that
# refused every Python request in 2027's first runs; the 2026 collector got through with R's
# httr2, which is libcurl, so curl with httr2's sort of User-Agent goes first.
SC_CURL_AGENT = "httr2/1.2.1 r-curl/6.4.0 libcurl/8.5.0"


def fetch_supercoach(url: str):
    """SuperCoach's JSON, from the first way of asking that gets an answer. When none does, the
    error lists what each was told."""
    told = []
    if shutil.which("curl"):
        result = subprocess.run(
            ["curl", "--silent", "--show-error", "--compressed", "--location", "--max-redirs", "10",
             "--max-time", "60", "--user-agent", SC_CURL_AGENT, "--header", "Accept: application/json",
             "--write-out", "\n%{http_code}", url],
            capture_output=True, check=False,
        )
        body, _, status = result.stdout.rpartition(b"\n")
        if result.returncode != 0:
            said = result.stderr.decode(errors="replace").strip() or f"exit {result.returncode}"
            told.append(said if said.startswith("curl:") else f"curl: {said}")
        elif status != b"200":
            told.append(f"curl: HTTP {status.decode(errors='replace') or '-'}")
        else:
            try:
                return json.loads(body)
            except ValueError:
                told.append("curl: HTTP 200, not JSON")
    try:
        return fetch_json(url)
    except urllib.error.HTTPError as error:
        told.append(f"python: HTTP {error.code}")
    except (OSError, ValueError) as error:
        told.append(f"python: {type(error).__name__}: {error}")
    raise ConnectionRefusedError(f"{url} refused every request ({'; '.join(told)})")


def now_utc() -> datetime:
    return datetime.now(UTC).replace(microsecond=0)


# --- The pre-season ------------------------------------------------------------------------------

def preseason(rounds: list[dict]) -> dict:
    """The season's first round: its year is the season, and its end ends the pre-season."""
    first = min(rounds, key=lambda r: r["startDate"])
    return {
        "season": int(first["startDate"][:4]),
        "round_id": str(first["id"]),
        "round_number": first["roundNumber"],
        "ends": datetime.fromisoformat(first["endDate"]),
    }


# --- Each game's players and ownership -----------------------------------------------------------

def read_badges(path: Path) -> dict[int, str]:
    """Each player's jumper badge, by Champion Data's id (dev/ownership_badges.py writes the file)."""
    if not path.exists():
        return {}
    with path.open(encoding="utf-8", newline="") as file:
        return {int(row["player_id"]): row["badge"] for row in csv.DictReader(file)}


def badge_for(feed_id: int | None, squad_id: int | None, badges: dict[int, str]) -> str | None:
    """His number at his club, or his club's blank jumper when his badge is another club's or he
    has no number yet. None when AFL Fantasy doesn't list him, so his club isn't known."""
    if feed_id is None or squad_id is None:
        return None
    club = f"CD_T{squad_id}"
    badge = badges.get(feed_id, "")
    return badge if badge.startswith(f"{club}_") else f"{club}_blank"


def check_af_new_season(players: list[dict], round_id: str) -> None:
    """Before the season's first AFL Fantasy snapshot: round ids restart each season, so ownership
    for any round but the first is last season's, and the list hasn't been reset yet."""
    other_rounds = {key for p in players for key in (p.get("ownership") or {}) if key != round_id}
    if other_rounds:
        raise NotOpen(f"{GAME_NAMES['af']} still has last season's ownership "
                      f"(rounds {', '.join(sorted(other_rounds, key=int))})")


def af_tables(players: list[dict], round_id: str, badges: dict[int, str]) -> tuple[list[dict], list[dict]]:
    """AFL Fantasy's list and ownership. Its id is Champion Data's, so it is its own feed_id."""
    listed, owned = [], []
    for p in players:
        listed.append({
            "id": p["id"], "feed_id": p["id"], "first_name": p["firstName"], "last_name": p["lastName"],
            "position": "/".join(p["position"]), "price": p["price"],
            "badge": badge_for(p["id"], p["squadId"], badges),
        })
        owned.append({"id": p["id"], "ownership": (p.get("ownership") or {}).get(round_id)})
    return listed, owned


def sc_tables(players: list[dict], squads: dict[int, int], badges: dict[int, str]) -> tuple[list[dict], list[dict]]:
    """SuperCoach's list and ownership. squads: each player's club in AFL Fantasy, by feed_id."""
    listed, owned = [], []
    for p in players:
        stats = (p.get("player_stats") or [{}])[0]
        feed_id = p.get("feed_id")
        listed.append({
            "id": p["id"], "feed_id": feed_id, "first_name": p["first_name"], "last_name": p["last_name"],
            "position": "/".join(pos["position"] for pos in p.get("positions") or []),
            "price": stats.get("price", p.get("price")),
            "badge": badge_for(feed_id, squads.get(feed_id), badges),
        })
        owned.append({"id": p["id"], "ownership": stats.get("owned")})
    return listed, owned


def check_owned(owned: list[dict], game: str) -> None:
    if not owned or not any(row["ownership"] for row in owned):
        raise NotOpen(f"{GAME_NAMES[game]} lists {len(owned)} players and none is owned")


# --- Saving --------------------------------------------------------------------------------------

def players_table(rows: list[dict]) -> pa.Table:
    rows = sorted(rows, key=lambda row: row["id"])
    return pa.Table.from_pylist(rows, schema=PLAYERS_SCHEMA)


def save_players(path: Path, listed: list[dict]) -> bool:
    """Write the list if it has changed, keeping the row of anyone it no longer has, and a player's
    stored badge when there is no new one for him."""
    if path.exists():
        kept = {row["id"]: row for row in pq.read_table(path).to_pylist()}
        old = players_table(list(kept.values()))
        for row in listed:
            stored = kept.get(row["id"])
            if row["badge"] is None and stored is not None:
                row = {**row, "badge": stored["badge"]}
            kept[row["id"]] = row
        new = players_table(list(kept.values()))
        if new.equals(old):
            return False
    else:
        new = players_table(listed)
    path.parent.mkdir(parents=True, exist_ok=True)
    pq.write_table(new, path)
    return True


def save_snapshot(folder: Path, owned: list[dict], taken: datetime) -> Path:
    table = pa.Table.from_pylist(
        [{"id": row["id"], "snapshot_time": taken, "ownership": row["ownership"]} for row in owned],
        schema=SNAPSHOT_SCHEMA,
    ).sort_by("id")
    folder.mkdir(parents=True, exist_ok=True)
    path = folder / f"{taken:%Y%m%dT%H%M%SZ}.parquet"
    pq.write_table(table, path)
    return path


def latest_snapshot(folder: Path) -> datetime | None:
    """When the newest snapshot in a game's snapshot folder was taken, from its file's name."""
    names = sorted(path.stem for path in folder.glob("*.parquet"))
    return datetime.strptime(names[-1], "%Y%m%dT%H%M%SZ").replace(tzinfo=UTC) if names else None


def snapshot(root: Path, badges_path: Path, games: list[str], min_gap: float = 0) -> int:
    """Save one snapshot of each game. A failure is an error once the game has a snapshot this
    season, and always for AFL Fantasy, which says when the pre-season is; before SuperCoach
    opens, its failures are only warnings, since its site refuses requests then too.

    min_gap: minutes. A game whose newest snapshot is younger than this is left alone, so a run
    that starts soon after the last one ended doesn't save twice.

    Returns 0, 1 when a game failed, or PRESEASON_OVER."""
    window = preseason(fetch_json(AF_ROUNDS))
    season = window["season"]
    if now_utc() >= window["ends"]:
        print(f"The {season} pre-season ended {window['ends']:%d %B %Y}; nothing to collect.")
        return PRESEASON_OVER

    folder = root / str(season)
    for game in list(games):
        newest = latest_snapshot(folder / f"{game}_snapshots")
        if newest and (now_utc() - newest).total_seconds() < min_gap * 60:
            print(f"{GAME_NAMES[game]} {season}: last snapshot {newest:%H:%M} UTC is under {min_gap:g} minutes old; skipped.")
            games.remove(game)
    if not games:
        return 0

    badges = read_badges(badges_path)
    # SuperCoach takes each player's club from AFL Fantasy's list; without it, each stored badge is kept.
    af_players: list[dict] | Exception
    try:
        af_players = fetch_json(AF_PLAYERS)
        squads = {p["id"]: p["squadId"] for p in af_players}
    except Exception as error:  # noqa: BLE001 - reported as AFL Fantasy's failure below
        af_players, squads = error, {}
    failed = False
    for game in games:
        started = any((folder / f"{game}_snapshots").glob("*.parquet"))
        try:
            if game == "af":
                if isinstance(af_players, Exception):
                    raise af_players
                players, taken = af_players, now_utc()
                if not started:
                    check_af_new_season(players, window["round_id"])
                listed, owned = af_tables(players, window["round_id"], badges)
            else:
                players = fetch_supercoach(SC_PLAYERS.format(season=season, round=window["round_number"]))
                taken = now_utc()
                if not isinstance(players, list):
                    raise NotOpen(f"{GAME_NAMES[game]} answered with no player list")
                listed, owned = sc_tables(players, squads, badges)
            check_owned(owned, game)
        except Exception as error:  # noqa: BLE001 - each game is collected on its own
            fatal = started or (game == "af" and not isinstance(error, NotOpen))
            if isinstance(error, urllib.error.HTTPError):
                error = f"HTTP {error.code} from {error.url}"
            level = "error" if fatal else "warning"
            print(f"::{level}::{GAME_NAMES[game]} {season}: no snapshot ({error})")
            failed |= fatal
            continue
        changed = save_players(folder / f"{game}_players.parquet", listed)
        path = save_snapshot(folder / f"{game}_snapshots", owned, taken)
        total = sum(row["ownership"] or 0 for row in owned)
        print(f"{GAME_NAMES[game]} {season}: saved {path.relative_to(root).as_posix()}, {len(owned)} players, "
              f"ownership adding to {total:.0f}%" + ("; player list updated" if changed else ""))
    return 1 if failed else 0


# --- Building the site's files -------------------------------------------------------------------

def assemble(source: Path, dest: Path, final: bool) -> list[str]:
    """Join each season's snapshots on the data branch (source) into the site's four files."""
    built = []
    for season_dir in sorted(p for p in source.iterdir() if p.is_dir() and p.name.isdigit()):
        out = dest / season_dir.name
        for game in GAME_NAMES:
            players = season_dir / f"{game}_players.parquet"
            parts = sorted((season_dir / f"{game}_snapshots").glob("*.parquet"))
            if not players.exists() or not parts:
                continue
            out.mkdir(parents=True, exist_ok=True)
            snapshots = pa.concat_tables(pq.read_table(part, schema=SNAPSHOT_SCHEMA) for part in parts)
            pq.write_table(snapshots.sort_by([("snapshot_time", "ascending"), ("id", "ascending")]),
                           out / f"{game}_snapshots.parquet")
            shutil.copyfile(players, out / f"{game}_players.parquet")
            built.append(f"{out.relative_to(dest).as_posix()}/{game}: {len(parts)} snapshots")
        ignore = out / ".gitignore"
        if final:
            ignore.unlink(missing_ok=True)
        elif out.exists():
            ignore.write_text("# Built by collect/ownership.py pull from the ownership-data branch.\n*\n")
    return built


def git(*args: str, check: bool = True) -> subprocess.CompletedProcess:
    return subprocess.run(["git", *args], cwd=REPO_ROOT, capture_output=True, check=check)


def pull(remote: str, dest: Path, final: bool) -> int:
    found = git("ls-remote", "--exit-code", "--heads", remote, DATA_BRANCH, check=False)
    if found.returncode == 2:
        print(f"{remote} has no {DATA_BRANCH} branch yet; the pages show what data/ownership holds.")
        return 0
    if found.returncode != 0:
        sys.exit(f"could not reach {remote}: {found.stderr.decode().strip()}")
    # Only the newest commit is needed; on GitHub's runners, skip fetching the branch's history.
    depth = ["--depth", "1"] if os.environ.get("GITHUB_ACTIONS") else []
    git("fetch", "--quiet", *depth, remote, DATA_BRANCH)
    archive = git("archive", "--format=tar", "FETCH_HEAD").stdout
    with tempfile.TemporaryDirectory() as tmp:
        with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
            tar.extractall(tmp, filter="data")
        built = assemble(Path(tmp), dest, final)
    for line in built:
        print(f"wrote data/ownership/{line}")
    return 0


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    commands = parser.add_subparsers(dest="command", required=True)
    take = commands.add_parser("snapshot", help="save one snapshot of each game")
    take.add_argument("folder", nargs="?", default=REPO_ROOT / f".{DATA_BRANCH}", type=Path,
                      help="a checkout of the ownership-data branch")
    take.add_argument("--badges", default=REPO_ROOT / "data/jumper_badges.csv", type=Path)
    take.add_argument("--game", choices=list(GAME_NAMES), action="append", help="only this game (repeatable)")
    take.add_argument("--min-gap", default=0, type=float, metavar="MINUTES",
                      help="skip a game whose newest snapshot is younger than this")
    get = commands.add_parser("pull", help="build data/ownership/<season>/ from the ownership-data branch")
    get.add_argument("--remote", default="origin")
    get.add_argument("--dest", default=REPO_ROOT / "data/ownership", type=Path)
    get.add_argument("--final", action="store_true", help="for committing: don't make the folders ignore themselves")
    args = parser.parse_args()

    if args.command == "snapshot":
        return snapshot(args.folder, args.badges, args.game or list(GAME_NAMES), args.min_gap)
    return pull(args.remote, args.dest, args.final)


if __name__ == "__main__":
    sys.exit(main())
