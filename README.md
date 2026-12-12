# BIT Fantasy

The site at [bitinthat.netlify.app](https://bitinthat.netlify.app): ownership charts for AFL Fantasy and SuperCoach, and AFL Fantasy pricing tools.
It is a [Quarto](https://quarto.org) website whose pages run R.
Everything a page shows comes from files in this repo, so it builds on any machine with no other repo and no internet.

## What is where

```
_quarto.yml                 the site: navigation, theme, what gets published
index.qmd  404.qmd          the home page and the not-found page
ownership/                  the ownership pages, and the pricing article
pricing/                    the pricing pages
modules/                    R the pages share
  ownership.R               the ownership data: which season, and everything worked out from it
  ticker.R                  the ownership chart's place on a page
  badges.R                  players' jumper badges
  build_chart_files.R       run by Quarto before every render: writes the charts' data
assets/                     styles, the charts' JavaScript, badges, club logos, the logo
data/
  ownership/<season>/       one pre-season's ownership: four parquet files
  *.csv                     prices, magic numbers and the fixture, for the pricing pages
  afl_fantasy_pricing/      the pricing article's tables, typed in by hand
dev/                        scripts run by hand: they refresh data/ and assets/, and check the built site
renv.lock  renv/            the R packages the pages need, and their versions
.github/workflows/          publishing
```

Git ignores `_site/` (the built site) and `ownership/json_data/` (the charts' data, which a render rebuilds when it has changed).

## Building it

It needs Quarto 1.7 and R 4.3.1.
The first time, start R in this folder and run `renv::restore()` to install the packages.

```
quarto render       # builds the whole site into _site/, in about four minutes
quarto preview      # serves it at localhost:22222 and rebuilds a page when it is saved
```

If the R on your PATH is not 4.3.1, point Quarto at it first, for example `export QUARTO_R="C:/Program Files/R/R-4.3.1/bin"`.

After a render, `uv run dev/check_site.py` opens every built page in a browser, at a desktop's width and a phone's, and lists anything broken: a page or file that is missing, a script error, a chart or table that didn't draw.
The first time, `uv run --with playwright playwright install chromium` fetches the browser it uses.

## Publishing

`.github/workflows/publish.yml` renders the site on GitHub and uploads it to Netlify.
It runs on a push to `main`, or by hand from the Actions tab.
Netlify builds nothing itself, so it stays on its free plan, and GitHub's runners are free while the repo is public.
The workflow needs the `NETLIFY_AUTH_TOKEN` secret, and `_publish.yml` names the Netlify site.

GitHub switched the workflow's old hourly version off for inactivity, so press "Enable workflow" once on the Actions tab.

## The ownership data

The ownership pages show one pre-season.
`OWNERSHIP_SEASON` in `modules/ownership.R` says which, and the season's four files are in `data/ownership/<season>/`:

| File | A row is | Columns |
| --- | --- | --- |
| `af_snapshots.parquet`, `sc_snapshots.parquet` | a player at a snapshot | `id`, `snapshot_time` (UTC, whole seconds), `ownership` (the game's own percentage) |
| `af_players.parquet`, `sc_players.parquet` | a player | `id`, `feed_id`, `first_name`, `last_name`, `position` (such as `DEF/MID`), `price`, `badge` |

`id` is the game's own id for a player.
`feed_id` is Champion Data's id for him, which is also AFL Fantasy's `id`.
`badge` is his jumper badge, such as `CD_T40_10`; `dev/ownership_badges.py` fills it in.

From these, `modules/ownership.R` works out the daily tables, and `modules/build_chart_files.R` writes the charts' files before every render.
Nothing else is stored.

The 2026 files hold every hourly snapshot from 21 January to 20 March 2026, as collected by the [data-automation](https://github.com/bit-in-that/data-automation) repo (`2026/output/`).

### Showing a new pre-season

1. Put the new season's four files in `data/ownership/<season>/`, with the names and columns above.
2. Run `python dev/ownership_badges.py <season>` to fill in the badges (it needs the BIT app's repo beside this one).
3. Set `OWNERSHIP_SEASON` in `modules/ownership.R`.
4. Set `OWNERSHIP_DEFAULT_PLAYER`, just below it, to the player each chart should open on.
   SuperCoach can renumber its players between seasons, and a chart opens on the most owned player when its list doesn't have the one named.
5. Run `quarto render`, then `uv run dev/check_site.py`.
   Open the three ownership pages too, and look at the dates, the first player shown, the badges, and the price buttons on the Compare players page.
6. Delete the old season's folder from `data/ownership/`.

Things that are set for 2026 and may need a look:

- The price bands on the Compare players page are cut for 2026's prices (`ownership/comparison.qmd`).
  The top band has no upper limit, but the cuts between bands may want moving.
- `TEAM_SIZE` in `modules/ownership.R` is 30 for both games.
  The SuperCoach page's own explanation divides by 31.
- The pages take a snapshot's day to be the day before it was taken (`ownership_daily` in `modules/ownership.R`), which suited one snapshot each morning.

### Collecting a season's snapshots

Nothing in this repo collects snapshots yet.
In 2026 the data-automation repo did it, with an hourly GitHub Action that read:

- AFL Fantasy: `https://fantasy.afl.com.au/json/fantasy/players.json` - each player's `id`, `firstName`, `lastName`, `position`, `price`, `squadId`, and `ownership` by round id.
  `rounds.json` beside it lists the rounds.
- SuperCoach: `https://www.supercoach.com.au/<year>/api/afl/classic/v1/players-cf?year=<year>&round=<round>&embed=player_stats,positions` - each player's `id`, `feed_id`, `first_name`, `last_name`, `positions`, and `player_stats[0].owned` and `.price`.

A job that does the same here should keep three rules:

- Save only `id`, `snapshot_time` and `ownership`.
  The player lists are written once, and again if players are added or prices or positions change.
  A player his game's list doesn't have is left out of the pages.
- Do not rewrite one file for the whole season on `main` every hour.
  Every rewrite stays in Git's history for good, and a pre-season of them is about a gigabyte.
  Save a small file a day, on a branch of its own that is deleted once the season's four files are on `main`.
- A commit made by a workflow does not start other workflows, so the publish needs a trigger of its own (`workflow_run`, or a timer).

## The pricing data

`data/*.csv` and the images in `assets/badges/` and `assets/team-logos/` are written by two scripts, run by hand:

```
"C:/Program Files/R/R-4.5.2/bin/Rscript.exe" --vanilla dev/fetch_fixture.R 2027    # the fixture, from the AFL (needs fitzRoy)
python dev/prepare_data.py                                                         # the rest, from the bit-data and BIT repos beside this one
```

The pricing pages are written for the 2027 season: its year is in their file names, headings and text, in the navigation in `_quarto.yml`, in the cards on `index.qmd`, and in `dev/prepare_data.py`.
A new pricing season means going through each of those.

## The logo

`uv run dev/generate_brand.py` draws `assets/brand/` from the BIT app's molecule and the Kanit font in `dev/fonts/`.
