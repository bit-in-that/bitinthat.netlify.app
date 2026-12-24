# BIT Fantasy

The site at [bitinthat.netlify.app](https://bitinthat.netlify.app): ownership charts for AFL Fantasy and SuperCoach, and AFL Fantasy pricing tools.
It is a [Quarto](https://quarto.org) website whose pages run R.
Everything a page shows comes from files in this repo, so it builds on any machine with no other repo and no internet.
The one exception is a pre-season still being collected: its ownership is on the repo's `ownership-data` branch until the season is over (see [The ownership data](#the-ownership-data)).

## What is where

```
_quarto.yml                 the site: navigation, theme, what gets published
index.qmd  404.qmd          the home page and the not-found page
ownership/                  the ownership pages, and the pricing article
pricing/                    the pricing pages
modules/                    R the pages share
  ownership.R               the ownership data: which seasons, and everything worked out from it
  ticker.R                  the ownership chart's place on a page
  badges.R                  players' jumper badges
  build_chart_files.R       run by Quarto before every render: writes the charts' data
assets/                     styles, badges, club logos, the logo, and the charts' JavaScript
  bf-ticker.js              the ownership charts
  bf-share.js               their Share button: the chart as a picture, and the ways to post it
  bf-charts.js              the pricing pages' charts, in the site's colours
collect/ownership.py        saves ownership snapshots, and builds a season's files from them
collect/collect_loop.sh     the Action's loop: a snapshot every half hour for about 5 and a half hours
data/
  ownership/<season>/       one pre-season's ownership: four parquet files
  jumper_badges.csv         each player's jumper badge, for the ownership snapshots
  *.csv                     prices, magic numbers and the fixture, for the pricing pages
  afl_fantasy_pricing/      the pricing article's tables, typed in by hand
dev/                        scripts run by hand: they refresh data/ and assets/, and check the built site
renv.lock  renv/            the R packages the pages need, and their versions
.github/workflows/          collecting ownership, and publishing
```

Git ignores `_site/` (the built site), `ownership/json_data/` (the charts' data, which a render rebuilds when it has changed) and `.ownership-data/` (a checkout of the data branch).

## Building it

It needs Quarto 1.7 and R 4.3.1.
The first time, start R in this folder and run `renv::restore()` to install the packages.

```
uv run collect/ownership.py pull    # the pre-season being collected, from GitHub (see below)
quarto render                       # builds the whole site into _site/, in about four minutes
quarto preview                      # serves it at localhost:22222 and rebuilds a page when it is saved
```

Without the `pull`, the ownership pages show the newest season committed to `data/ownership/`.

If the R on your PATH is not 4.3.1, point Quarto at it first, for example `export QUARTO_R="C:/Program Files/R/R-4.3.1/bin"`.

After a render, `uv run dev/check_site.py` opens every built page in a browser, at a desktop's width and a phone's, and lists anything broken: a page or file that is missing, a script error, a chart or table that didn't draw, an ownership chart that Share makes no picture of, or whose Share pop-up puts its buttons over the picture.
The first time, `uv run --with playwright playwright install chromium` fetches the browser it uses.

## Publishing

`.github/workflows/publish.yml` renders the site on GitHub and uploads it to Netlify.
It runs on a push to `main`, after each ownership snapshot (so every half hour in a pre-season, and never out of season), or by hand from the Actions tab.
Netlify builds nothing itself, so it stays on its free plan, and GitHub's runners are free while the repo is public.
The workflow needs the `NETLIFY_AUTH_TOKEN` secret, and `_publish.yml` names the Netlify site.

GitHub switched the workflow's old hourly version off for inactivity, so press "Enable workflow" once on the Actions tab.

## Sharing a chart

Share, on an ownership chart, paints what is on the screen as a picture to post, 1080 pixels wide.
One player is his badge, name and number in his club's colours, over his line; several are a list, each with his line, number and change.
The reader's browser makes the picture, so nothing is uploaded or kept.

On a phone the picture goes to the phone's own share menu, which has X and Instagram in it.
On a computer a site can't hand X or Instagram a picture.
So "Post on X" copies the picture and opens X with the post's words written, for the reader to paste the picture in, and "Post on Instagram" saves the picture and opens Instagram.

## The ownership data

The ownership pages show one pre-season of each game.
Each game shows the newest season in `data/ownership/` that has its files, so a game that hasn't opened for a new season yet goes on showing its last one, with a line saying so.
A season's four files are:

| File | A row is | Columns |
| --- | --- | --- |
| `af_snapshots.parquet`, `sc_snapshots.parquet` | a player at a snapshot | `id`, `snapshot_time` (UTC, whole seconds), `ownership` (the game's own percentage) |
| `af_players.parquet`, `sc_players.parquet` | a player | `id`, `feed_id`, `first_name`, `last_name`, `position` (such as `DEF/MID`), `price`, `badge` |

`id` is the game's own id for a player.
`feed_id` is Champion Data's id for him, which is also AFL Fantasy's `id`.
`badge` is his jumper badge, such as `CD_T40_10`.

From these, `modules/ownership.R` works out the daily tables, and `modules/build_chart_files.R` writes the charts' files before every render.
Nothing else is stored.

The 2026 files hold every hourly snapshot from 21 January to 20 March 2026, as collected by the [data-automation](https://github.com/bit-in-that/data-automation) repo (`2026/output/`).

### Collecting a pre-season

`.github/workflows/collect-ownership.yml` runs `collect/collect_loop.sh`, which runs `collect/ownership.py snapshot` every half hour, on the hour and at half past, for about 5 and a half hours.
After each snapshot it pushes the file to the `ownership-data` branch and starts a publish of the site.
When the loop ends the run starts the next run of the workflow, so there is always one going.
A run that finds a game saved in the last 25 minutes leaves it alone, so the hand-over doesn't save twice.

The timing is done by the job itself because GitHub's scheduler can't be relied on: in the first day it started the workflow's schedule only every 3 to 5 hours, not every half hour.
The schedule is kept as a restart, for if the chain ever breaks (a run is cancelled, or GitHub has an outage), and starts the loop again within a few hours.
The job keeps one GitHub runner busy all pre-season, which is free while the repo is public.
The loop stops, and doesn't start another, once the pre-season is over.
Each half hour it saves one snapshot of each game to the `ownership-data` branch, which holds nothing but data:

```
<season>/af_players.parquet              the player list, in the columns above
<season>/af_snapshots/<time>.parquet     one snapshot: id, snapshot_time, ownership
<season>/sc_players.parquet  <season>/sc_snapshots/...
```

A snapshot is a new file of about 7 KB that is never rewritten, so a pre-season adds about 30 MB a game to that branch and nothing to `main`.
The player list is rewritten only when a player is added or his details change, and a player who leaves the list keeps his row.
The publish each snapshot starts runs `collect/ownership.py pull`, which joins each season's snapshots into the four files above, and renders the site from them.

It reads:

- AFL Fantasy: `https://fantasy.afl.com.au/json/fantasy/players.json` - each player's `id`, `firstName`, `lastName`, `position`, `price`, `squadId`, and `ownership` by round id.
  `rounds.json` beside it lists the rounds.
- SuperCoach: `https://www.supercoach.com.au/<season>/api/afl/classic/v1/players-cf?year=<season>&round=<round>&embed=player_stats,positions` - each player's `id`, `feed_id`, `first_name`, `last_name`, `positions`, and `player_stats[0].owned` and `.price`.

The season and the pre-season come from AFL Fantasy's `rounds.json`: the season is the year of its first round, and the pre-season lasts until that round ends.
Outside it the job saves nothing, and it starts collecting again by itself when AFL Fantasy opens the next season.
Round ids restart each season, so before AFL Fantasy's first snapshot of a season, if its players still have ownership for any round but the first, that is last season's and nothing is saved for AFL Fantasy.
Once the season has an AFL Fantasy snapshot this check is skipped, so ownership for later rounds appearing during the first round doesn't stop collection.

A run fails, and GitHub emails about it, when AFL Fantasy can't be read, when SuperCoach can't be read after it has given a snapshot that season, or when a snapshot can't be pushed.
It is marked failed only at the end of its loop, after it has started the next run.
Before SuperCoach's first snapshot of a season its failures are only warnings on the run, because its site refuses requests before it opens too.
So once SuperCoach should be open, check that its page has switched to the new season; if it hasn't, the run's warning says what SuperCoach answered.

A player's badge comes from `data/jumper_badges.csv`, because the BIT app's badge map isn't on GitHub's runners.
`python dev/ownership_badges.py` rewrites it from the BIT app's repo beside this one; run it, and commit the file, when numbers change.
The collector checks each badge against the club AFL Fantasy has him at, and gives a player with no number there his club's blank jumper.
If AFL Fantasy's list can't be read, SuperCoach's snapshot is still saved, and each SuperCoach player keeps the badge already stored for him.

GitHub turns off a scheduled workflow after 60 days with no activity in the repo.
Out of season nothing may be committed for that long, so when a game opens, check the Actions tab and press "Enable workflow" on "Collect ownership" if it asks.

### Finishing a pre-season

Once the pre-season is over:

1. Run `uv run collect/ownership.py pull --final`, which writes the season's four files to `data/ownership/<season>/` without the `.gitignore` that keeps a season being collected out of Git.
2. Set `OWNERSHIP_DEFAULT_PLAYER` in `modules/ownership.R` to the player each chart should open on.
   SuperCoach can renumber its players between seasons, and a chart opens on the most owned player when its list doesn't have the one named.
3. Run `quarto render`, then `uv run dev/check_site.py`.
   Open the three ownership pages too, and look at the dates, the first player shown, the badges, and the price bands on the Compare players page.
4. Commit the season's folder, delete the old season's folder from `data/ownership/`, and merge to `main`.
5. Delete the `ownership-data` branch on GitHub, so its snapshot history doesn't stay in the repo for good.
   The collector starts a new one when the next pre-season begins.

Things that may need a look each season:

- The price bands on the Compare players page are cut for 2026's prices (`ownership/comparison.qmd`).
  They still spread 2027's prices much the same way.
- `TEAM_SIZE` in `modules/ownership.R` is 30 for both games.
  The SuperCoach page's own explanation divides by 31.
- The pages take a snapshot's day to be the day before it was taken (`ownership_daily` in `modules/ownership.R`), which suited one snapshot each morning.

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
