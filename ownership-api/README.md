# Ownership API

The live side of the ownership charts: a job that saves every player's ownership on the hour, and the address the charts read it from.
It is its own small Netlify site, so the main site's hourly publish never touches it.

| Address | What it gives |
| --- | --- |
| `/api/ownership/af/history.json` | every hour saved this season, and every player with his ownership now |
| `/api/ownership/af/<id>.json` | one player's ownership at every hour saved |

`sc` in place of `af` is SuperCoach.
Between seasons both answer 404, and the charts show the last season's saved files (`ownership/json_data`).

## Going live

1. On Netlify, add a new site from this GitHub repository with `ownership-api` as its base directory.
   The hourly job and the store it saves to need no setting up.
2. Add a line to the main site's `_redirects`, with the new site's name in it, so the charts can read it as their own site:
   `/api/ownership/*  https://<new-site>.netlify.app/api/ownership/:splat  200`
3. Set `OWNERSHIP_API <- "/api/ownership"` in `modules/ticker.R`, and publish the main site.

The job starts saving by itself once AFL Fantasy's next season opens.
Check it on Netlify under Logs, then Functions, then `save`.

## Each season

Run `python dev/ownership_badges.py` once the player list is out, for the jumper badges.

## Working on it

`npm test` runs the tests, which need nothing installed.
