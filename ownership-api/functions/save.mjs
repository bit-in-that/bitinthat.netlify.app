// On the hour, every hour: save each game's ownership.

import { getStore } from "@netlify/blobs"

import { currentSeason, GAMES } from "../lib/games.mjs"
import { saveHour } from "../lib/history.mjs"

export default async () => {
  const season = await currentSeason()
  if (!season) return

  const store = getStore({ name: "ownership", consistency: "strong" })
  const t = Math.floor(Date.now() / 1000)
  // One game's site being down doesn't cost the other its hour.
  const saves = await Promise.allSettled(Object.entries(GAMES).map(async ([game, players]) =>
    saveHour(store, game, season.year, t, await players(season))))
  const failures = saves.filter((save) => save.status === "rejected").map((save) => save.reason)
  if (failures.length) throw new AggregateError(failures, failures.map((failure) => failure.message).join("; "))
}

export const config = { schedule: "@hourly" }
