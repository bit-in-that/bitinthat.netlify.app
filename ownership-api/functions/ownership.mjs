// The ownership charts' data, in the shapes dev/ownership_history.R writes:
//
//   /api/ownership/<game>/history.json   every hour saved, and every player with his ownership now
//   /api/ownership/<game>/<id>.json      one player's ownership at every hour saved
//
// Both are 404 between seasons, when the charts show the last season's saved files instead.

import { getStore } from "@netlify/blobs"

import { currentSeason, GAMES } from "../lib/games.mjs"
import { readHours, readPlayer } from "../lib/history.mjs"

// Netlify's network holds an answer for some seconds, so the games' sites hear from us at most
// that often however many people are looking.
function json(body, seconds) {
  return Response.json(body, {
    headers: {
      "Cache-Control": "public, max-age=0, must-revalidate",
      "Netlify-CDN-Cache-Control": `public, durable, s-maxage=${seconds}, stale-while-revalidate=60`,
    },
  })
}

export default async (request, context) => {
  const { game, file } = context.params
  const id = file.match(/^(\d+)\.json$/)?.[1]
  if (!Object.hasOwn(GAMES, game) || !(id || file === "history.json")) return new Response("Not found", { status: 404 })

  const season = await currentSeason()
  if (!season) return new Response("Between seasons", { status: 404 })

  const store = getStore({ name: "ownership", consistency: "strong" })
  if (id) return json(await readPlayer(store, game, season.year, id), 300)
  const [hours, players] = await Promise.all([readHours(store, game, season.year), GAMES[game](season)])
  return json({ season: season.year, ...hours, now: Math.floor(Date.now() / 1000), players }, 60)
}

export const config = { path: "/api/ownership/:game/:file" }
