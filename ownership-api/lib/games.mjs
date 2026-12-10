// Where each game's ownership comes from.

import badges from "../badges.json" with { type: "json" }

const AFL = "https://fantasy.afl.com.au/json/fantasy"

async function getJson(url) {
  const response = await fetch(url, { signal: AbortSignal.timeout(15_000) })
  if (!response.ok) throw new Error(`${url} answered ${response.status}`)
  return response.json()
}

// The season under way and the round its teams are being picked for, or null when every round is
// done. AFL Fantasy's list is the calendar for both games.
export function seasonOf(rounds) {
  const round = rounds.find((r) => r.status !== "completed" && !r.isExcluded)
  return round ? { year: Number(rounds[0].startDate.slice(0, 4)), id: round.id, number: round.roundNumber } : null
}

// AFL Fantasy keeps each player's ownership by round, and a round that has not opened has none,
// so this reads the latest there is.
export function aflPlayers(list, season) {
  const opened = list.flatMap((p) => Object.keys(p.ownership ?? {}).map(Number)).filter((id) => id <= season.id)
  const round = Math.max(...new Set(opened))
  return Object.fromEntries(list.map((p) => [p.id, {
    name: `${p.firstName} ${p.lastName}`,
    position: p.position.join("/"),
    price: p.price,
    badge: badges[p.id] ?? `CD_T${p.squadId}_blank`,
    own: p.ownership?.[round] ?? null,
  }]))
}

export function superCoachPlayers(list) {
  return Object.fromEntries(list.map((p) => [p.id, {
    name: `${p.first_name} ${p.last_name}`,
    position: p.positions.map((held) => held.position).join("/"),
    price: p.player_stats[0]?.price ?? null,
    badge: badges[p.feed_id] ?? null,
    own: p.player_stats[0]?.owned ?? null,
  }]))
}

export async function currentSeason() {
  return seasonOf(await getJson(`${AFL}/rounds.json`))
}

// Each game's players now, by id: { name, position, price, badge, own }, own being the official
// ownership, or null for a player who has none.
export const GAMES = {
  af: async (season) => aflPlayers(await getJson(`${AFL}/players.json`), season),
  sc: async (season) => superCoachPlayers(await getJson(
    `https://www.supercoach.com.au/${season.year}/api/afl/classic/v1/players-cf` +
    `?year=${season.year}&round=${season.number}&embed=player_stats,positions`)),
}
