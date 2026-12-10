// A season's hourly snapshots, in Netlify's blob store:
//
//   <game>/<year>/hours     { t: [when each was taken], complete: [how full teams were, in %] }
//   <game>/<year>/own-<n>   { <player id>: [his official ownership at each] }, CHUNK hours a blob
//
// The hours are written last, so a save that stops half way is simply taken again.

export const CHUNK = 500

const hoursKey = (game, year) => `${game}/${year}/hours`
const chunkKey = (game, year, n) => `${game}/${year}/own-${n}`

export async function readHours(store, game, year) {
  return (await store.get(hoursKey(game, year), { type: "json" })) ?? { t: [], complete: [] }
}

// Save the players' ownership at time t (in seconds). False if that hour already has a snapshot.
export async function saveHour(store, game, year, t, players) {
  const owned = Object.entries(players).filter(([, player]) => player.own !== null)
  // A team holds 30 players, so the percentages of a game whose every team is full add to 3000.
  const complete = owned.reduce((sum, [, player]) => sum + player.own, 0) / 30
  if (complete === 0) throw new Error(`${game}: no player is owned by anyone`)

  const hours = await readHours(store, game, year)
  const hour = (time) => Math.floor(time / 3600)
  if (hours.t.length && hour(hours.t.at(-1)) === hour(t)) return false

  const n = hours.t.length
  const key = chunkKey(game, year, Math.floor(n / CHUNK))
  const chunk = (await store.get(key, { type: "json" })) ?? {}
  for (const [id, player] of owned) (chunk[id] ??= [])[n % CHUNK] = player.own
  await store.setJSON(key, chunk)

  hours.t.push(t)
  hours.complete.push(Number(complete.toFixed(3)))
  await store.setJSON(hoursKey(game, year), hours)
  return true
}

// One player's official ownership at every hour saved, null where he had none.
export async function readPlayer(store, game, year, id) {
  const { t } = await readHours(store, game, year)
  const chunks = await Promise.all(
    Array.from({ length: Math.ceil(t.length / CHUNK) }, (_, n) => store.get(chunkKey(game, year, n), { type: "json" })),
  )
  return t.map((_, i) => chunks[Math.floor(i / CHUNK)]?.[id]?.[i % CHUNK] ?? null)
}
