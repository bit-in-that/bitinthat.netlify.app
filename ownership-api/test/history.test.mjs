import assert from "node:assert/strict"
import test from "node:test"

import { CHUNK, readHours, readPlayer, saveHour } from "../lib/history.mjs"

// Netlify's blob store, as far as the history uses it.
function memory() {
  const blobs = new Map()
  return {
    get: async (key) => (blobs.has(key) ? JSON.parse(blobs.get(key)) : null),
    setJSON: async (key, value) => void blobs.set(key, JSON.stringify(value)),
  }
}
const START = 1_800_000_000
const at = (hour) => START + hour * 3600
const owned = (shares) => Object.fromEntries(Object.entries(shares).map(([id, own]) => [id, { own }]))

test("a season with nothing saved is empty", async () => {
  assert.deepEqual(await readHours(memory(), "af", 2027), { t: [], complete: [] })
  assert.deepEqual(await readPlayer(memory(), "af", 2027, "1"), [])
})

test("each hour is added to the last, with how full teams were", async () => {
  const store = memory()
  await saveHour(store, "af", 2027, at(0), owned({ 1: 20, 2: 10 }))
  await saveHour(store, "af", 2027, at(1), owned({ 1: 25, 2: 20 }))
  assert.deepEqual(await readHours(store, "af", 2027), { t: [at(0), at(1)], complete: [1, 1.5] })
  assert.deepEqual(await readPlayer(store, "af", 2027, "1"), [20, 25])
})

test("a second run in the same hour saves nothing", async () => {
  const store = memory()
  assert.equal(await saveHour(store, "af", 2027, at(0), owned({ 1: 20 })), true)
  assert.equal(await saveHour(store, "af", 2027, at(0) + 60, owned({ 1: 90 })), false)
  assert.deepEqual(await readPlayer(store, "af", 2027, "1"), [20])
})

test("a player listed late, or taken off, has null for the hours he missed", async () => {
  const store = memory()
  await saveHour(store, "af", 2027, at(0), owned({ 1: 20 }))
  await saveHour(store, "af", 2027, at(1), owned({ 1: 20, 2: 5 }))
  await saveHour(store, "af", 2027, at(2), owned({ 1: null, 2: 6 }))
  assert.deepEqual(await readPlayer(store, "af", 2027, "1"), [20, 20, null])
  assert.deepEqual(await readPlayer(store, "af", 2027, "2"), [null, 5, 6])
  assert.deepEqual(await readPlayer(store, "af", 2027, "3"), [null, null, null])
})

test("a history runs on from one blob to the next", async () => {
  const store = memory()
  for (let hour = 0; hour < CHUNK + 2; hour++) await saveHour(store, "af", 2027, at(hour), owned({ 1: hour + 1 }))
  const history = await readPlayer(store, "af", 2027, "1")
  assert.equal(history.length, CHUNK + 2)
  assert.deepEqual(history.slice(-3), [CHUNK, CHUNK + 1, CHUNK + 2])
})

test("a save that stops before its hour is noted is taken again", async () => {
  const store = memory()
  await saveHour(store, "af", 2027, at(0), owned({ 1: 20 }))
  const stops = { ...store, setJSON: async (key, value) => {
    if (key.endsWith("hours")) throw new Error("stopped")
    return store.setJSON(key, value)
  } }
  await assert.rejects(saveHour(stops, "af", 2027, at(1), owned({ 1: 99 })))
  await saveHour(store, "af", 2027, at(1), owned({ 1: 30 }))
  assert.deepEqual(await readPlayer(store, "af", 2027, "1"), [20, 30])
})

test("games and seasons are kept apart, and an empty list is refused", async () => {
  const store = memory()
  await saveHour(store, "af", 2027, at(0), owned({ 1: 20 }))
  assert.deepEqual(await readPlayer(store, "sc", 2027, "1"), [])
  assert.deepEqual(await readPlayer(store, "af", 2028, "1"), [])
  await assert.rejects(saveHour(store, "sc", 2027, at(0), {}), /no player is owned/)
})
