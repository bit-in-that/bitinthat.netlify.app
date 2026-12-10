import assert from "node:assert/strict"
import test from "node:test"

import { aflPlayers, seasonOf, superCoachPlayers } from "../lib/games.mjs"

const rounds = (...statuses) => statuses.map((status, i) => ({
  id: i + 1, roundNumber: i, status, isExcluded: i === 0, startDate: `2027-03-0${i + 1}T19:30:00+11:00`,
}))
const player = (id, ownership) => ({ id, squadId: 70, firstName: "Bailey", lastName: "Smith", position: ["MID", "FWD"], price: 1171000, ownership })

test("before the season, teams are picked for Round 1, not the Opening Round", () => {
  assert.deepEqual(seasonOf(rounds("scheduled", "scheduled", "scheduled")), { year: 2027, id: 2, number: 1 })
})

test("during it, for the round being played or the next", () => {
  assert.equal(seasonOf(rounds("completed", "active", "scheduled")).id, 2)
  assert.equal(seasonOf(rounds("completed", "completed", "scheduled")).id, 3)
})

test("once every round is done there is no season", () => {
  assert.equal(seasonOf(rounds("completed", "completed", "completed")), null)
})

test("AFL Fantasy's ownership is the round's, or the latest round's that has any", () => {
  const list = [player(1, { 2: 7.4, 3: 9.1 }), player(2, { 2: 50 }), player(3, undefined)]
  assert.equal(aflPlayers(list, { id: 2 })[1].own, 7.4)
  assert.equal(aflPlayers(list, { id: 3 })[1].own, 9.1)
  assert.equal(aflPlayers(list, { id: 4 })[1].own, 9.1)
  assert.equal(aflPlayers(list, { id: 3 })[2].own, null)
  assert.equal(aflPlayers(list, { id: 3 })[3].own, null)
})

test("a player without a number at his club wears its blank jumper", () => {
  assert.deepEqual(aflPlayers([player(1, { 2: 7.4 })], { id: 2 })[1],
    { name: "Bailey Smith", position: "MID/FWD", price: 1171000, badge: "CD_T70_blank", own: 7.4 })
})

test("SuperCoach's players", () => {
  const list = [
    { id: 693, feed_id: 0, first_name: "Marcus", last_name: "Bontempelli", positions: [{ position: "MID" }], player_stats: [{ price: 706800, owned: 24.1 }] },
    { id: 694, feed_id: 0, first_name: "New", last_name: "Player", positions: [{ position: "DEF" }], player_stats: [] },
  ]
  assert.deepEqual(superCoachPlayers(list)[693], { name: "Marcus Bontempelli", position: "MID", price: 706800, badge: null, own: 24.1 })
  assert.equal(superCoachPlayers(list)[694].own, null)
})
