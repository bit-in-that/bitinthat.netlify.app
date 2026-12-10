# The ownership charts' data: every hourly snapshot of a season, one small file a player.
#
#   ownership/json_data/<game>/history.json   the snapshots' times, how complete teams were at
#                                             each, and every player's name, position and price
#   ownership/json_data/<game>/<id>.json      one player's official ownership at each time
#
# assets/bf-ticker.js reads them. ownership-api serves the same two shapes live.

library(arrow)
library(dplyr)
library(jsonlite)

# game:       "af" or "sc", the folder the files go in
# selections: a row a player a snapshot: id, ownership, snapshot_time
# players:    a row a player: id, feed_id (Champion Data's id), name, position, price
write_ownership_history <- function(game, season, selections, players) {
  times <- sort(unique(selections$snapshot_time))
  ids <- sort(unique(selections$id))
  ownership <- matrix(NA_real_, length(times), length(ids), dimnames = list(NULL, ids))
  ownership[cbind(match(selections$snapshot_time, times), match(selections$id, ids))] <- selections$ownership

  # The snapshots can start before a game's numbers first move and run on after they last do; the
  # chart keeps to the time between. (AFL Fantasy's stood still for 2026's first five days, when
  # teams were 39% complete.)
  moved <- which(vapply(seq_along(times)[-1], \(i) !identical(ownership[i, ], ownership[i - 1, ]), logical(1))) + 1
  kept <- seq(min(moved), max(moved))
  times <- times[kept]
  ownership <- ownership[kept, , drop = FALSE]

  badges <- unlist(fromJSON("ownership-api/badges.json"))
  players <- players |>
    filter(id %in% ids) |>
    transmute(id, name, position, price, badge = unname(badges[as.character(feed_id)]),
              own = ownership[length(times), as.character(id)])

  folder <- file.path("ownership/json_data", game)
  unlink(folder, recursive = TRUE)
  dir.create(folder, recursive = TRUE)
  write_file <- \(x, name) writeLines(toJSON(x, auto_unbox = TRUE, digits = 3, na = "null"), file.path(folder, name), sep = "")
  write_file(list(
    season = season,
    t = as.integer(times),
    # A team holds 30 players, so the percentages of a game whose every team is full add to 3000.
    complete = rowSums(ownership, na.rm = TRUE) / 30,
    players = setNames(lapply(seq_len(nrow(players)), \(i) as.list(players[i, -1])), players$id)
  ), "history.json")
  for (id in colnames(ownership)) write_file(ownership[, id], paste0(id, ".json"))
  message(game, ": ", length(times), " snapshots of ", length(ids), " players")
}
