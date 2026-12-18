# The ownership pages' data: one pre-season of AFL Fantasy ("af") and SuperCoach ("sc").
#
#   data/ownership/<season>/<game>_snapshots.parquet   a row a player a snapshot:
#                                                      id, snapshot_time (UTC), ownership (%)
#   data/ownership/<season>/<game>_players.parquet     a row a player:
#                                                      id, feed_id (Champion Data's id), first_name,
#                                                      last_name, position, price, badge
#
# Everything the pages show comes from these files. Each game shows the newest season that has
# its files, so a game that hasn't opened for a new season yet goes on showing its last one. A
# season still being collected is built from the ownership-data branch by
# `uv run collect/ownership.py pull`; README.md has the rest.

library(dplyr)

# The player each game's chart opens on: Bailey Smith, Marcus Bontempelli. A chart opens on the
# game's most owned player when its list doesn't have him.
OWNERSHIP_DEFAULT_PLAYER <- c(af = "1006130", sc = "693")

GAME_NAMES <- c(af = "AFL Fantasy", sc = "SuperCoach")

# A team holds 30 players, so the percentages of a game whose every team is full add to 3000.
TEAM_SIZE <- 30

# The site's root: a page runs in its own folder, a script in the root.
site_root <- function() if (file.exists("_quarto.yml")) "." else ".."

# The seasons that have a game's files, oldest first. game: "af", "sc", or both.
ownership_seasons <- function(game = names(GAME_NAMES)) {
  folders <- list.dirs(file.path(site_root(), "data/ownership"), full.names = TRUE, recursive = FALSE)
  has_game <- \(folder, g) all(file.exists(file.path(folder, paste0(g, "_", c("snapshots", "players"), ".parquet"))))
  has_any <- \(folder) any(vapply(game, \(g) has_game(folder, g), logical(1)))
  sort(as.integer(basename(Filter(has_any, folders[grepl("^[0-9]{4}$", basename(folders))]))))
}

# The season a game's pages show: its newest.
ownership_season <- function(game) {
  seasons <- ownership_seasons(game)
  if (length(seasons) == 0) stop("data/ownership has no season with ", game, "'s files")
  max(seasons)
}

# what: "snapshots" or "players"
ownership_file <- function(game, what) {
  file.path(site_root(), "data/ownership", ownership_season(game), paste0(game, "_", what, ".parquet"))
}
ownership_data <- function(game, what) arrow::read_parquet(ownership_file(game, what))

ownership_players <- function(game) {
  ownership_data(game, "players") |> mutate(full_name = paste(first_name, last_name))
}

# A row a player a day, from each day's last snapshot, ordered by player then day:
#   snapshot_date             the day before the snapshot was taken, in Sydney: the day the pages
#                             have always given its numbers
#   completion_percentage     how full teams were: every player's ownership added up, as a share
#                             of a full game's
#   ownership_adjusted        his ownership among full teams
#   ownership_adjusted_diff   its change on the day before (NA on a player's first day)
ownership_daily <- function(game) {
  ownership_data(game, "snapshots") |>
    mutate(day = as.Date(snapshot_time, tz = "Australia/Sydney")) |>
    filter(snapshot_time == max(snapshot_time), .by = day) |>
    mutate(completion_percentage = sum(ownership, na.rm = TRUE) / (100 * TEAM_SIZE), .by = day) |>
    mutate(snapshot_date = day - 1, ownership_adjusted = round(ownership / completion_percentage, 2)) |>
    arrange(id, day) |>
    mutate(ownership_adjusted_diff = c(NA, diff(ownership_adjusted)), .by = id)
}

# A line for the top of a game's page when it shows an older season than the other game does,
# because it hasn't opened for the new one yet. NULL when it shows the newest.
ownership_season_note <- function(game) {
  season <- ownership_season(game)
  newest <- max(ownership_seasons())
  if (season == newest) return(invisible(NULL))
  htmltools::p(class = "bf-season-note", sprintf(
    "%s hasn't opened for %d yet, so these are its %d pre-season numbers. Its %d numbers start here once it does.",
    GAME_NAMES[[game]], newest, season, newest
  ))
}

# A row a player: where his ownership stands and how it has moved. daily: ownership_daily()'s rows.
ownership_summary <- function(daily) {
  daily |>
    summarise(
      ownership = last(ownership),
      ownership_adjusted_now = last(ownership_adjusted),
      change_yesterday = last(ownership_adjusted_diff),
      change_week = if (all(is.na(tail(ownership_adjusted_diff, 7)))) NA_real_ else sum(tail(ownership_adjusted_diff, 7), na.rm = TRUE),
      percent_change_yesterday = last(ownership_adjusted) / nth(ownership_adjusted, -2) - 1,
      percent_change_week = last(ownership_adjusted) / nth(ownership_adjusted, -7) - 1,
      .by = id
    )
}

# The charts' data (assets/bf-ticker.js reads it), one small file a player:
#
#   ownership/json_data/<game>/history.json   the snapshots' times, how complete teams were at
#                                             each, and every player's name, position and price
#   ownership/json_data/<game>/<id>.json      one player's official ownership at each time
#
# Git ignores the folder; modules/build_chart_files.R writes it before every render. A folder
# already built from the same data and the same code is left alone, so a preview that renders a
# page on every save doesn't wait for it.
write_chart_files <- function(game) {
  folder <- file.path(site_root(), "ownership/json_data", game)
  built_from <- file.path(folder, "built-from.txt")
  sources <- unname(tools::md5sum(c(ownership_file(game, "snapshots"), ownership_file(game, "players"),
                                    file.path(site_root(), "modules/ownership.R"))))
  if (file.exists(built_from) && identical(readLines(built_from), sources)) return(invisible())

  snapshots <- ownership_data(game, "snapshots")
  times <- sort(unique(snapshots$snapshot_time))
  ids <- sort(unique(snapshots$id))
  ownership <- matrix(NA_real_, length(times), length(ids), dimnames = list(NULL, ids))
  ownership[cbind(match(snapshots$snapshot_time, times), match(snapshots$id, ids))] <- snapshots$ownership

  # The snapshots can start before a game's numbers first move and run on after they last do; the
  # chart keeps to the time between. (AFL Fantasy's stood still for 2026's first five days, when
  # teams were 39% complete.)
  moved <- which(vapply(seq_along(times)[-1], \(i) !identical(ownership[i, ], ownership[i - 1, ]), logical(1))) + 1
  kept <- if (length(moved) < 2) seq_along(times) else seq(min(moved), max(moved))
  times <- times[kept]
  ownership <- ownership[kept, , drop = FALSE]

  players <- ownership_players(game) |>
    filter(id %in% ids) |>
    transmute(id, name = full_name, position, price, badge, own = ownership[length(times), as.character(id)])

  unlink(folder, recursive = TRUE)
  dir.create(folder, recursive = TRUE)
  write_file <- \(x, name) writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, digits = 3, na = "null"), file.path(folder, name), sep = "")
  write_file(list(
    season = ownership_season(game),
    t = I(as.integer(times)),
    complete = I(rowSums(ownership, na.rm = TRUE) / TEAM_SIZE),
    players = setNames(lapply(seq_len(nrow(players)), \(i) as.list(players[i, -1])), players$id)
  ), "history.json")
  for (id in colnames(ownership)) write_file(I(ownership[, id]), paste0(id, ".json"))
  writeLines(sources, built_from)
  message(game, ": ", length(times), " snapshots of ", length(ids), " players")
}
