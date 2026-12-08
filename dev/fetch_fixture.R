# Fetch a season's AFL fixture (home-and-away rounds only) into data/fixture_<season>.csv.
#
# It needs fitzRoy and the internet, which the site's renv library does not have,
# so run it with the newer R and without the project's .Rprofile:
#
#   "C:/Program Files/R/R-4.5.2/bin/Rscript.exe" --vanilla dev/fetch_fixture.R 2027
#
# Finals rows ("Winner of QF1" and so on) are dropped: the price projector only
# needs who each club plays in the home-and-away rounds.

args <- commandArgs(trailingOnly = TRUE)
season <- if (length(args) >= 1) as.integer(args[[1]]) else 2027L

suppressMessages(library(fitzRoy))

fixture <- fetch_fixture_afl(season, comp = "AFLM")
# The 18 clubs' Champion Data ids; finals placeholders carry ids from CD_T3000 up.
clubs <- c("CD_T10", "CD_T20", "CD_T30", "CD_T40", "CD_T50", "CD_T60", "CD_T70", "CD_T80",
           "CD_T90", "CD_T100", "CD_T110", "CD_T120", "CD_T130", "CD_T140", "CD_T150",
           "CD_T160", "CD_T1000", "CD_T1010")
fixture <- fixture[fixture$home.team.providerId %in% clubs & fixture$away.team.providerId %in% clubs, ]

out <- data.frame(
  season = fixture$compSeason.year,
  round = fixture$round.roundNumber,
  utc_start = fixture$utcStartTime,
  home_team_id = fixture$home.team.providerId,
  home_team = fixture$home.team.name,
  away_team_id = fixture$away.team.providerId,
  away_team = fixture$away.team.name,
  venue = fixture$venue.name
)
out <- out[order(out$round, out$utc_start), ]

path <- sprintf("data/fixture_%d.csv", season)
dir.create("data", showWarnings = FALSE)
write.csv(out, path, row.names = FALSE)
cat(sprintf("wrote %s: %d games, rounds %d to %d\n", path, nrow(out), min(out$round), max(out$round)))
