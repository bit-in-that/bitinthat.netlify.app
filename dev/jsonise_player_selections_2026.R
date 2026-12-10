# AFL Fantasy's ownership charts' data, from data-automation's hourly snapshots.
source("modules/data_automation.R")
source("dev/ownership_history.R")

write_ownership_history(
  "af", 2026,
  selections = read_parquet(data_automation("2026/output/player_selections.parquet")),
  players = read_parquet(data_automation("2026/output/player_data.parquet")) |>
    mutate(feed_id = id, name = paste(first_name, last_name))
)
