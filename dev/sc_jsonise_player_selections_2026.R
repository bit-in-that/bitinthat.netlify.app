# SuperCoach's ownership charts' data, from data-automation's hourly snapshots.
source("modules/data_automation.R")
source("dev/ownership_history.R")

write_ownership_history(
  "sc", 2026,
  selections = read_parquet(data_automation("2026/output/sc_player_selections.parquet")) |> rename(ownership = owned),
  players = read_parquet(data_automation("2026/output/sc_player_data.parquet")) |>
    mutate(name = paste(first_name, last_name))
)
