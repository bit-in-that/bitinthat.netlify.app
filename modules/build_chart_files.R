# Quarto runs this before every render (pre-render in _quarto.yml): the ownership charts' data,
# built from the season's parquet files.
source("modules/ownership.R")
for (game in c("af", "sc")) write_chart_files(game)
