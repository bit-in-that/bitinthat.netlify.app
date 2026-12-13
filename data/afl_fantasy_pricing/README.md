# AFL Fantasy Pricing Explained: the article's figures and tables

The data behind the figures and tables in `ownership/afl_fantasy_pricing.qmd`, as published on 17/02/2026 in `afl fantasy pricing_FINAL.docx`.
They are snapshots: the article is finished, so its figures and tables are not refreshed.
The one generated part is the `badge` column of `players.csv`, which `dev/prepare_data.py` fills in.

## Figures

The three charts' values come from the Excel charts they were drawn from, in `priced_at_over_time.xlsx` (sheets `Magic Numbers`, `prices_over_time` and `tog`).

- `figure_1_magic_numbers.csv`: each season's magic number by round, scaled to start at 10,490, and the averages of the last 3 seasons, the last 5 and all of them.
  Rounds 0 to 23, as published; the workbook has since gained 2026's rounds and a Round 24, which the article did not show.
- `figure_2_tog_by_rank.csv`: the average time on ground of each team's players in 2025, ranked 1 to 23 within the team.
  The article's dashed line is 18 on-field players' TOG shared across 23, 78.3%, which the page draws from that rule.
- `figure_4_top_10_prices.csv`: the average price of each season's 10 most expensive starting players by round, in 2026 dollars, the same three averages, and 2026's starting point.

## Tables

The tables' values are as printed in the article's final PDF.
The Bailey Smith projections (Table 3 and Appendices A.1 and A.2) are kept exactly as published, including where a row's figures do not add up.
