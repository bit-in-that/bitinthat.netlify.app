# The ownership charts (assets/bf-ticker.js). A page that shows one must load that script in its
# header, and have modules/badges.R and modules/ownership.R sourced.

# Where ownership-api answers, once it is up: "/api/ownership". Until then the charts draw the
# snapshots saved in ownership/json_data. See ownership-api/README.md.
OWNERSHIP_API <- NULL

# game: "af" or "sc"
# call: JavaScript that draws the chart, given the element `el` and its options `o`
ownership_ticker <- function(game, call) {
  options <- list(
    data = paste0("json_data/", game),
    live = if (!is.null(OWNERSHIP_API)) paste0(OWNERSHIP_API, "/", game)
  )
  badges <- list(
    colours = as.list(BADGE_COLOURS),
    digits = lapply(BADGE_DIGITS, \(digit) digit[c("min_x", "max_x", "min_y", "max_y", "adv")])
  )
  json <- \(x) jsonlite::toJSON(x, auto_unbox = TRUE, null = "null")
  htmltools::tagList(
    badge_defs(),
    htmltools::div(id = "plot"),
    htmltools::tags$script(htmltools::HTML(sprintf(
      "window.BF_BADGES = %s;\n(function (el, o) { %s })(document.getElementById(\"plot\"), %s);",
      json(badges), call, json(options)
    )))
  )
}

# One player's ownership, with a search for any other.
player_ticker <- function(game) {
  ownership_ticker(game, sprintf("o.player = \"%s\"; bfTicker.player(el, o);", OWNERSHIP_DEFAULT_PLAYER[[game]]))
}

# Several players', drawn by the page: ownershipChart.show(ids, title, note).
comparison_ticker <- function(game) {
  ownership_ticker(game, "window.ownershipChart = bfTicker.compare(el, o);")
}
