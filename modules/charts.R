# The ownership pages' ggplotly() charts, handed to assets/bf-charts.js, which paints them in the
# site's colours in whichever theme is showing. A page using this must load that script.

# chart: the ggplotly() chart
# id:    the element id the page's own script finds it by
# fit:   JavaScript for how the chart fits its width, a bfChart.sideLegend(...)
themed_ggplotly <- function(chart, id, fit) {
  layout <- chart$x$layout

  # ggplot fixes a light theme's colours; without them the chart takes the page's.
  clear <- "rgba(0,0,0,0)"
  layout$paper_bgcolor <- clear
  layout$plot_bgcolor <- clear
  layout$title$font$color <- NULL
  for (axis in c("xaxis", "yaxis")) {
    layout[[axis]]$tickfont$color <- NULL
    layout[[axis]]$title$font$color <- NULL
  }
  layout$legend$bgcolor <- clear
  layout$legend$bordercolor <- clear
  layout$legend$font$color <- NULL
  layout$legend$title$font$color <- NULL
  for (i in seq_along(layout$annotations)) layout$annotations[[i]]$font$color <- NULL

  # Room under the x axis title, which otherwise sits on the card's edge, and for two lines of title.
  layout$margin$b <- 64
  layout$margin$t <- 64

  # The title starts at the card's edge rather than the plot's, so a long one fits a phone.
  layout$title <- modifyList(layout$title, list(
    xref = "container", x = 0, pad = list(l = 16), font = list(size = 16)
  ))

  chart$x$layout <- layout
  chart$elementId <- id
  chart <- htmlwidgets::onRender(chart, sprintf("function(el) { bfChart(el, { fit: %s }); }", fit))
  htmltools::div(class = "bf-chart-themed", chart)
}
