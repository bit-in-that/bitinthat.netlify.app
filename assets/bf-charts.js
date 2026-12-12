// BIT Fantasy's Plotly charts, in whichever of the site's two themes is showing.
//
// Plotly draws in fixed colours, so a chart names its colours by the theme's CSS variables
// instead (assets/light.scss and assets/dark.scss), and bfChart paints them from the theme
// on show, and again whenever the reader switches theme. A trace names its colour in `meta`:
//
//   meta: {colour: "--bf-chart-red"}                            its line and markers
//   meta: {colour: "--bf-chart-recent", fill: "--bf-chart-band"} and the area it fills
//   meta: {colour: "--bf-chart-recent", marker: "--bf-fg"}      its markers in another colour
//   meta: {ramp: ["--bf-chart-old", "--bf-chart-recent", 0.25]}  a step along a ramp
//
// The chart's text, axis lines, grid, hover labels and toolbar take the theme's own inks.
//
// A page that draws its chart again itself (Plotly.react) starts from el.layout, which holds
// these colours and the fit.
(function () {
  var probe = null;
  var charts = [];
  var fontsIn = false;

  // A theme colour, written as Plotly reads colours: rgb() or rgba() with commas.
  function colour(name) {
    if (!probe) {
      probe = document.createElement("span");
      probe.style.display = "none";
      document.body.appendChild(probe);
    }
    probe.style.color = "";
    probe.style.color = "var(" + name + ")";
    return getComputedStyle(probe).color;
  }

  function mix(from, to, t) {
    var a = from.match(/[\d.]+/g).map(Number), b = to.match(/[\d.]+/g).map(Number);
    return "rgb(" + [0, 1, 2].map(function (i) { return Math.round(a[i] + (b[i] - a[i]) * t); }).join(",") + ")";
  }

  // Plotly keeps each label's measured width, keyed by its text and style, so labels drawn
  // before Inter loads keep the fallback font's narrower widths, and a legend clips its
  // longest names. The font is named one way until Inter is in and another way after, so
  // every label is measured afresh once it is.
  function family() {
    return fontsIn ? "Inter, sans-serif" : "Inter, system-ui, sans-serif";
  }

  function paint(el) {
    var indices = [], lines = [], markers = [], fills = [];
    el.data.forEach(function (trace, i) {
      var meta = trace.meta;
      if (!meta || typeof meta !== "object" || (!meta.colour && !meta.ramp)) return;
      indices.push(i);
      var line = meta.ramp ? mix(colour(meta.ramp[0]), colour(meta.ramp[1]), meta.ramp[2]) : colour(meta.colour);
      lines.push(line);
      markers.push(meta.marker ? colour(meta.marker) : line);
      fills.push(meta.fill ? colour(meta.fill) : "rgba(0,0,0,0)");
    });
    // R's plotly gives each marker an outline in its own default colours, so that takes the
    // marker's colour too.
    if (indices.length) {
      Plotly.restyle(el, { "line.color": lines, "marker.color": markers, "marker.line.color": markers, fillcolor: fills }, indices);
    }
    var rule = colour("--bf-hairline-strong");
    var grid = colour("--bf-hairline");
    var fg = colour("--bf-fg");
    Plotly.relayout(el, {
      "font.family": family(),
      "font.color": colour("--bf-muted-fg"),
      "title.font.color": fg,
      "xaxis.linecolor": rule, "xaxis.tickcolor": rule, "xaxis.gridcolor": grid,
      "yaxis.gridcolor": grid, "yaxis.zerolinecolor": rule,
      "hoverlabel.bgcolor": colour("--bf-pane"), "hoverlabel.bordercolor": rule,
      "hoverlabel.font.color": fg,
      "modebar.bgcolor": "rgba(0,0,0,0)", "modebar.color": colour("--bf-muted-fg"), "modebar.activecolor": fg
    });
  }

  function refresh(chart) {
    paint(chart.el);
  }

  // Plotly's double-click keeps a whole legend group showing, so a legend that toggles item
  // by item shows the one trace on its own, and a second double-click brings all back.
  function isolateOnDoubleClick(el) {
    el.on("plotly_legenddoubleclick", function (event) {
      var picked = event.curveNumber;
      if (picked === undefined) return true;
      var alone = el.data.every(function (trace, i) {
        return (trace.visible !== "legendonly") === (i === picked);
      });
      Plotly.restyle(el, { visible: el.data.map(function (trace, i) {
        return alone || i === picked ? true : "legendonly";
      }) });
      return false;
    });
  }

  // Take charge of a drawn chart: paint it now and on every theme switch, and lay it out for
  // its width with `fit(el, force)`, now and as the window resizes.
  function bfChart(el, options) {
    var chart = { el: el, options: options || {} };
    charts.push(chart);
    paint(el);
    var legend = el._fullLayout.legend;
    if (legend && legend.groupclick === "toggleitem") isolateOnDoubleClick(el);
    if (chart.options.fit) {
      chart.options.fit(el, true);
      window.addEventListener("resize", function () { chart.options.fit(el, false); });
    }
  }

  // A fit for a chart with its legend beside the plot: on a phone the legend moves under
  // the plot, the chart grows to hold it, and the x axis labels fewer ticks.
  //   left: the plot's left margin, the room its y labels and title need
  //   height, phoneHeight: the chart's height with the legend beside, and under
  //   dtick, phoneDtick: the x axis's tick step with the legend beside, and under (left out, it stays)
  //   phoneLegendY: where the legend starts when under, in plot heights (left out, -0.1)
  function sideLegend(o) {
    var narrowWas = null;
    return function (el, force) {
      var narrow = el.clientWidth < 640;
      if (narrow === narrowWas && !force) return;
      narrowWas = narrow;
      var height = narrow ? o.phoneHeight : o.height, right = 24;
      el.style.height = height + "px";
      var layout = {
        height: height,
        "margin.l": o.left, "margin.r": right,
        "legend.orientation": narrow ? "h" : "v", "legend.title.side": "top",
        // Under the plot, the legend lines up 12px in from the card's edge, not the plot's.
        "legend.x": narrow ? -(o.left - 12) / (el.clientWidth - o.left - right) : 1.02,
        "legend.xanchor": "left",
        "legend.y": narrow ? (o.phoneLegendY || -0.1) : 1, "legend.yanchor": "top"
      };
      if (o.dtick) layout["xaxis.dtick"] = narrow ? o.phoneDtick : o.dtick;
      Plotly.relayout(el, layout);
    };
  }

  document.addEventListener("DOMContentLoaded", function () {
    new MutationObserver(function () { charts.forEach(refresh); })
      .observe(document.body, { attributes: true, attributeFilter: ["class"] });
    // Quarto marks the body at once but may still be loading the theme's stylesheet (it waits
    // on the web font), so paint again when that is in. A font that fails counts as an error.
    document.querySelectorAll("link.quarto-color-scheme").forEach(function (link) {
      ["load", "error"].forEach(function (event) {
        link.addEventListener(event, function () { charts.forEach(refresh); });
      });
    });
  });
  if (document.fonts) {
    document.fonts.load("12px Inter").then(function () {
      fontsIn = true;
      charts.forEach(refresh);
    });
  }

  bfChart.sideLegend = sideLegend;
  window.bfChart = bfChart;
})();
