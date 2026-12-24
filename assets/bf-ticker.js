// The ownership charts, drawn like a share price: the number now, how far it has moved over the
// range picked, its line, and the change in each stretch of time underneath.
//
//   bfTicker.player(el, { data, player })    one player, with a search for the others
//   bfTicker.compare(el, { data })           several; its show(ids, title, note, headline) draws
//                                            them, and listen(fn) tells fn the figures each time
//                                            it draws
//   bfTicker.badge(key)                      a player's jumper badge as HTML, for the tables
//                                            beside a chart
//
//   data: the folder of snapshots (modules/ownership.R writes it)
//   game: the game's name, for the picture its Share button makes (assets/bf-share.js, which uses
//         the rest of what bfTicker holds)
//
// Every colour is the stylesheet's (assets/bit-fantasy.scss), so a change of theme needs nothing
// here, but for the clubs' colours (window.BF_BADGES.lines), which the stylesheet places.
(function () {
  "use strict";

  var HOUR = 3600, DAY = 24 * HOUR;
  // span: how far back a range goes. bar: how long each bar under the line covers.
  var RANGES = [
    { key: "1D", span: DAY, words: "Past day", bar: HOUR, bars: "Change each hour" },
    { key: "1W", span: 7 * DAY, words: "Past week", bar: 3 * HOUR, bars: "Change every 3 hours" },
    { key: "2W", span: 14 * DAY, words: "Past 2 weeks", bar: 6 * HOUR, bars: "Change every 6 hours" },
    { key: "1M", span: 30 * DAY, words: "Past month", bar: DAY, bars: "Change each day" },
    { key: "Season", span: Infinity, words: "Season", bar: DAY, bars: "Change each day" }
  ];
  var count = 0;

  // ---- Words and numbers ----

  function esc(text) {
    return String(text).replace(/[&<>"']/g, function (c) { return "&#" + c.charCodeAt(0) + ";"; });
  }
  function percent(value) { return value.toFixed(2) + "%"; }
  // A change takes its sign and colour from what it shows: one that shows as 0.00 is neither up nor down.
  function change(value) {
    var shown = Number(value.toFixed(2));
    return { text: (shown > 0 ? "+" : shown < 0 ? "−" : "") + Math.abs(shown).toFixed(2),
             way: shown > 0 ? "is-up" : shown < 0 ? "is-down" : "is-flat" };
  }
  function changeHtml(value) {
    var c = change(value);
    return '<span class="bf-ticker-change ' + c.way + '" title="In percentage points">' + c.text + "</span>";
  }
  function price(dollars) {
    return dollars >= 1e6 ? "$" + (dollars / 1e6).toFixed(3) + "M" : "$" + (dollars / 1e3).toFixed(1).replace(/\.0$/, "") + "K";
  }

  // ---- Time, always Sydney's ----

  function sydney(options) {
    options.timeZone = "Australia/Sydney";
    var format = new Intl.DateTimeFormat("en-AU", options);
    return function (t) {
      var parts = {};
      format.formatToParts(new Date(t * 1000)).forEach(function (p) { parts[p.type] = p.value; });
      return parts;
    };
  }
  var clock = sydney({ hour: "numeric", hourCycle: "h23" });
  var calendar = sydney({ weekday: "short", day: "numeric", month: "short", year: "numeric", hour: "numeric",
                          minute: "2-digit", hour12: true, timeZoneName: "short" });
  function hourOf(t) { return Number(clock(t).hour); }
  function dayWords(t) { var p = calendar(t); return p.day + " " + p.month; }
  function weekdayWords(t) { var p = calendar(t); return p.weekday + " " + p.day; }
  function hourWords(t) { var p = calendar(t); return p.hour + p.dayPeriod.toLowerCase(); }
  function clockWords(t) { var p = calendar(t); return p.hour + ":" + p.minute + p.dayPeriod.toLowerCase(); }
  function momentWords(t) { return weekdayWords(t) + " " + calendar(t).month + ", " + clockWords(t); }
  function zoneWords(t) { return clockWords(t) + " " + calendar(t).timeZoneName; }

  // The midnight at or before a time, and the one after a midnight. Sydney is always a whole
  // number of hours from UTC, and a day the clocks change is an hour short or long.
  function midnight(t) {
    t -= t % HOUR;
    while (hourOf(t) !== 0) t -= HOUR;
    return t;
  }
  function nextMidnight(t) {
    t += DAY;
    var hour = hourOf(t);
    return hour === 0 ? t : hour < 12 ? t - hour * HOUR : t + (24 - hour) * HOUR;
  }
  function midnights(from, to) {
    var out = [];
    for (var t = nextMidnight(midnight(from)); t <= to; t = nextMidnight(t)) out.push(t);
    return out;
  }

  // ---- Snapshots ----

  function getJson(url) {
    return fetch(url).then(function (response) {
      if (!response.ok) throw new Error(url + " answered " + response.status);
      return response.json();
    });
  }

  // A game's snapshots.
  function loadGame(o) {
    return getJson(o.data + "/history.json").then(function (history) { return makeGame(o.data, history); });
  }

  function makeGame(base, history) {
    var times = history.t, complete = history.complete, fetched = {}, players = {};
    // Only the players somebody could own.
    Object.keys(history.players).forEach(function (id) {
      if (history.players[id].own !== null) players[id] = history.players[id];
    });
    return {
      times: times,
      complete: complete,
      players: players,
      // A player's ownership at each time: official, and adjusted for the teams not yet full. An hour
      // without his number keeps the last; null is before he was listed.
      series: function (id) {
        if (!fetched[id]) {
          fetched[id] = getJson(base + "/" + id + ".json");
          fetched[id].catch(function () { delete fetched[id]; });
        }
        return fetched[id].then(function (own) {
          var last = null;
          var official = times.map(function (t, i) {
            var value = own[i];
            if (value !== null && value !== undefined) last = value;
            return last;
          });
          return {
            id: id,
            player: players[id],
            official: official,
            values: official.map(function (value, i) { return value === null ? null : 100 * value / complete[i]; })
          };
        });
      }
    };
  }

  // The last index in a list of times at or before a time, or 0.
  function indexAt(times, t) {
    var low = 0, high = times.length - 1;
    while (low < high) {
      var middle = Math.ceil((low + high) / 2);
      if (times[middle] <= t) low = middle; else high = middle - 1;
    }
    return low;
  }
  function firstOf(values) { return values.findIndex(function (value) { return value !== null; }); }
  function known(values) { return values.filter(function (value) { return value !== null; }); }

  // What a range covers: from when to when, and the snapshots those fall on.
  function windowOf(game, lists, range) {
    var times = game.times, last = times.length - 1;
    var start = Math.min.apply(null, lists.map(firstOf));
    var from = Math.max(times[start], times[last] - range.span);
    return { times: times, range: range, from: from, to: times[last],
             first: Math.max(start, indexAt(times, from)), last: last };
  }

  // The change in each stretch of time a range covers, by Sydney's clock.
  function changes(values, v) {
    var out = [];
    function valueAt(t) {
      for (var i = indexAt(v.times, t); i >= 0; i--) if (values[i] !== null) return values[i];
      return values[firstOf(values)];
    }
    for (var day = midnight(v.from); day < v.to;) {
      var next = nextMidnight(day);
      for (var t = day; t < next; t += v.range.bar) {
        var from = Math.max(t, v.from), to = Math.min(t + v.range.bar, next, v.to);
        if (to > from) out.push({ from: from, to: to, value: valueAt(to) - valueAt(from) });
      }
      day = next;
    }
    return out;
  }

  // ---- The plot ----

  // The room for the y labels on the right, the time labels under the plot, and the bars under those.
  var LABELS = 30, STRIP = 62;
  // A narrow plot is shorter too, with smaller words (the stylesheet's @container rules match).
  function narrow(w) { return w < 560; }
  function gutter(w) { return narrow(w) ? 56 : 64; }

  function niceStep(raw) {
    var power = Math.pow(10, Math.floor(Math.log10(raw)));
    return [1, 2, 5, 10].map(function (m) { return m * power; }).find(function (step) { return step >= raw * 0.999; });
  }

  function yScale(low, high, height) {
    var span = Math.max(high - low, 0.1), middle = (low + high) / 2;
    var bottom = Math.max(0, middle - span * 0.6), top = middle + span * 0.6;
    var step = niceStep((top - bottom) / 5), ticks = [];
    // Each label goes under its line, as a share price's does, so the lowest needs the room.
    var lowest = bottom + (top - bottom) * 24 / height;
    for (var n = Math.ceil(lowest / step); n * step <= top; n++) ticks.push(n * step);
    var decimals = Math.max(0, -Math.floor(Math.log10(step) + 1e-9));
    return {
      y: function (value) { return height - (value - bottom) / (top - bottom) * height; },
      ticks: ticks,
      words: function (tick) { return tick.toFixed(decimals) + "%"; }
    };
  }

  // Where the time axis is marked: the hours of a day, else Sydney's midnights, as many as fit,
  // each with the room beside it for its words.
  function xTicks(v, width) {
    var perSecond = width / (v.to - v.from), latest = v.to - 60 / perSecond;
    function fits(steps, seconds) {
      return steps.find(function (step) { return step * seconds * perSecond >= 52; }) || steps[steps.length - 1];
    }
    if (v.to - v.from <= DAY) {
      var every = fits([1, 2, 3, 4, 6, 12], HOUR), hours = [];
      for (var t = v.from - v.from % HOUR + HOUR; t <= latest; t += HOUR) {
        var hour = hourOf(t);
        if (hour % every === 0) hours.push({ t: t, words: hour === 0 ? weekdayWords(t) : hourWords(t) });
      }
      return hours;
    }
    var step = fits([1, 2, 3, 4, 7, 14, 28], DAY), days = midnights(v.from, latest);
    if (step >= 7) {
      days = days.filter(function (t) { return calendar(t).weekday === "Mon"; });
      step /= 7;
    }
    var words = v.to - v.from <= 8 * DAY ? weekdayWords : dayWords;
    return days
      .filter(function (t, i) { return (days.length - 1 - i) % step === 0; })
      .map(function (t) { return { t: t, words: words(t) }; });
  }

  function line(x1, y1, x2, y2, name) {
    return '<line class="' + name + '" x1="' + x1 + '" y1="' + y1 + '" x2="' + x2 + '" y2="' + y2 + '"/>';
  }

  // ---- Club colours ----

  // A colour's relative luminance, as the contrast rules of WCAG reckon it.
  function luminance(hex) {
    var n = parseInt(hex.slice(1), 16);
    return [n >> 16, (n >> 8) & 255, n & 255].reduce(function (sum, c, i) {
      c /= 255;
      return sum + [0.2126, 0.7152, 0.0722][i] * (c <= 0.04045 ? c / 12.92 : Math.pow((c + 0.055) / 1.055, 2.4));
    }, 0);
  }

  // The colours of a player's club (modules/badges.R's CLUB_LINES), or null. A main colour too
  // dark to stand 3:1 off the dark theme's page is deep: the dark theme draws the other instead.
  function clubLine(key) {
    var club = key ? key.slice(0, key.lastIndexOf("_")) : "", colours = window.BF_BADGES.lines[club];
    return colours ? { club: club, main: colours[0], other: colours[1], deep: luminance(colours[0]) < 0.11, pattern: "" } : null;
  }

  // The attributes that paint something in a club's colour: name its own classes.
  function paint(club, name) {
    return ' class="' + name + " bf-ticker-club" + (club.deep ? " is-deep" : "") + club.pattern +
      '" style="--main: ' + club.main + "; --other: " + club.other + '"';
  }

  // Spread labels of a size along a line, each as near its own place as it can be without
  // overlapping another or leaving low to high. places: their wanted middles, in any order.
  function spread(places, size, low, high) {
    var order = places.map(function (place, i) { return i; }).sort(function (a, b) { return places[a] - places[b]; });
    var groups = order.map(function (i) { return { members: [i] }; }), merged = true;
    function settle(group) {
      var mean = group.members.reduce(function (sum, i) { return sum + places[i]; }, 0) / group.members.length;
      group.top = Math.max(low, Math.min(high - group.members.length * size, mean - group.members.length * size / 2));
    }
    groups.forEach(settle);
    while (merged) {
      merged = false;
      for (var g = 0; g + 1 < groups.length; g++) {
        if (groups[g].top + groups[g].members.length * size > groups[g + 1].top + 0.01) {
          groups[g].members = groups[g].members.concat(groups.splice(g + 1, 1)[0].members);
          settle(groups[g]);
          merged = true;
          break;
        }
      }
    }
    var out = [];
    groups.forEach(function (group) {
      group.members.forEach(function (i, n) { out[i] = group.top + (n + 0.5) * size; });
    });
    return out;
  }

  // Draws a view: windowOf()'s, with lines [{ values, colour, faded }] and, for one player, bars
  // and way ("is-up", "is-down" or "is-flat"). A line may instead have a club (clubLine()) and
  // its player's badge, which stands by the line where it is pointed at, else where it ends.
  // onPoint(index) hears which snapshot is pointed at, or null, and answers in words.
  function makePlot(host, onPoint) {
    var v = null, x = null, y = null, mark = null, at = null, fill = "bf-ticker-fill-" + (++count);
    // How wide the lines run, and how tall the plot and its badges are.
    var plotWidth = 0, plotHeight = 0, tagSize = 0;
    host.className = "bf-ticker-plot";
    host.tabIndex = 0;
    host.setAttribute("role", "slider");
    host.setAttribute("aria-label", "Adjusted ownership over time");

    function draw() {
      var w = host.clientWidth;
      if (!v || !w) return;
      var width = w - gutter(w), height = narrow(w) ? 220 : 300;
      var base = height + LABELS, total = base + (v.bars ? STRIP : 0);

      // The badges at the lines' ends stand in a column of their own, between the lines and the
      // percentages, each a little smaller when there are many.
      var tagged = v.lines.filter(function (l) { return l.badge; }).length;
      tagSize = tagged ? Math.max(16, Math.min(24, Math.floor(height / tagged) - 2)) : 0;
      plotWidth = width - (tagged ? Math.ceil(tagSize * 658.43 / 920.64) + 26 : 0);
      plotHeight = height;

      var shown = [];
      v.lines.forEach(function (l) { shown = shown.concat(known(l.values.slice(v.first, v.last + 1))); });
      var scale = yScale(Math.min.apply(null, shown), Math.max.apply(null, shown), height);
      y = scale.y;
      x = function (t) { return (Math.max(t, v.from) - v.from) / (v.to - v.from) * plotWidth; };

      var grid = "", words = "";
      scale.ticks.forEach(function (tick) {
        var up = Math.round(y(tick)) + 0.5;
        grid += line(0, up, w, up, "bf-ticker-rule");
        words += '<text x="' + (width + 10) + '" y="' + (up + 18) + '">' + scale.words(tick) + "</text>";
      });
      xTicks(v, plotWidth).forEach(function (tick) {
        var along = Math.round(x(tick.t)) + 0.5;
        grid += line(along, 0, along, base - 2, "bf-ticker-rule");
        words += '<text x="' + (along + 8) + '" y="' + (height + 21) + '">' + tick.words + "</text>";
      });
      grid += line(width + 0.5, 0, width + 0.5, base - 2, "bf-ticker-rule") + line(0, height + 0.5, w, height + 0.5, "bf-ticker-axis");

      // The faded lines go under the others.
      var drawn = "", ends = "";
      v.lines.map(function (l, n) { return n; })
        .sort(function (a, b) { return (v.lines[b].faded ? 1 : 0) - (v.lines[a].faded ? 1 : 0) || a - b; })
        .forEach(function (n) {
          var l = v.lines[n], points = [], faded = l.faded ? " is-faded" : "";
          var colour = l.colour ? ' style="color: var(' + l.colour + ')"' : "";
          for (var i = v.first; i <= v.last; i++) {
            if (l.values[i] !== null) points.push(x(v.times[i]).toFixed(1) + "," + y(l.values[i]).toFixed(1));
          }
          var path = "M" + points.join("L"), start = points[0].split(","), end = points[points.length - 1].split(",");
          if (v.bars) {
            drawn += '<path class="bf-ticker-area" fill="url(#' + fill + ')" d="' + path + "L" + end[0] + "," + height + "L" + start[0] + "," + height + 'Z"/>' +
              line(0, start[1], width, start[1], "bf-ticker-start");
          }
          drawn += "<path" + (l.club ? paint(l.club, "bf-ticker-line" + faded) : ' class="bf-ticker-line' + faded + '"' + colour) + ' d="' + path + '"/>';
          ends += "<g" + (l.club ? paint(l.club, "bf-ticker-end" + faded) : ' class="bf-ticker-end' + faded + '"' + colour) + ">" +
            '<circle cx="' + end[0] + '" cy="' + end[1] + '" r="' + (v.bars ? 4 : 3) + '"/></g>';
        });
      drawn += ends;

      // The badges, and the leaders that join one to its line when the others push it off level
      // (placeTags() puts them where they go).
      var labels = "";
      v.lines.forEach(function (l) {
        if (!l.badge) return;
        var faded = l.faded ? " is-faded" : "";
        drawn += "<path" + paint(l.club, "bf-ticker-leader" + faded) + "/>";
        labels += '<span class="bf-ticker-tag' + faded + '" style="height: ' + tagSize + 'px">' + badge(l.badge) + "</span>";
      });

      if (v.bars) {
        var middle = Math.round(base + 20 + (STRIP - 20) / 2) + 0.5, reach = (STRIP - 24) / 2;
        var most = Math.max.apply(null, v.bars.map(function (b) { return Math.abs(b.value); })) || 1;
        words += '<text class="bf-ticker-strip" x="0" y="' + (base + 14) + '">' + v.range.bars + "</text>";
        drawn += line(0, middle, width, middle, "bf-ticker-rule");
        v.bars.forEach(function (b) {
          var left = x(b.from), room = x(b.to) - left;
          var wide = Math.max(1, Math.min(8, room - 2)), tall = Math.abs(b.value) / most * reach;
          if (tall < 0.5) return;
          drawn += '<rect class="' + (b.value > 0 ? "is-up" : "is-down") + '" x="' + (left + (room - wide) / 2).toFixed(1) +
            '" y="' + (b.value > 0 ? middle - tall : middle).toFixed(1) + '" width="' + wide.toFixed(1) + '" height="' + tall.toFixed(1) +
            '" rx="' + Math.min(1, wide / 3).toFixed(1) + '"/>';
        });
      }

      host.innerHTML =
        '<svg class="' + (v.way || "") + '" width="' + w + '" height="' + total + '" aria-hidden="true">' +
        '<defs><linearGradient id="' + fill + '" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-opacity="0.3"/><stop offset="1" stop-opacity="0"/></linearGradient></defs>' +
        grid + words + drawn +
        '<g class="bf-ticker-mark" visibility="hidden">' + line(0, 0, 0, height, "bf-ticker-cross") +
        v.lines.map(function (l) {
          return "<circle" + (l.club ? paint(l.club, "") : l.colour ? ' style="color: var(' + l.colour + ')"' : "") + ' r="5"/>';
        }).join("") +
        "</g></svg>" + (labels ? '<div class="bf-ticker-tags" aria-hidden="true">' + labels + "</div>" : "");
      mark = host.querySelector(".bf-ticker-mark");
      host.setAttribute("aria-valuemin", v.first);
      host.setAttribute("aria-valuemax", v.last);
      point(at);
    }

    // Point at a snapshot, or (null) at none.
    function point(index) {
      at = index === null ? null : Math.min(v.last, Math.max(v.first, index));
      mark.setAttribute("visibility", at === null ? "hidden" : "visible");
      if (at !== null) {
        var along = x(v.times[at]);
        mark.querySelector("line").setAttribute("transform", "translate(" + along + ")");
        mark.querySelectorAll("circle").forEach(function (circle, i) {
          var value = v.lines[i].values[at];
          circle.setAttribute("visibility", value === null || v.lines[i].faded ? "hidden" : "inherit");
          circle.setAttribute("cx", along);
          circle.setAttribute("cy", value === null ? 0 : y(value));
        });
      }
      placeTags();
      host.setAttribute("aria-valuenow", at === null ? v.last : at);
      host.setAttribute("aria-valuetext", onPoint(at));
    }

    // Stand each badge just right of where its line is pointed at, or of where it ends, as
    // level with its line as the others let it be, with a leader to the line when it can't be.
    function placeTags() {
      var tags = host.querySelectorAll(".bf-ticker-tag"), leaders = host.querySelectorAll(".bf-ticker-leader");
      if (!tags.length) return;
      var i = at === null ? v.last : at, along = x(v.times[i]), left = along + 18, shown = [], places = [];
      v.lines.filter(function (l) { return l.badge; }).forEach(function (l, n) {
        var value = l.values[i];
        tags[n].style.visibility = value === null ? "hidden" : "";
        leaders[n].removeAttribute("d");
        if (value !== null) {
          shown.push(n);
          places.push(y(value));
        }
      });
      spread(places, tagSize + 2, 0, plotHeight).forEach(function (middle, k) {
        var n = shown[k], place = places[k];
        tags[n].style.left = left + "px";
        tags[n].style.top = (middle - tagSize / 2).toFixed(1) + "px";
        if (Math.abs(middle - place) >= 3) {
          leaders[n].setAttribute("d", "M" + (along + 5) + "," + place.toFixed(1) + "L" + (left - 3) + "," + middle.toFixed(1));
        }
      });
    }

    host.addEventListener("pointermove", function (event) {
      if (!mark) return;
      var along = (event.clientX - host.getBoundingClientRect().left) / plotWidth;
      var t = v.from + along * (v.to - v.from);
      var i = indexAt(v.times, t);
      if (i < v.last && v.times[i + 1] - t < t - v.times[i]) i++;
      if (i !== at) point(i);
    });
    ["pointerleave", "pointercancel", "blur"].forEach(function (event) {
      host.addEventListener(event, function () { if (at !== null) point(null); });
    });
    host.addEventListener("keydown", function (event) {
      if (!mark) return;
      var step = { ArrowLeft: -1, ArrowDown: -1, ArrowRight: 1, ArrowUp: 1, PageDown: -24, PageUp: 24 }[event.key];
      var to = step ? (at === null ? v.last : at) + step : { Home: 0, End: Infinity, Escape: null }[event.key];
      if (to === undefined) return;
      event.preventDefault();
      point(to);
    });
    new ResizeObserver(draw).observe(host);

    return function (view) { v = view; at = null; draw(); };
  }

  // ---- The card's parts ----

  function rangePicker(host, chosen, onPick) {
    host.className = "bf-segmented bf-ticker-ranges";
    host.setAttribute("role", "group");
    host.setAttribute("aria-label", "How far back");
    host.innerHTML = RANGES.map(function (range) {
      return '<button type="button" aria-pressed="' + (range === chosen) + '">' + range.key + "</button>";
    }).join("");
    var buttons = Array.from(host.children);
    buttons.forEach(function (button, i) {
      button.addEventListener("click", function () {
        buttons.forEach(function (other) { other.setAttribute("aria-pressed", other === button); });
        onPick(RANGES[i]);
      });
    });
  }

  // Where a jumper number's digits stand on a badge: each one's place along, and the matrix that
  // centres them all on the shield.
  function badgeDigits(number) {
    var along = 0, left = Infinity, right = -Infinity, bottom = Infinity, top = -Infinity;
    var places = String(number).split("").map(function (digit) {
      var g = window.BF_BADGES.digits[digit], x = along;
      left = Math.min(left, x + g.min_x);
      right = Math.max(right, x + g.max_x);
      bottom = Math.min(bottom, g.min_y);
      top = Math.max(top, g.max_y);
      along += g.adv;
      return { digit: digit, x: x };
    });
    return { places: places, matrix: [0.36826, 0, 0, -0.44191, Number((315.887 - 0.36826 * (left + right) / 2).toFixed(3)),
                                      Number((510.954 + 0.44191 * (bottom + top) / 2).toFixed(3))] };
  }

  // A player's jumper badge, as modules/badges.R draws it (its digits' sizes are in window.BF_BADGES).
  function badge(key) {
    if (!key) return "";
    var cut = key.lastIndexOf("_"), club = key.slice(0, cut), number = parseInt(key.slice(cut + 1), 10);
    var html = '<img src="../assets/badges/' + club + '.svg" alt="" width="20" height="28">';
    if (!isNaN(number)) {
      var digits = badgeDigits(number);
      html += '<svg class="bf-badge-num" viewBox="0 0 658.43 920.64" fill="' + window.BF_BADGES.colours[club] + '" aria-hidden="true">' +
        '<g transform="matrix(' + digits.matrix.join(" ") + ')">' + digits.places.map(function (place) {
          return '<use href="#bf-d-' + place.digit + '" x="' + place.x + '"/>';
        }).join("") + "</g></svg>";
    }
    return '<span class="bf-badge">' + html + "</span>";
  }

  // A name as it is typed: no accents, apostrophes or capitals.
  function plain(text) { return text.normalize("NFD").replace(/-/g, " ").replace(/[^A-Za-z ]/g, "").toLowerCase(); }

  // A search for a player: the most owned until something is typed.
  function playerSearch(host, players, onPick) {
    var id = "bf-ticker-list-" + (++count), marked = 0, found = [];
    var all = Object.keys(players).map(function (key) {
      return { id: key, player: players[key], plain: plain(players[key].name) };
    }).sort(function (a, b) { return b.player.own - a.player.own; });
    host.innerHTML =
      '<input type="search" role="combobox" aria-expanded="false" aria-autocomplete="list" aria-controls="' + id + '" ' +
      'aria-label="Find a player" placeholder="Find a player" autocomplete="off" spellcheck="false">' +
      '<ul role="listbox" id="' + id + '" aria-label="Players" hidden></ul>';
    var input = host.querySelector("input"), list = host.querySelector("ul");

    function open(yes) {
      list.hidden = !yes;
      input.setAttribute("aria-expanded", yes);
      if (!yes) input.removeAttribute("aria-activedescendant");
    }
    function moveTo(i) {
      marked = Math.max(0, Math.min(found.length - 1, i));
      if (!found.length) return;
      Array.from(list.children).forEach(function (item, n) { item.setAttribute("aria-selected", n === marked); });
      input.setAttribute("aria-activedescendant", list.children[marked].id);
      list.children[marked].scrollIntoView({ block: "nearest" });
    }
    function look() {
      var words = plain(input.value).split(" ");
      found = all.filter(function (p) {
        return words.every(function (word) { return p.plain.includes(word); });
      }).slice(0, 50);
      list.innerHTML = found.map(function (p, i) {
        return '<li role="option" id="' + id + "-" + i + '" data-i="' + i + '">' + badge(p.player.badge) +
          '<span class="bf-ticker-found">' + esc(p.player.name) + '</span><span class="bf-ticker-found-note">' + esc(p.player.position) + "</span></li>";
      }).join("") || '<li class="bf-ticker-none">No players by that name</li>';
      open(true);
      list.scrollTop = 0;
      moveTo(0);
    }
    function pick(i) {
      if (!found[i]) return;
      input.value = "";
      input.blur();
      onPick(found[i].id);
    }
    input.addEventListener("focus", look);
    input.addEventListener("click", function () { if (list.hidden) look(); });
    input.addEventListener("input", look);
    input.addEventListener("blur", function () { open(false); });
    input.addEventListener("keydown", function (event) {
      if (event.key === "ArrowDown" || event.key === "ArrowUp") {
        event.preventDefault();
        if (list.hidden) look(); else moveTo(marked + (event.key === "ArrowDown" ? 1 : -1));
      } else if (event.key === "Enter") {
        event.preventDefault();
        if (!list.hidden) pick(marked);
      } else if (event.key === "Escape") {
        input.value = "";
        open(false);
      }
    });
    // The press would take the focus from the field, which shuts the list before the click lands.
    list.addEventListener("pointerdown", function (event) { event.preventDefault(); });
    list.addEventListener("mousedown", function (event) { event.preventDefault(); });
    list.addEventListener("click", function (event) {
      var item = event.target.closest("[data-i]");
      if (item) pick(Number(item.dataset.i));
    });
  }

  function statusHtml(game) {
    var last = game.times[game.times.length - 1];
    return "Last updated " + dayWords(last) + " " + calendar(last).year + ", " + zoneWords(last);
  }
  function rangeWords(v) { return v.range.span === Infinity ? "Since " + dayWords(v.from) : v.range.words; }
  function failed(el, error) {
    console.error(error);
    el.innerHTML = '<p class="bf-ticker-failed">The ownership numbers didn\'t load. Check your connection and reload the page.</p>';
  }

  // ---- Sharing ----

  // The button, which waits for a chart to share.
  var SHARE = '<button type="button" class="bf-button bf-button-compact bf-ticker-share" aria-label="Share this chart" disabled>' +
    '<i class="bi bi-box-arrow-up" aria-hidden="true"></i><span>Share</span></button>';

  // Open the pop-up with a view (windowOf()'s) of some players as a picture. more: its title and
  // note, and the query that brings a reader back to the same players.
  function share(o, v, all, more) {
    window.bfShare.open({
      game: o.game, title: more.title || "", note: more.note || "",
      link: "https://bitinthat.netlify.app" + window.location.pathname.replace(/\.html$/, "") + (more.query || ""),
      times: v.times.slice(v.first, v.last + 1).map(function (t) { return Math.max(t, v.from); }), from: v.from, to: v.to,
      players: all.map(function (series) {
        var p = series.player;
        return { name: p.name, position: p.position, badge: p.badge, values: series.values.slice(v.first, v.last + 1) };
      })
    });
  }

  // ---- One player ----

  function player(el, o) {
    var game = null, series = null, v = null, asked = null, range = RANGES[RANGES.length - 1];
    el.classList.add("bf-ticker", "bf-ticker-one");
    el.innerHTML =
      '<div class="bf-ticker-top"><div class="bf-ticker-name"></div><div class="bf-ticker-search"></div>' + SHARE + "</div>" +
      '<div class="bf-ticker-quote"><div class="bf-ticker-figures"></div><div class="bf-ticker-when"></div><div class="bf-ticker-status"></div></div>' +
      '<div class="bf-ticker-controls"><div></div></div><div></div><dl class="bf-ticker-stats"></dl>';
    function part(name) { return el.querySelector(".bf-ticker-" + name); }
    var figures = part("figures"), when = part("when");
    var draw = makePlot(el.children[3], point);
    rangePicker(part("controls").firstChild, range, function (picked) { range = picked; show(); });
    part("share").addEventListener("click", function () { share(o, v, [series], { query: "?playerid=" + series.id }); });

    // The figures: at the snapshot pointed at, or the last.
    function point(index) {
      var i = index === null ? v.last : index, value = series.values[i], moved = value - series.values[v.first];
      var words = index === null ? rangeWords(v) : momentWords(v.times[i]);
      figures.innerHTML = '<span class="bf-ticker-value">' + percent(value) + "</span>" + changeHtml(moved);
      when.textContent = words;
      return percent(value) + ", " + change(moved).text + ", " + words;
    }

    function show() {
      v = windowOf(game, [series.values], range);
      v.lines = [{ values: series.values }];
      v.bars = changes(series.values, v);
      v.way = change(series.values[v.last] - series.values[v.first]).way;

      var p = series.player, all = known(series.values), now = known(series.values.slice(v.first, v.last + 1));
      var biggest = changes(series.values, windowOf(game, [series.values], RANGES[RANGES.length - 1]))
        .reduce(function (most, day) { return Math.abs(day.value) > Math.abs(most) ? day.value : most; }, 0);
      var rank = 1 + Object.values(game.players).filter(function (other) { return other.own > p.own; }).length;
      part("name").innerHTML = badge(p.badge) + '<div><span class="bf-ticker-title">' + esc(p.name) + '</span><span class="bf-ticker-sub">' + esc(p.position) + ", " + price(p.price) + "</span></div>";
      part("status").innerHTML = statusHtml(game);
      part("stats").innerHTML = [
        ["Start", percent(now[0])], ["High", percent(Math.max.apply(null, now))], ["Low", percent(Math.min.apply(null, now))],
        ["Official", percent(series.official[v.last])], ["Completion", percent(game.complete[v.last])], ["Rank", "#" + rank],
        ["Season high", percent(Math.max.apply(null, all))], ["Season low", percent(Math.min.apply(null, all))], ["Biggest day", changeHtml(biggest)]
      ].map(function (stat) { return "<div><dt>" + stat[0] + "</dt><dd>" + stat[1] + "</dd></div>"; }).join("");
      draw(v);
      part("share").disabled = false;
    }

    // The last player asked for wins, however long each takes to load.
    function choose(id) {
      asked = id;
      return game.series(id).then(function (loaded) {
        if (asked !== id) return;
        series = loaded;
        show();
      });
    }
    function pick(id) {
      var url = new URL(window.location);
      url.searchParams.set("playerid", id);
      window.history.replaceState(null, "", url);
      choose(id).catch(function (error) { failed(el, error); });
    }

    loadGame(o).then(function (loaded) {
      game = loaded;
      var wanted = new URLSearchParams(window.location.search).get("playerid");
      playerSearch(part("search"), game.players, pick);
      // The page's own links to a player draw him here rather than load the page again.
      document.addEventListener("click", function (event) {
        var link = event.target.closest('a[href*="playerid="]');
        if (!link || event.metaKey || event.ctrlKey || event.shiftKey) return;
        var url = new URL(link.href), id = url.searchParams.get("playerid");
        if (url.pathname !== window.location.pathname || !game.players[id]) return;
        event.preventDefault();
        pick(id);
        var still = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
        el.scrollIntoView({ behavior: still ? "auto" : "smooth" });
      });
      // He opens on the player in the address, else the page's own choice, else the most owned.
      var listed = [wanted, o.player].filter(function (id) { return game.players[id]; });
      return choose(listed.length ? listed[0] : Object.keys(game.players).reduce(function (most, id) {
        return game.players[id].own > game.players[most].own ? id : most;
      }));
    }).catch(function (error) { failed(el, error); });
  }

  // ---- Several players ----

  function compare(el, o) {
    var loading = null, game = null, all = [], clubs = [], v = null, alone = null, asked = null, range = RANGES[RANGES.length - 1];
    var listeners = [], shared = null;
    el.classList.add("bf-ticker");
    el.innerHTML =
      '<div class="bf-ticker-top"><div class="bf-ticker-name"><div><span class="bf-ticker-title"></span><span class="bf-ticker-sub"></span></div></div>' + SHARE + "</div>" +
      '<div class="bf-ticker-quote"><div class="bf-ticker-when"></div><div class="bf-ticker-status"></div></div>' +
      '<div class="bf-ticker-controls"><div></div></div><div></div><ul class="bf-ticker-keys"></ul>';
    function part(name) { return el.querySelector(".bf-ticker-" + name); }
    var keys = part("keys");
    var plot = makePlot(el.children[3], point);
    rangePicker(part("controls").firstChild, range, function (picked) { range = picked; draw(); });
    part("share").addEventListener("click", function () { share(o, v, all, shared); });

    // Each player's figures: at the snapshot pointed at, or the last.
    function point(index) {
      var i = index === null ? v.last : index, words = index === null ? rangeWords(v) : momentWords(v.times[i]);
      part("when").textContent = words;
      return words + ": " + all.map(function (series, n) {
        var value = series.values[i], start = known(series.values.slice(v.first))[0];
        keys.children[n].querySelector(".bf-ticker-figures").innerHTML = value === null ? "" :
          '<span class="bf-ticker-value">' + percent(value) + "</span>" + changeHtml(value - start);
        return series.player.name + " " + (value === null ? "not listed" : percent(value));
      }).join(", ");
    }

    function draw() {
      v = windowOf(game, all.map(function (series) { return series.values; }), range);
      v.lines = all.map(function (series, n) {
        return { values: series.values, colour: "--bf-series-" + (n + 1), club: clubs[n], badge: clubs[n] && series.player.badge,
                 faded: alone !== null && alone !== series.id };
      });
      plot(v);
      // Each player's adjusted ownership at the end of the range, and how far it moved over it.
      var moves = {};
      all.forEach(function (series) {
        var now = series.values[v.last], start = known(series.values.slice(v.first))[0];
        moves[series.id] = now === null || start === undefined ? null :
          { now: now, change: now - start, percent: 100 * (now - start) / start };
      });
      listeners.forEach(function (listener) { listener({ range: range, moves: moves }); });
    }

    // Draw one player's line alone, the others faded behind it; or, again, all of them.
    function pickOut(id) {
      alone = alone === id ? null : id;
      Array.from(keys.children).forEach(function (item, n) {
        item.firstChild.setAttribute("aria-pressed", alone === all[n].id);
      });
      draw();
    }

    function load() {
      loading = loading || loadGame(o).then(function (loaded) { game = loaded; });
      return loading;
    }

    // headline: the title of the chart's picture, where the page's own title isn't around it.
    function show(ids, title, note, headline) {
      var asking = asked = ids.join();
      load().then(function () {
        return Promise.all(ids.map(function (id) { return game.series(String(id)); }));
      }).then(function (loaded) {
        if (asking !== asked) return;
        all = loaded;
        alone = null;
        // Each line in its club's colour. A line drawn the exact colour of an earlier one, on
        // either theme, takes the first of solid, dashed and dotted none of those has (cycling
        // when all three are taken): a club's own players, and clubs that share a colour
        // (Collingwood and Richmond black on the light theme, Collingwood and Geelong white on
        // the dark), tell apart away from their badges.
        var patterns = ["", " is-dashed", " is-dotted"], drawn = [];
        clubs = all.map(function (series) {
          var club = clubLine(series.player.badge);
          if (club) {
            var line = { light: club.main.toLowerCase(), dark: (club.deep ? club.other : club.main).toLowerCase() };
            var taken = drawn.filter(function (earlier) {
              return earlier.light === line.light || earlier.dark === line.dark;
            }).map(function (earlier) { return earlier.pattern; });
            line.pattern = patterns.filter(function (pattern) { return taken.indexOf(pattern) < 0; })[0];
            if (line.pattern === undefined) line.pattern = patterns[taken.length % 3];
            club.pattern = line.pattern;
            drawn.push(line);
          }
          return club;
        });
        part("title").textContent = title;
        part("sub").textContent = note || "";
        shared = { title: headline || title, note: note };
        part("status").innerHTML = statusHtml(game);
        keys.innerHTML = all.map(function (series, n) {
          var swatch = clubs[n] ? "<span" + paint(clubs[n], "bf-ticker-swatch") + "></span>" :
            '<span class="bf-ticker-swatch" style="--line: var(--bf-series-' + (n + 1) + ')"></span>';
          return '<li><button type="button" aria-pressed="false">' + swatch + badge(series.player.badge) +
            '<span class="bf-ticker-found">' + esc(series.player.name) + "</span>" +
            '<span class="bf-ticker-figures"></span></button></li>';
        }).join("");
        Array.from(keys.children).forEach(function (item, n) {
          item.firstChild.addEventListener("click", function () { pickOut(all[n].id); });
        });
        draw();
        part("share").disabled = false;
      }).catch(function (error) { failed(el, error); });
    }
    // listen(fn): fn hears, each time the chart draws, its range and moves: by player id, his
    // adjusted ownership at the end of the range and its change over it (null if not listed).
    return { show: show, listen: function (listener) { listeners.push(listener); } };
  }

  window.bfTicker = {
    player: player, compare: compare, badge: badge,
    percent: percent, change: change, calendar: calendar, hourWords: hourWords, midnight: midnight, luminance: luminance, badgeDigits: badgeDigits
  };
})();
