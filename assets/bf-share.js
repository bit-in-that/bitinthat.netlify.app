// An ownership chart as a picture to post: what is on the screen, painted in the reader's browser
// when Share is pressed, and the pop-up that copies, saves or posts it.
//
//   bfShare.open(chart)
//
//   chart: { game, title, note     "AFL Fantasy"; what the players have in common, for several
//            link                  the page the post sends people to
//            times, from, to       the snapshots shown, in seconds, and the range they cover
//            players }             [{ name, position, badge, values }], values (or null) at times
//
// One player is his badge, name and number in his club's colours, over his line. Several are a
// list, each with his line, number and change. Always in the light theme, since the picture leaves the site.
//
// Needs assets/bf-ticker.js, for its words and numbers.
(function () {
  "use strict";

  var SITE = "bitinthat.netlify.app";
  var DAY = 24 * 3600;
  // Pixels: a post 4 wide by 5 tall, as tall as Instagram's feed shows, and its margin.
  var W = 1080, H = 1350, M = 56, FOOT = 114;
  var RED = "#D0181C", LOGO_RED = "#EB2427", WHITE = "#FFFFFF", INK = "#111214", MUTED = "#5E6370", RULE = "#E4E4E7", EDGE = "#CFCFD4";
  var LINES = { "is-up": "#047857", "is-down": "#B91C1C", "is-flat": MUTED };
  // The badge's own drawing size (modules/badges.R).
  var BADGE_W = 658.43, BADGE_H = 920.64;

  // ---- What the picture is painted with ----

  function kanit(size) { return "italic 900 " + size + 'px Kanit, "Arial Black", sans-serif'; }
  function inter(size, weight) { return weight + " " + size + 'px Inter, "Segoe UI", system-ui, sans-serif'; }

  // A canvas uses a web font only once it has loaded, and each loads in pieces, by the letters asked for.
  function loadFonts(words) {
    return Promise.all([kanit(16), inter(16, 500), inter(16, 600), inter(16, 700)].map(function (font) {
      // Without them the picture is in the device's own fonts, which beats no picture.
      return document.fonts.load(font, words).catch(function () {});
    }));
  }

  function loadImage(src) {
    return new Promise(function (resolve, reject) {
      var image = new Image();
      image.onload = function () { resolve(image); };
      image.onerror = function () { reject(new Error(src + " didn't load")); };
      image.src = src;
    });
  }

  function clubOf(key) { return key.slice(0, key.lastIndexOf("_")); }

  function loadBadges(players) {
    var clubs = {};
    players.forEach(function (p) { if (p.badge) clubs[clubOf(p.badge)] = null; });
    return Promise.all(Object.keys(clubs).map(function (club) {
      return loadImage("../assets/badges/" + club + ".svg").then(function (image) { clubs[club] = image; });
    })).then(function () { return clubs; });
  }

  // The logo's shapes, the first of them its molecule.
  var logo = null;
  function loadLogo() {
    logo = logo || fetch("../assets/brand/bit-fantasy-logo.svg").then(function (response) {
      if (!response.ok) throw new Error("the logo answered " + response.status);
      return response.text();
    }).then(function (svg) {
      return Array.from(new DOMParser().parseFromString(svg, "image/svg+xml").querySelectorAll("path"), function (path) {
        return new Path2D(path.getAttribute("d"));
      });
    });
    logo.catch(function () { logo = null; });
    return logo;
  }

  // ---- Painting ----

  function painter(on, badges, shapes) {
    function text(words, x, y, font, colour, align) {
      on.font = font;
      on.fillStyle = colour;
      on.textAlign = align || "left";
      on.fillText(words, x, y);
    }
    function widthOf(words, font) {
      on.font = font;
      return on.measureText(words).width;
    }
    function rule(x1, y1, x2, y2, colour, width) {
      on.strokeStyle = colour;
      on.lineWidth = width;
      on.beginPath();
      on.moveTo(x1, y1);
      on.lineTo(x2, y2);
      on.stroke();
    }
    function shape(paths, x, y, scale, colour) {
      on.save();
      on.translate(x, y);
      on.scale(scale, scale);
      on.fillStyle = colour;
      paths.forEach(function (path) { on.fill(path); });
      on.restore();
    }
    return {
      on: on,
      text: text,
      widthOf: widthOf,
      rule: rule,
      box: function (x, y, w, h, colour) {
        on.fillStyle = colour;
        on.fillRect(x, y, w, h);
      },
      // A box with rounded corners.
      pill: function (x, y, w, h, corner, colour) {
        on.fillStyle = colour;
        on.beginPath();
        on.moveTo(x + corner, y);
        on.arcTo(x + w, y, x + w, y + h, corner);
        on.arcTo(x + w, y + h, x, y + h, corner);
        on.arcTo(x, y + h, x, y, corner);
        on.arcTo(x, y, x + w, y, corner);
        on.fill();
      },
      // A white edge for words to be painted over.
      halo: function (words, x, y, font, align) {
        on.font = font;
        on.textAlign = align;
        on.strokeStyle = WHITE;
        on.lineWidth = 12;
        on.lineJoin = "round";
        on.strokeText(words, x, y);
      },
      // Words centred up and down on y, by their capitals.
      middle: function (words, x, y, font, colour, align) {
        on.font = font;
        text(words, x, y + on.measureText("H").actualBoundingBoxAscent / 2, font, colour, align);
      },
      // The largest size, up to most, that fits words in the room. font: a size's font.
      fit: function (words, font, most, room) {
        return Math.min(most, Math.floor(most * room / widthOf(words, font(most))));
      },
      logo: function (x, y, height) { shape(shapes, x, y, height / 295, LOGO_RED); },
      molecule: function (right, y, height) { shape([shapes[0]], right - 296 * height / 287, y - 7 * height / 287, height / 287, WHITE); },
      // A player's jumper badge, as bf-ticker.js's badge() draws it.
      badge: function (key, x, y, height) {
        var scale = height / BADGE_H, club = clubOf(key), number = parseInt(key.slice(club.length + 1), 10);
        on.save();
        on.translate(x, y);
        on.scale(scale, scale);
        on.drawImage(badges[club], 0, 0, BADGE_W, BADGE_H);
        if (!isNaN(number)) {
          var digits = window.bfTicker.badgeDigits(number);
          on.transform.apply(on, digits.matrix);
          on.fillStyle = window.BF_BADGES.colours[club];
          digits.places.forEach(function (place) {
            on.save();
            on.translate(place.x, 0);
            on.fill(new Path2D(document.getElementById("bf-d-" + place.digit).getAttribute("d")));
            on.restore();
          });
        }
        on.restore();
      }
    };
  }

  // A player's line, the wash under it, a dotted line level with its start, and a dot at each end.
  // at: { x, y: places for a time and a value; right, floor: where the chart ends; line, dot, ring }
  function drawLine(paint, chart, p, at) {
    var on = paint.on, points = [], colour = LINES[p.way];
    p.values.forEach(function (value, i) {
      if (value !== null) points.push([at.x(chart.times[i]), at.y(value)]);
    });
    var first = points[0], last = points[points.length - 1];
    function trace() {
      on.beginPath();
      points.forEach(function (point) { on.lineTo(point[0], point[1]); });
    }
    on.save();
    on.lineJoin = on.lineCap = "round";
    on.fillStyle = on.strokeStyle = colour;

    var wash = on.createLinearGradient(0, Math.min.apply(null, points.map(function (point) { return point[1]; })), 0, at.floor);
    wash.addColorStop(0, colour + "42");
    wash.addColorStop(1, colour + "05");
    trace();
    on.lineTo(last[0], at.floor);
    on.lineTo(first[0], at.floor);
    on.fillStyle = wash;
    on.fill();

    on.globalAlpha = 0.6;
    on.lineWidth = at.line * 0.45;
    on.setLineDash([at.line * 0.5, at.line * 1.5]);
    on.beginPath();
    on.moveTo(first[0], first[1]);
    on.lineTo(at.right, first[1]);
    on.stroke();
    on.globalAlpha = 1;
    on.setLineDash([]);

    trace();
    on.lineWidth = at.line;
    on.stroke();
    [first, last].forEach(function (point) {
      on.beginPath();
      on.arc(point[0], point[1], at.dot, 0, 2 * Math.PI);
      on.fillStyle = colour;
      on.fill();
      if (at.ring) {
        on.lineWidth = at.ring;
        on.strokeStyle = WHITE;
        on.stroke();
      }
    });
    on.restore();
    return points;
  }

  function drawFoot(paint, height) {
    paint.rule(M, height - FOOT + 1, W - M, height - FOOT + 1, EDGE, 2);
    paint.logo(M, height - 56 - 23, 46);
    paint.middle(SITE, W - M, height - 56, inter(30, 600), INK, "right");
  }

  // The words for a time at either end of the chart. A season that is over needs its year.
  function endWords(chart, t) {
    var part = window.bfTicker.calendar(t), words = part.day + " " + part.month;
    if (Date.now() / 1000 - chart.to > 30 * DAY) words += " " + part.year;
    return words;
  }

  // The words along the bottom, evenly spaced from the first dot to the last: hours within a day,
  // else dates as evenly apart as they can be. Up to two weeks, a date between is its number alone.
  function timeWords(chart) {
    var span = chart.to - chart.from, calendar = window.bfTicker.calendar, hour = window.bfTicker.hourWords;
    var start = endWords(chart, chart.from), end = endWords(chart, chart.to), between = [], count, words;
    if (span <= DAY) {
      start += ", " + hour(chart.from);
      end += ", " + hour(chart.to);
      count = span < DAY / 3 ? 1 : 4;
      words = hour;
    } else {
      // The days from one end's date to the other's.
      var days = Math.round((window.bfTicker.midnight(chart.to) - window.bfTicker.midnight(chart.from)) / DAY), near = days <= 14;
      count = (near ? [7, 6, 5, 4, 3, 2] : [5, 4, 3]).find(function (n) { return days % n === 0; }) || (days > 4 ? 4 : 1);
      words = function (t) {
        var part = calendar(t);
        return near && days % count === 0 && part.day !== "1" ? part.day : part.day + " " + part.month;
      };
    }
    for (var k = 1; k < count; k++) between.push(words(chart.from + span * k / count));
    return [start].concat(between, end);
  }

  // ---- One player ----

  function drawOne(paint, chart, p) {
    var percent = window.bfTicker.percent, head = 370;
    var lines = p.badge && window.BF_BADGES.lines[clubOf(p.badge)], ground = lines ? lines[0] : RED;
    // White words where they stand out enough from the club's colour, else black.
    var words = 1.05 / (window.bfTicker.luminance(ground) + 0.05) >= 3.9 ? WHITE : INK;
    paint.box(0, 0, W, head, ground);
    var left = M;
    if (p.badge) {
      paint.badge(p.badge, M, (head - 264) / 2, 264);
      left += 264 * BADGE_W / BADGE_H + 44;
    }
    var size = paint.fit(p.name, kanit, 96, W - M - left), top = (head - size * 1.1 - 190) / 2;
    paint.text(p.name, left, top + size * 0.9, kanit(size), words);
    paint.text(percent(p.now), left + 2, top + size * 1.1 + 162, kanit(190), words);

    var x0 = M + 14, x1 = W - M - 14, highest = head + 102, floor = 1018, lowest = floor - 84;
    var times = timeWords(chart), last = times.length - 1, timeFont = inter(28, 600);
    // A date between that would run into an end's words, which are wider once they need the year,
    // is left out, and so is its twin from the other end, so the dates left stay evenly spaced.
    var startEdge = M + paint.widthOf(times[0], timeFont) + 24, endEdge = W - M - paint.widthOf(times[last], timeFont) - 24;
    var crowded = times.map(function (time, k) {
      var along = x0 + (x1 - x0) * k / last, half = paint.widthOf(time, timeFont) / 2;
      return k % last !== 0 && (along - half < startEdge || along + half > endEdge);
    });
    times.forEach(function (time, k) {
      var along = x0 + (x1 - x0) * k / last, end = k % last === 0;
      if (!end) paint.rule(along, highest - 44, along, floor, RULE, 2);
      if (crowded[k] || crowded[last - k]) return;
      paint.text(time, k === 0 ? M : end ? W - M : along, floor + 46, timeFont, end ? INK : MUTED,
                 k === 0 ? "left" : end ? "right" : "center");
    });
    paint.rule(M, floor, W - M, floor, EDGE, 3);
    var points = drawLine(paint, chart, p, {
      x: function (t) { return x0 + (t - chart.from) / (chart.to - chart.from) * (x1 - x0); },
      y: function (value) { return lowest - (value - p.low) / Math.max(p.high - p.low, 0.1) * (lowest - highest); },
      right: x1, floor: floor, line: 8, dot: 16, ring: 5
    });

    // Each end's number goes over or under its dot, whichever has less of the line in its way.
    function label(point, value, x, align) {
      var font = inter(36, 700), room = paint.widthOf(value, font) + 12, over = 0, under = 0;
      // How much of the line runs through the space for a number on each side.
      points.slice(1).forEach(function (to, i) {
        var from = points[i], steps = Math.ceil(Math.max(Math.abs(to[0] - from[0]), Math.abs(to[1] - from[1])));
        for (var step = 0; step < steps; step++) {
          var above = point[1] - from[1] - (to[1] - from[1]) * step / steps;
          if (Math.abs(from[0] + (to[0] - from[0]) * step / steps - point[0]) > room) continue;
          if (above > 26 && above < 70) over++;
          if (above < -24 && above > -66) under++;
        }
      });
      var up = point[1] + (over > under ? 58 : -34);
      // Where the line runs through both, a white edge keeps the number clear of it.
      if (Math.min(over, under)) paint.halo(value, x, up, font, align);
      paint.text(value, x, up, font, INK, align);
    }
    label(points[0], percent(p.start), M, "left");
    label(points[points.length - 1], percent(p.now), W - M, "right");

    // Three figures: one at each edge, and one midway between those.
    var stats = [["Position", p.position], ["High", percent(p.high)], ["Low", percent(p.low)]].map(function (stat) {
      var name = paint.widthOf(stat[0], inter(30, 500));
      return { name: stat[0], value: stat[1], gap: name + 14, width: name + 14 + paint.widthOf(stat[1], inter(38, 700)) };
    });
    var spare = (W - 2 * M - stats.reduce(function (sum, stat) { return sum + stat.width; }, 0)) / 2, along = M;
    stats.forEach(function (stat) {
      paint.text(stat.name, along, 1173, inter(30, 500), MUTED);
      paint.text(stat.value, along + stat.gap, 1173, inter(38, 700), INK);
      along += stat.width + spare;
    });
    drawFoot(paint, H);
  }

  // ---- Several players ----

  // The list's rows share the picture's height, but no more than a third of it each: two players
  // make a shorter picture.
  var HEAD = 180, KEY = 74;
  function rowHeight(count) { return Math.min(324, (H - HEAD - KEY - 10 - FOOT) / count); }
  function heightFor(count) { return count === 1 ? H : Math.round(HEAD + KEY + 10 + FOOT + rowHeight(count) * count); }

  function drawSeveral(paint, chart) {
    var percent = window.bfTicker.percent, players = chart.players;
    var tall = rowHeight(players.length), roomy = players.length <= 6, height = heightFor(players.length);

    paint.box(0, 0, W, HEAD, RED);
    paint.molecule(W - M, (HEAD - 104) / 2, 104);
    var room = W - 2 * M - 104 - 40, size = paint.fit(chart.title, kanit, 62, room);
    var bold = function (size) { return inter(size, 700); };
    paint.middle(chart.title, M, HEAD / 2 - (chart.note ? 20 : 0), kanit(size), WHITE);
    if (chart.note) paint.middle(chart.note, M, HEAD / 2 + 36, inter(30, 600), WHITE);

    // Where every row's line starts and ends, under the dates it runs between.
    var x0 = 480, x1 = 780, dot = roomy ? 10 : 8;
    var dates = [endWords(chart, chart.from), endWords(chart, chart.to)];
    // Within a day the hours tell the ends apart.
    if (dates[0] === dates[1]) dates = [window.bfTicker.hourWords(chart.from), window.bfTicker.hourWords(chart.to)];
    var date = bold(paint.fit(dates.join("    "), bold, 30, x1 - x0 + 2 * dot));
    paint.text(dates[0], x0 - dot, HEAD + KEY - 22, date, INK);
    paint.text(dates[1], x1 + dot, HEAD + KEY - 22, date, INK, "right");
    paint.rule(M, HEAD + KEY - 1, W - M, HEAD + KEY - 1, EDGE, 2);

    // One scale for all the rows, so a steeper line is a bigger move.
    var scale = tall / 2 / Math.max.apply(null, players.map(function (p) { return Math.max(p.high - p.low, 0.1); }));
    var badgeTall = Math.min(104, tall - 22), nameLeft = M + badgeTall * BADGE_W / BADGE_H + 24, nameRoom = x0 - dot - 18 - nameLeft;
    var most = roomy ? 38 : 32, pillFont = inter(roomy ? 29 : 24, 600), pillTall = roomy ? 41 : 33;
    players.forEach(function (p, i) {
      var top = HEAD + KEY + tall * i, middle = top + tall / 2, centre = (p.high + p.low) / 2, name = p.name;
      if (i) paint.rule(M, top + 1, W - M, top + 1, RULE, 2);
      if (p.badge) paint.badge(p.badge, M, middle - badgeTall / 2, badgeTall);

      // A long name keeps its size by losing its first name to an initial.
      if (paint.fit(name, bold, most, nameRoom) < most * 0.8) name = name.replace(/^(\S)\S*/, "$1.");
      paint.middle(name, nameLeft, middle - (roomy ? 20 : 17), bold(paint.fit(name, bold, most, nameRoom)), INK);
      paint.middle(p.position, nameLeft, middle + (roomy ? 23 : 19), inter(roomy ? 27 : 24, 500), MUTED);

      drawLine(paint, chart, p, {
        x: function (t) { return x0 + (t - chart.from) / (chart.to - chart.from) * (x1 - x0); },
        y: function (value) { return middle - (value - centre) * scale; },
        right: x1, floor: top + tall - 8, line: roomy ? 6 : 5, dot: dot
      });

      // The number now, over its change in a box of the line's colour.
      var change = window.bfTicker.change(p.now - p.start).text, pillWide = Math.max(roomy ? 124 : 104, paint.widthOf(change, pillFont) + 28);
      paint.middle(percent(p.now), W - M, middle - (roomy ? 26 : 21), inter(roomy ? 42 : 35, 700), INK, "right");
      paint.pill(W - M - pillWide, middle + (roomy ? 3 : 2), pillWide, pillTall, roomy ? 10 : 8, LINES[p.way]);
      paint.middle(change, W - M - 14, middle + (roomy ? 3 : 2) + pillTall / 2, pillFont, WHITE, "right");
    });
    drawFoot(paint, height);
  }

  // ---- The picture ----

  // What the chart says of each player over the range.
  function measure(chart) {
    return Object.assign({}, chart, {
      players: chart.players.map(function (p) {
        var known = p.values.filter(function (value) { return value !== null; });
        var start = known[0], now = known[known.length - 1];
        return Object.assign({}, p, {
          start: start, now: now, high: Math.max.apply(null, known), low: Math.min.apply(null, known),
          way: window.bfTicker.change(now - start).way
        });
      })
    });
  }

  function makePicture(chart) {
    var words = chart.players.map(function (p) { return p.name; }).join("") + chart.title + chart.note + "0123456789.%$+\u2212";
    return Promise.all([loadBadges(chart.players), loadLogo(), loadFonts(words)]).then(function (loaded) {
      var canvas = document.createElement("canvas");
      canvas.width = W;
      canvas.height = heightFor(chart.players.length);
      var on = canvas.getContext("2d");
      on.fillStyle = WHITE;
      on.fillRect(0, 0, canvas.width, canvas.height);
      var paint = painter(on, loaded[0], loaded[1]);
      if (chart.players.length === 1) drawOne(paint, chart, chart.players[0]); else drawSeveral(paint, chart);
      return new Promise(function (resolve, reject) {
        canvas.toBlob(function (blob) { if (blob) resolve(blob); else reject(new Error("the picture couldn't be made")); }, "image/png");
      });
    });
  }

  // The words a post starts with, for the reader to change.
  function postWords(chart) {
    var p = chart.players[0], percent = window.bfTicker.percent, words;
    if (chart.players.length === 1) {
      words = p.name + " is in " + percent(p.now) + " of " + chart.game + " teams" +
        (p.way === "is-flat" ? "." : (p.way === "is-up" ? ", up from " : ", down from ") + percent(p.start) + ".");
    } else {
      words = chart.title + (chart.note ? " (" + chart.note + ")" : "") + ", " + endWords(chart, chart.from) + " to " + endWords(chart, chart.to) + ".";
    }
    return words + "\n\n" + chart.link;
  }

  function fileName(chart) {
    var words = chart.players.length === 1 ? chart.players[0].name + " ownership" : chart.title;
    return words.normalize("NFD").replace(/[\u0300-\u036f'’]/g, "").toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "") + ".png";
  }

  // ---- The pop-up ----

  function canCopy() { return typeof ClipboardItem === "function" && !!navigator.clipboard && typeof navigator.clipboard.write === "function"; }
  // Whether the device's own share menu takes a picture. A computer's can, but its apps rarely do.
  function canHandOver() {
    return window.matchMedia("(pointer: coarse)").matches && typeof navigator.canShare === "function" &&
      navigator.canShare({ files: [new File(["-"], "chart.png", { type: "image/png" })] });
  }

  // A button waits for the picture to be made.
  function button(name, icon, words, more) {
    return '<button type="button" class="bf-button bf-share-' + name + (more || "") + '" disabled>' +
      icon.split(" ").map(function (i) { return '<i class="bi bi-' + i + '" aria-hidden="true"></i>'; }).join("") +
      "<span>" + words + "</span></button>";
  }

  function open(shown) {
    var chart = measure(shown), phone = canHandOver(), url = null, file = null, back = document.activeElement;
    var dialog = document.createElement("dialog");
    dialog.className = "bf-share";
    dialog.tabIndex = -1;
    dialog.setAttribute("aria-labelledby", "bf-share-title");
    dialog.innerHTML =
      '<div class="bf-share-parts"><div class="bf-share-head"><h2 id="bf-share-title">Share this chart</h2>' +
      '<button type="button" class="bf-icon-button bf-share-close" aria-label="Close"><i class="bi bi-x-lg" aria-hidden="true"></i></button></div>' +
      '<div class="bf-share-picture" style="--bf-share-tall: ' + heightFor(chart.players.length) / W + '"></div>' +
      '<div class="bf-share-ways">' + (phone ? button("send", "twitter-x instagram", "Share to an app", " bf-button-primary") :
        '<label for="bf-share-words">Words for your post</label><textarea id="bf-share-words" class="bf-share-words" rows="5"></textarea>' +
        button("x", "twitter-x", "Post on X", " bf-button-primary") + button("instagram", "instagram", "Post on Instagram")) +
      '<div class="bf-share-keep">' + (canCopy() ? button("copy", "copy", "Copy picture") : "") + button("save", "download", "Save picture") + "</div>" +
      '<p class="bf-share-note" role="status"></p></div></div>';
    function part(name) { return dialog.querySelector(".bf-share-" + name); }
    function say(html) { part("note").innerHTML = html; }

    function save() {
      var link = document.createElement("a");
      link.href = url;
      link.download = file.name;
      link.click();
    }
    function copy() { return navigator.clipboard.write([new ClipboardItem({ "image/png": file })]); }
    // A new tab, and a link to it in case the browser stops it opening.
    function visit(address, name, words) {
      window.open(address, "_blank", "noopener");
      say(words + ' <a href="' + address.replace(/&/g, "&amp;") + '" target="_blank" rel="noopener">Open ' + name + "</a>");
    }

    // A site can hand X the words of a post but not a picture, so the picture goes by the clipboard.
    function postOnX() {
      var address = "https://x.com/intent/post?text=" + encodeURIComponent(part("words").value);
      var keys = /Mac/.test(navigator.platform) ? "Cmd+V" : "Ctrl+V";
      function pasted() { visit(address, "X", "<strong>The picture is copied.</strong> Click in your post on X and press " + keys + " to add it."); }
      function saved() {
        save();
        visit(address, "X", "<strong>The picture is saved to your downloads.</strong> Add it to your post on X.");
      }
      // The copy comes first: a browser takes one only from the tab in front.
      if (canCopy()) copy().then(pasted, saved); else saved();
    }
    function postOnInstagram() {
      save();
      visit("https://www.instagram.com/", "Instagram", "<strong>The picture is saved to your downloads.</strong> On Instagram, press Create and choose it.");
    }
    function handOver() {
      navigator.share({ files: [file] }).catch(function (error) {
        // Shutting the menu without choosing isn't a failure.
        if (error.name !== "AbortError") say("Your phone's share menu didn't open. Save the picture and post it from your photos.");
      });
    }

    var press = {
      send: handOver, x: postOnX, instagram: postOnInstagram,
      copy: function () {
        copy().then(function () { say("<strong>The picture is copied.</strong>"); },
                    function () { say("Your browser didn't let the picture be copied. Save it instead."); });
      },
      save: function () { save(); say("<strong>The picture is saved to your downloads.</strong>"); }
    };
    Object.keys(press).forEach(function (name) {
      if (part(name)) part(name).addEventListener("click", press[name]);
    });
    if (!phone) part("words").value = postWords(chart);
    part("close").addEventListener("click", function () { dialog.close(); });
    // A press on the page behind shuts it.
    dialog.addEventListener("pointerdown", function (event) {
      var box = dialog.getBoundingClientRect();
      if (event.target === dialog && (event.clientX < box.left || event.clientX > box.right || event.clientY < box.top || event.clientY > box.bottom)) dialog.close();
    });
    dialog.addEventListener("close", function () {
      document.documentElement.classList.remove("bf-pane-open");
      dialog.remove();
      // Not at once, since a save may still be reading it.
      if (url) setTimeout(function () { URL.revokeObjectURL(url); }, 10000);
      if (back) back.focus({ preventScroll: true });
    });
    document.body.appendChild(dialog);
    document.documentElement.classList.add("bf-pane-open");
    dialog.showModal();
    // Else the first button has it, and a phone draws a ring around the X.
    dialog.focus();

    makePicture(chart).then(function (blob) {
      if (!dialog.isConnected) return;
      file = new File([blob], fileName(chart), { type: "image/png" });
      url = URL.createObjectURL(blob);
      var image = new Image();
      image.alt = postWords(chart).split("\n")[0];
      image.src = url;
      part("picture").appendChild(image);
      dialog.querySelectorAll(".bf-share-ways button").forEach(function (way) { way.disabled = false; });
    }).catch(function (error) {
      console.error(error);
      say("The picture couldn't be made. Check your connection, then close this and press Share again.");
    });
  }

  window.bfShare = { open: open };
})();
