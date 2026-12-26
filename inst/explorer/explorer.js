// Behaviour of the page "Explore the waves". The arithmetic and the wording of
// numbers are in model.js; the data arrive in the element wx-data.
(function () {
  "use strict";

  var D, M = WaveModel, HOUR = 3600000, SVG = "http://www.w3.org/2000/svg";
  var station, range, charts = {}, syncing = false;

  function el(id) { return document.getElementById(id); }
  function all(selector) { return Array.prototype.slice.call(document.querySelectorAll(selector)); }
  function make(tag, attrs, parent, text) {
    var node = document.createElement(tag);
    Object.keys(attrs || {}).forEach(function (k) { node.setAttribute(k, attrs[k]); });
    if (text !== undefined) node.textContent = text;
    if (parent) parent.appendChild(node);
    return node;
  }
  function draw(tag, attrs, parent, text) {
    var node = document.createElementNS(SVG, tag);
    Object.keys(attrs).forEach(function (k) { node.setAttribute(k, attrs[k]); });
    if (text !== undefined) node.textContent = text;
    parent.appendChild(node);
    return node;
  }
  function colour(name) {
    return getComputedStyle(document.body).getPropertyValue("--wx-" + name).trim();
  }

  // Screen readers hear the result after the reader stops moving, not each step.
  var timers = {};
  function say(id, text) {
    clearTimeout(timers[id]);
    var node = el(id);
    node.setAttribute("aria-live", "off");
    node.textContent = text;
    timers[id] = setTimeout(function () {
      node.setAttribute("aria-live", "polite");
      node.textContent = "";
      node.textContent = text;
    }, 700);
  }

  // ---- 1. the calculator ----

  function sea() {
    return {
      hs: Number(el("wx-hs").value), tz: Number(el("wx-tz").value),
      dur: D.durations_s[Number(el("wx-dur").value)], h: Number(el("wx-h").value)
    };
  }

  function calculate() {
    var s = sea();
    var shown = {
      "wx-hs": s.hs.toFixed(1) + " m", "wx-tz": s.tz.toFixed(1) + " s",
      "wx-dur": M.duration(s.dur), "wx-h": s.h.toFixed(1) + " m"
    };
    Object.keys(shown).forEach(function (id) {
      el(id + "-out").textContent = shown[id];
      el(id).setAttribute("aria-valuetext", shown[id]);
    });
    say("wx-sentence", M.describe(s, D.model));
    el("wx-sea-note").textContent = M.seaNote(s.hs, s.tz, D.recorded_periods);
    el("wx-mid-model").textContent = M.middle(s.hs, s.tz, D.model.record_s, D.model).toFixed(1) + " m";
    ["older", "newer"].forEach(function (type) {
      var ratio = D.ratios[type];
      el("wx-mid-" + type).textContent = ratio === null ? "not known"
        : (ratio * s.hs).toFixed(1) + " m" + (s.hs < D.model.rogue_min_hs ? " (ratio from higher seas)" : "");
    });
    drawCurve(s);
  }

  function drawCurve(s) {
    var box = el("wx-curve"), width = Math.max(box.clientWidth, 260), height = 300;
    var left = 44, right = 12, top = 34, bottom = 44;
    var likely = M.mostLikely(s.hs, s.tz, s.dur, D.model), limit = D.model.rogue_ratio * s.hs;
    var end = Math.max(3 * s.hs, s.h * 1.1);
    function x(h) { return left + (width - left - right) * h / end; }
    function y(p) { return top + (height - top - bottom) * (1 - p); }
    function p(h) { return M.pHigher(h, s.hs, s.tz, s.dur, D.model); }

    box.textContent = "";
    var svg = draw("svg", { width: width, height: height, "aria-hidden": "true" }, box);
    [0, 0.25, 0.5, 0.75, 1].forEach(function (v) {
      draw("line", { x1: left, x2: width - right, y1: y(v), y2: y(v), "class": "wx-axis" }, svg);
      draw("text", { x: left - 6, y: y(v) + 4, "text-anchor": "end" }, svg, 100 * v + "%");
    });
    var gaps = [0.5, 1, 2, 5, 10, 20], gap = 20;
    gaps.some(function (g) { gap = g; return end / g <= width / 60; });
    for (var t = 0; t <= end; t += gap) {
      draw("text", { x: x(t), y: height - bottom + 18, "text-anchor": "middle" }, svg, String(t));
    }
    draw("text", { x: (left + width - right) / 2, y: height - 6, "text-anchor": "middle" }, svg, "Height (m)");

    var points = [];
    for (var i = 0; i <= 200; i++) points.push(x(end * i / 200).toFixed(1) + "," + y(p(end * i / 200)).toFixed(1));
    // two vertical marks: the most likely highest wave, and the rogue-wave limit
    [[likely, "most likely", "end", -5], [limit, "rogue above here", "start", 5]].forEach(function (m) {
      draw("line", { x1: x(m[0]), x2: x(m[0]), y1: top - 8, y2: y(0), "class": "wx-mark" }, svg);
      draw("text", { x: x(m[0]) + m[3], y: top - 14, "text-anchor": m[2] }, svg, m[1]);
    });
    draw("polyline", { points: points.join(" "), "class": "wx-line" }, svg);
    draw("polyline", {
      points: [x(s.h) + "," + y(0), x(s.h) + "," + y(p(s.h)), left + "," + y(p(s.h))].join(" "), "class": "wx-pick"
    }, svg);
    draw("circle", { cx: x(s.h), cy: y(p(s.h)), r: 6, "class": "wx-pick-dot" }, svg);
    box.setAttribute("aria-label",
      "Curve of the chance that at least one wave is higher than a given height. It falls from 100% to " +
      M.chance(p(s.hs * 1.5)) + " at " + (s.hs * 1.5).toFixed(1) + " m, " + M.chance(p(limit)) + " at " +
      limit.toFixed(1) + " m (the rogue-wave limit) and " + M.chance(p(end)) + " at " + end.toFixed(1) +
      " m. At the height you chose, " + s.h.toFixed(1) + " m, it is " + M.chance(p(s.h)) + ".");
  }

  // ---- 2. map and series ----

  var MONTHS = ["January", "February", "March", "April", "May", "June", "July", "August", "September",
    "October", "November", "December"];
  function two(n) { return (n < 10 ? "0" : "") + n; }
  function day(ms) {
    var d = new Date(ms);
    return d.getUTCDate() + " " + MONTHS[d.getUTCMonth()] + " " + d.getUTCFullYear();
  }
  function when(ms) {
    var d = new Date(ms);
    return day(ms) + ", " + two(d.getUTCHours()) + ":" + two(d.getUTCMinutes()) + " UTC";
  }
  function hours(n, one, many) { return M.count(n) + " " + (n === 1 ? one : many); }

  var first, last; // times of the series, in milliseconds
  function index(ms) { return Math.round((ms - first) / HOUR); }
  // The time of reading i, which can be some minutes after the full hour.
  function taken(i) { return first + i * HOUR + 1000 * (D.series.stations[station].late[i] || 0); }
  function info(id) { return D.stations.filter(function (s) { return s.id === id; })[0]; }

  var MEASURES = {
    hs: { name: "Significant wave height, Hs", unit: "m", digits: 1, what: "average of the highest third of the waves" },
    hmax: { name: "Highest wave", unit: "m", digits: 1, what: "tallest single wave of the record" },
    wind: { name: "Wind", unit: "kn", digits: 0, what: "ten-minute average wind speed" },
    gust: { name: "Gust", unit: "kn", digits: 0, what: "strongest short burst of wind" }
  };
  function reading(key, value) {
    return value === null ? "no reading" : value.toFixed(MEASURES[key].digits) + " " + MEASURES[key].unit;
  }

  function monthsBefore(ms, months) {
    var d = new Date(ms);
    var target = new Date(Date.UTC(d.getUTCFullYear(), d.getUTCMonth() - months, 1, d.getUTCHours()));
    var days = new Date(Date.UTC(target.getUTCFullYear(), target.getUTCMonth() + 1, 0)).getUTCDate();
    target.setUTCDate(Math.min(d.getUTCDate(), days));
    return target.getTime();
  }

  function rows(keys) {
    var s = D.series.stations[station], out = [];
    for (var i = 0; i < D.series.n; i++) out.push([new Date(first + i * HOUR), s[keys[0]][i], s[keys[1]][i]]);
    return out;
  }

  // Grey bands where neither line has a value for two hours or more.
  function shadeGaps(keys) {
    return function (canvas, area, g) {
      var s = D.series.stations[station], axis = g.xAxisRange();
      var from = Math.max(index(axis[0]), 0), to = Math.min(index(axis[1]), D.series.n - 1), open = null;
      canvas.fillStyle = colour("gap");
      for (var i = from; i <= to + 1; i++) {
        var empty = i <= to && s[keys[0]][i] === null && s[keys[1]][i] === null;
        if (empty && open === null) open = i;
        if (!empty && open !== null) {
          if (i - open > 1) {
            var a = Math.max(g.toDomXCoord(first + (open - 0.5) * HOUR), area.x);
            var b = Math.min(g.toDomXCoord(first + (i - 0.5) * HOUR), area.x + area.w);
            canvas.fillRect(a, area.y, b - a, area.h);
          }
          open = null;
        }
      }
    };
  }

  // Without the chart library the table and all controls still work.
  var NO_CHART = "The chart could not be drawn, because its library did not load. The table below has the highest and last values.";
  function hasLibrary() { return typeof Dygraph !== "undefined"; }

  function chart(id, keys, slider) {
    if (!hasLibrary()) {
      make("div", { "class": "wx-empty" }, el(id), NO_CHART);
      el(id).setAttribute("aria-label", NO_CHART);
      return;
    }
    var box = el(id), inner = make("div", { style: "width:100%;height:100%" }, box);
    var tip = make("div", { "class": "wx-tip", hidden: "" }, box);
    var empty = make("div", { "class": "wx-empty", hidden: "" }, box);
    function hover(event, ms, points) {
      var i = index(ms), s = D.series.stations[station];
      tip.textContent = "";
      make("div", {}, tip, when(taken(i)));
      keys.forEach(function (k) {
        var line = make("div", {}, tip);
        make("strong", {}, line, reading(k, s[k][i]) + " ");
        line.appendChild(document.createTextNode(MEASURES[k].name + ": " + MEASURES[k].what));
      });
      tip.hidden = false;
      var at = g.toDomXCoord(ms), room = box.clientWidth - tip.offsetWidth;
      tip.style.left = Math.max(0, Math.min(at > box.clientWidth / 2 ? at - tip.offsetWidth - 14 : at + 14, room)) + "px";
    }
    var options = {
      labels: ["Time", MEASURES[keys[0]].name, MEASURES[keys[1]].name], labelsUTC: true,
      legend: "never", showLabelsOnHighlight: false, connectSeparatedPoints: false, includeZero: true,
      ylabel: MEASURES[keys[0]].unit, yLabelWidth: 16, axisLabelFontSize: 13, dateWindow: range.slice(),
      // no drag on the chart itself, so that a finger can scroll the page past it
      interactionModel: {}, highlightCallback: hover,
      unhighlightCallback: function () { tip.hidden = true; },
      underlayCallback: shadeGaps(keys), showRangeSelector: slider, rangeSelectorHeight: 40,
      drawCallback: function (graph, initial) { if (!initial) moved(graph); }
    };
    options.series = {};
    options.series[options.labels[1]] = { strokeWidth: 2 };
    options.series[options.labels[2]] = { strokeWidth: 1.2, strokePattern: [5, 3] };
    var g = new Dygraph(inner, rows(keys), Object.assign(options, colours()));
    charts[id] = { graph: g, keys: keys, box: box, empty: empty };
  }

  function colours() {
    return {
      colors: [colour("one"), colour("two")], axisLabelColor: colour("ink"), axisLineColor: colour("line"),
      gridLineColor: colour("line"), rangeSelectorPlotStrokeColor: colour("one"), rangeSelectorPlotFillColor: colour("gap")
    };
  }

  // The range slider moved one chart: the other one and the text follow.
  function moved(graph) {
    if (syncing) return;
    var now = graph.xAxisRange();
    if (Math.abs(now[0] - range[0]) < 1 && Math.abs(now[1] - range[1]) < 1) return;
    range = now.slice();
    showRange(graph);
  }

  function showRange(from) {
    syncing = true;
    Object.keys(charts).forEach(function (id) {
      if (charts[id].graph !== from) charts[id].graph.updateOptions({ dateWindow: range.slice() });
    });
    syncing = false;
    describeRange();
  }

  function setRange(a, b) {
    var width = Math.min(b - a, last - first);
    b = Math.min(Math.max(b, first + width), last);
    range = [b - width, b];
    showRange(null);
  }

  function describeRange() {
    var s = D.series.stations[station], me = info(station);
    var from = Math.max(Math.ceil((range[0] - first) / HOUR - 1e-6), 0);
    var to = Math.min(Math.floor((range[1] - first) / HOUR + 1e-6), D.series.n - 1);
    var dates = day(range[0]) + " to " + day(range[1]);
    el("wx-window").textContent = "Showing " + dates + ". " + (hasLibrary() ?
      "Move the ends of the strip under the wind chart to change the dates, or use the buttons." : "Use the buttons to change the dates.");
    el("wx-summary-caption").textContent = station + ", " + dates;
    var body = el("wx-summary"), sums = {};
    body.textContent = "";
    Object.keys(MEASURES).forEach(function (k) {
      var x = sums[k] = M.summary(s[k], from, to), row = make("tr", {}, body);
      make("th", { scope: "row" }, row, MEASURES[k].name);
      make("td", {}, row, x.read ? reading(k, x.latest) + ", " + when(taken(x.latestAt)) : "none");
      make("td", {}, row, x.read ? reading(k, x.highest) + ", " + when(taken(x.highestAt)) : "none");
      make("td", {}, row, M.count(x.read) + " of " + M.count(x.hours) + " (" + Math.floor(100 * x.read / x.hours) + "%)");
    });
    Object.keys(charts).forEach(function (id) {
      var c = charts[id], a = sums[c.keys[0]], b = sums[c.keys[1]], none = a.read + b.read === 0;
      c.empty.hidden = !none;
      c.empty.textContent = none ? "No readings from " + station + " in these dates" : "";
      c.box.setAttribute("aria-label", none ? "Empty chart: " + station + " has no readings from " + dates + "."
        : "Line chart for " + station + ", " + dates + ". " + c.keys.map(function (k) {
          var x = sums[k];
          return MEASURES[k].name + (x.read ? ": highest " + reading(k, x.highest) + " on " + day(first + x.highestAt * HOUR) +
            ", readings in " + M.count(x.read) + " of " + M.count(x.hours) + " hours" : ": no readings");
        }).join(". ") + ". The table below the charts gives the same values.");
    });
    all(".wx-button[data-days], .wx-button[data-months]").forEach(function (b) {
      var start = b.dataset.days ? Math.max(last - b.dataset.days * 24 * HOUR, first) : monthsBefore(last, Number(b.dataset.months));
      b.setAttribute("aria-pressed", String(Math.abs(range[1] - last) < HOUR && Math.abs(range[0] - start) < HOUR));
    });
    all(".wx-button[data-shift]").forEach(function (b) {
      b.disabled = Number(b.dataset.shift) < 0 ? range[0] - first < 1 : last - range[1] < 1;
    });
    el("wx-last").hidden = me.last === null || me.last * 1000 < first || last - me.last * 1000 < 48 * HOUR;
  }

  function choose(id) {
    station = id;
    var me = info(id), end = me.last === null ? null : me.last * 1000;
    all("input[name=wx-station]").forEach(function (r) { r.checked = r.value === id; });
    all(".wx-buoy").forEach(function (b) { b.classList.toggle("wx-chosen", b.dataset.station === id); });
    el("wx-check-station").value = id;
    var left = [
      [me.hmax_left_out, "highest-wave reading", "highest-wave readings"], [me.hs_left_out, "Hs reading", "Hs readings"]
    ].filter(function (x) { return x[0] > 0; }).map(function (x) { return hours(x[0], x[1], x[2]); });
    var total = me.hmax_left_out + me.hs_left_out;
    say("wx-about", id + ", " + me.area.charAt(0).toLowerCase() + me.area.slice(1) + ". " +
      (end === null ? "No readings in the data." : (last - end < 48 * HOUR ? "Last reading: " : "This buoy is silent. Its last reading was on ") + when(end) + ".") +
      (total ? " In the last " + D.settings.history_days + " days " + left.join(" and ") + (total === 1 ? " is" : " are") + " left out as suspected sensor faults." : ""));
    ["waves", "winds"].forEach(function (x) {
      el("wx-" + x + "-caption").textContent = (x === "waves" ? "Waves" : "Wind") + " at " + id +
        ", one reading an hour. A line stops where there is no reading; a grey band marks two or more hours in a row without one" +
        (x === "waves" ? ", or left out as suspected sensor faults." : ".");
    });
    Object.keys(charts).forEach(function (c) {
      charts[c].graph.updateOptions({ file: rows(charts[c].keys), dateWindow: range.slice() });
    });
    describeRange();
    drawCheck(id);
  }

  // ---- 3. the model against the buoys ----

  function drawCheck(id) {
    var box = el("wx-check"), middle = 100 * D.settings.coverage, tail = (100 - middle) / 2;
    var bars = [{ title: "If the model were right", parts: [tail, middle, tail] }], words = [];
    ["older", "newer"].forEach(function (type) {
      var row = D.check.filter(function (r) { return r.station_id === id && r.record_type === type; })[0];
      var title = "Measured, " + type + " type of record";
      if (!row) bars.push({ title: title, none: "No hours of this type." });
      else if (row.within_pct === null) bars.push({ title: title, none: "Only " + hours(row.n, "hour", "hours") + ": too few to say." });
      else {
        bars.push({ title: title + " (" + M.count(row.n) + " hours)", parts: [row.below_pct, row.within_pct, row.above_pct] });
        var up = row.above_pct - tail, down = row.below_pct - tail;
        words.push("In the " + type + " type the highest wave was inside the range in " + row.within_pct.toFixed(0) +
          "% of the hours" + (Math.abs(up - down) < 2 ? ", and as often higher as lower."
            : up > down ? ", and more often higher than lower: the model expects lower waves than were measured."
              : ", and more often lower than higher: the model expects higher waves than were measured."));
      }
    });
    box.textContent = "";
    var alt = bars.map(function (b) {
      var node = make("div", { "class": "wx-bar" }, box);
      make("div", { "class": "wx-bar-title" }, node, b.title);
      if (b.none) { make("div", {}, node, b.none); return b.title + ": " + b.none; }
      var track = make("div", { "class": "wx-bar-track" }, node);
      ["one", "mid", "two"].forEach(function (c, i) { make("span", { "class": "wx-" + c, style: "width:" + b.parts[i] + "%" }, track); });
      var text = b.parts[0].toFixed(0) + "% lower, " + b.parts[1].toFixed(0) + "% inside, " + b.parts[2].toFixed(0) + "% higher";
      make("div", { "class": "wx-bar-numbers" }, node, text);
      return b.title + ": " + text;
    });
    box.setAttribute("aria-label", "Three bars. " + alt.join(". ") + ".");
    say("wx-check-text", words.join(" "));
  }

  // ---- start ----

  function start() {
    D = JSON.parse(el("wx-data").textContent);
    first = D.series.start * 1000;
    last = first + (D.series.n - 1) * HOUR;
    range = [Math.max(monthsBefore(last, D.settings.default_months), first), last];

    ["wx-hs", "wx-tz", "wx-dur", "wx-h"].forEach(function (id) { el(id).addEventListener("input", calculate); });
    calculate();

    station = all("input[name=wx-station]").filter(function (r) { return r.checked; })[0].value;
    D.stations.forEach(function (s) {
      var mark = all(".wx-buoy").filter(function (b) { return b.dataset.station === s.id; })[0];
      mark.classList.toggle("wx-silent", s.last === null || last - s.last * 1000 > 48 * HOUR);
      mark.addEventListener("click", function () { choose(s.id); });
    });
    all("input[name=wx-station]").forEach(function (r) { r.addEventListener("change", function () { choose(r.value); }); });
    chart("wx-waves", ["hs", "hmax"], false);
    chart("wx-winds", ["wind", "gust"], true);
    choose(station);

    all(".wx-button[data-days]").forEach(function (b) {
      b.addEventListener("click", function () { setRange(last - b.dataset.days * 24 * HOUR, last); });
    });
    all(".wx-button[data-months]").forEach(function (b) {
      b.addEventListener("click", function () { setRange(monthsBefore(last, Number(b.dataset.months)), last); });
    });
    all(".wx-button[data-shift]").forEach(function (b) {
      b.addEventListener("click", function () {
        var by = Number(b.dataset.shift) * (range[1] - range[0]);
        setRange(range[0] + by, range[1] + by);
      });
    });
    el("wx-last").addEventListener("click", function () {
      var end = info(station).last * 1000;
      setRange(end - (range[1] - range[0]), end);
    });
    el("wx-check-station").addEventListener("change", function () {
      if (this.value === "All") drawCheck("All");
      else choose(this.value);
    });

    var width = window.innerWidth;
    window.addEventListener("resize", function () {
      if (window.innerWidth !== width) { width = window.innerWidth; drawCurve(sea()); }
    });
    new MutationObserver(function () {
      Object.keys(charts).forEach(function (c) { charts[c].graph.updateOptions(colours()); });
    }).observe(document.body, { attributes: true, attributeFilter: ["class"] });
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
})();
