// A small stand-in for a browser document, enough to run inst/explorer/explorer.js
// in a bare JavaScript engine. Used by run_explorer_app(); expects IDS (ids on the
// page), LIBRARY (true or false: is the chart library there?) and D (the data).
var fake = (function () {
  function Node(id) {
    this.id = id; this.children = []; this.attributes = {}; this.listeners = {};
    this.style = {}; this.dataset = {}; this.hidden = false; this.own = "";
    this.clientWidth = 800; this.offsetWidth = 100;
    this.classList = { toggle: function () {}, contains: function () { return false; } };
  }
  Node.prototype.setAttribute = function (k, v) { this.attributes[k] = String(v); if (k === "hidden") this.hidden = true; };
  Node.prototype.appendChild = function (x) { this.children.push(x); return x; };
  Node.prototype.addEventListener = function (type, f) { this.listeners[type] = f; };
  Object.defineProperty(Node.prototype, "textContent", {
    get: function () {
      return this.own + this.children.filter(function (c) { return !c.hidden; }).map(function (c) { return c.textContent; }).join(" ");
    },
    set: function (v) { this.own = String(v); this.children = []; }
  });

  var nodes = {};
  IDS.forEach(function (id) { nodes[id] = new Node(id); });
  nodes["wx-data"].textContent = JSON.stringify(D);
  var s = D.sliders, start = { "wx-hs": s.hs.value, "wx-tz": s.tz.value, "wx-h": s.height.value, "wx-dur": D.default_duration };
  Object.keys(start).forEach(function (id) { nodes[id].value = String(start[id]); });
  var radios = D.stations.map(function (x) { var n = new Node(""); n.value = x.id; n.checked = x.id === "M3"; return n; });
  var marks = D.stations.map(function (x) { var n = new Node(""); n.dataset = { station: x.id }; return n; });
  var days = new Node(""), months = new Node(""), shift = new Node("");
  days.dataset = { days: "7" }; months.dataset = { months: "1" }; shift.dataset = { shift: "-0.5" };
  function pick(selector) {
    if (selector === "input[name=wx-station]") return radios;
    if (selector === ".wx-buoy") return marks;
    if (selector === ".wx-button[data-days]") return [days];
    if (selector === ".wx-button[data-months]") return [months];
    if (selector === ".wx-button[data-shift]") return [shift];
    if (selector === ".wx-button[data-days], .wx-button[data-months]") return [days, months];
    throw new Error("the stand-in document does not know " + selector);
  }
  var out = {
    chartsMade: 0,
    texts: function () { var o = {}; IDS.forEach(function (id) { o[id] = nodes[id].textContent; }); return o; },
    labels: function () { var o = {}; IDS.forEach(function (id) { o[id] = nodes[id].attributes["aria-label"] || ""; }); return o; },
    pick: function (id) { radios.forEach(function (r) { if (r.value === id) r.listeners.change(); }); },
    press: function () { days.listeners.click(); }
  };
  var g = globalThis;
  g.window = { innerWidth: 800, addEventListener: function () {} };
  g.document = {
    readyState: "complete", body: new Node("body"),
    getElementById: function (id) { return nodes[id] || null; },
    createElement: function () { return new Node(""); }, createElementNS: function () { return new Node(""); },
    createTextNode: function (t) { return { textContent: t, hidden: false }; },
    querySelectorAll: pick
  };
  g.getComputedStyle = function () { return { getPropertyValue: function () { return "black"; } }; };
  g.setTimeout = function () { return 0; };
  g.clearTimeout = function () {};
  g.MutationObserver = function () { this.observe = function () {}; };
  if (LIBRARY) {
    g.Dygraph = function (box, rows, options) {
      out.chartsMade++;
      this.range = options.dateWindow;
      this.updateOptions = function (o) { if (o.dateWindow) this.range = o.dateWindow; };
      this.xAxisRange = function () { return this.range; };
    };
  }
  return out;
})();
