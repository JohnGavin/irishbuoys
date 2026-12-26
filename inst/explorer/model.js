// The highest wave of a steady sea, for the page "Explore the waves".
//
// The same distribution as p_hmax_exceedance() in R/storm_alert.R. Its
// parameters are not written here: they arrive with the page's data (`m`).
// tests/testthat/test-wave-explorer-page.R runs this file against that function.
// Nothing here touches the page, so it runs in any JavaScript engine.
var WaveModel = (function () {
  "use strict";

  // Chance that at least one wave is higher than h (m) in `dur` seconds of a sea
  // with significant wave height hs (m) and mean period tz (s).
  function pHigher(h, hs, tz, dur, m) {
    var waves = dur / tz;
    var logOne = -Math.pow(Math.max(h, 0) / (m.alpha * hs), m.beta);
    var one = Math.exp(logOne); // chance for a single wave
    if (one === 0) return Math.exp(Math.log(waves) + logOne);
    return -Math.expm1(waves * Math.log1p(-one));
  }

  // The peak of the distribution of the highest wave (see ?most_likely_hmax).
  function mostLikely(hs, tz, dur, m) {
    var waves = dur / tz, low = 0, high = 50;
    if (!(waves > 1)) return null;
    for (var i = 0; i < 60; i++) {
      var x = (low + high) / 2;
      if ((waves - 1) * x / Math.expm1(x) - x + (m.beta - 1) / m.beta > 0) low = x;
      else high = x;
    }
    return m.alpha * hs * Math.pow(low, 1 / m.beta);
  }

  // Half of the time the highest wave is higher than this, half of the time lower.
  function middle(hs, tz, dur, m) {
    var x = -Math.log(-Math.expm1(Math.log(0.5) * tz / dur));
    return m.alpha * hs * Math.pow(x, 1 / m.beta);
  }

  // ---- words ----

  function count(x) {
    return String(Math.round(x)).replace(/\B(?=(\d{3})+$)/g, ",");
  }

  function chance(p) {
    var pct = 100 * p;
    if (pct < 0.01) return "less than 0.01%";
    if (pct > 99.9) return "more than 99.9%";
    if (pct < 1) return pct.toFixed(2) + "%";
    if (pct < 10 || pct > 99) return pct.toFixed(1) + "%";
    return pct.toFixed(0) + "%";
  }

  // "about 1 in 40", to two figures; nothing from 10% up, where whole numbers are
  // too coarse (40% is not "1 in 3") and the percentage is clear by itself.
  function oneIn(p) {
    if (!(p > 1e-9) || p >= 0.1) return "";
    return "about 1 in " + count(Number((1 / p).toPrecision(2)));
  }

  function duration(s) {
    var min = s / 60, h = Math.floor(min / 60), rest = min - 60 * h;
    var hours = h === 0 ? "" : h + (h === 1 ? " hour" : " hours");
    var minutes = rest === 0 ? "" : rest + " minutes";
    return hours + (hours && minutes ? " " : "") + minutes;
  }

  function describe(sea, m) {
    var likely = mostLikely(sea.hs, sea.tz, sea.dur, m);
    // the chance belongs to the height as shown, or it contradicts the next sentence
    var shown = Number(likely.toFixed(1));
    var limit = m.rogue_ratio * sea.hs;
    var rogue = pHigher(limit, sea.hs, sea.tz, sea.dur, m);
    var picked = pHigher(sea.h, sea.hs, sea.tz, sea.dur, m);
    function odds(p) {
      var words = oneIn(p);
      return chance(p) + (words ? " (" + words + ")" : "");
    }
    return "In this sea about " + count(sea.dur / sea.tz) + " waves pass in " + duration(sea.dur) +
      ". The highest of them is most likely about " + likely.toFixed(1) + " m, " +
      (likely / sea.hs).toFixed(1) + " times Hs. That is not a ceiling: the chance of a higher one is " +
      chance(pHigher(shown, sea.hs, sea.tz, sea.dur, m)) + ". The chance that at least one wave is higher than " +
      sea.h.toFixed(1) + " m is " + odds(picked) + ". The chance of a rogue wave, one higher than " +
      limit.toFixed(1) + " m (" + m.rogue_ratio + " times Hs), is " + odds(rogue) + ".";
  }

  // Has any buoy recorded this height with this period?
  function seaNote(hs, tz, recorded) {
    var row = null;
    recorded.forEach(function (r) { if (Math.abs(r.hs - hs) < 1e-9) row = r; });
    if (row === null || row.n === 0) {
      return "The buoys have never recorded an Hs near " + hs.toFixed(1) + " m, so this is arithmetic only.";
    }
    var range = row.min === row.max ? row.min.toFixed(1) + " s"
      : row.min.toFixed(1) + " to " + row.max.toFixed(1) + " s";
    // both sliders move in the same steps: half a step outside counts as recorded
    var half = recorded.length > 1 ? (recorded[1].hs - recorded[0].hs) / 2 : 0;
    var inside = tz >= row.min - half && tz <= row.max + half;
    if (inside) return "With an Hs near " + hs.toFixed(1) + " m the buoys have recorded mean periods of " + range + ".";
    return "The buoys have never recorded this combination: with an Hs near " + hs.toFixed(1) +
      " m the mean period was " + range + ". Real seas may not look like this.";
  }

  // Hours from index `from` to `to`: how many were read, the highest and the last.
  function summary(values, from, to) {
    var out = { hours: 0, read: 0, highest: null, highestAt: null, latest: null, latestAt: null };
    for (var i = Math.max(from, 0); i <= Math.min(to, values.length - 1); i++) {
      out.hours++;
      if (values[i] === null) continue;
      out.read++;
      if (out.highest === null || values[i] > out.highest) { out.highest = values[i]; out.highestAt = i; }
      out.latest = values[i];
      out.latestAt = i;
    }
    return out;
  }

  return {
    pHigher: pHigher, mostLikely: mostLikely, middle: middle, count: count, chance: chance,
    oneIn: oneIn, duration: duration, describe: describe, seaNote: seaNote, summary: summary
  };
})();
