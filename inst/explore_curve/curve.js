/* ============================================================================
   Pure logic of the interactive specification curve written by
   explore_curve() (R/explore_curve.R).

   No DOM in here, so that the same file runs in the browser (as the global
   SpecrCurve) and in node (as a CommonJS module, for the tests in
   tests/testthat/js/).

   A specification is one row of the data that explore_curve() embeds:
     { c: [option index per choice], est, lo, hi, p, n, f }
   where lo/hi (confidence interval), p, n and f (formula) may be null.
   A choice ("group") is { key, title, options: [...], labels: [...] }.
   A selection ("active") lists, per choice, the indices of the options that
   are switched on, in ascending order: [[0, 1], [2], ...].

   Adapted from the explainer "Build a specification curve" of the specr
   workshop (MIT licence, Philipp K. Masur).
   ========================================================================= */
(function (root, factory) {
  "use strict";
  if (typeof module === "object" && module.exports) module.exports = factory();
  else root.SpecrCurve = factory();
})(typeof self !== "undefined" ? self : this, function () {
  "use strict";

  function isNum(v) { return typeof v === "number" && isFinite(v); }

  /* Specifications whose option is switched on in every choice. */
  function filterSpecs(specs, active) {
    return specs.filter(function (s) {
      for (var g = 0; g < active.length; g++) {
        if (active[g].indexOf(s.c[g]) === -1) return false;
      }
      return true;
    });
  }

  /* Ascending (or, with desc, descending) by estimate, as in specr's curve.
     Ties keep their input order. Returns a new array. */
  function sortSpecs(specs, desc) {
    var sign = desc ? -1 : 1;
    return specs
      .map(function (s, i) { return { s: s, i: i }; })
      .sort(function (a, b) { return sign * (a.s.est - b.s.est) || a.i - b.i; })
      .map(function (d) { return d.s; });
  }

  /* Median of an array of numbers; null for an empty array. */
  function median(values) {
    if (!values.length) return null;
    var v = values.slice().sort(function (a, b) { return a - b; });
    var mid = Math.floor(v.length / 2);
    return v.length % 2 ? v[mid] : (v[mid - 1] + v[mid]) / 2;
  }

  /* "neg", "ns" or "pos": the three colours of a specr curve. As in plot()
     for specr objects: "pos" if the whole confidence interval lies above the
     null value, "neg" if it lies below, "ns" otherwise (also when there is no
     interval). */
  function classify(spec, nullValue) {
    var nv = isNum(nullValue) ? nullValue : 0;
    if (isNum(spec.lo) && spec.lo > nv) return "pos";
    if (isNum(spec.hi) && spec.hi < nv) return "neg";
    return "ns";
  }

  /* Counts and shares for the summary strip. With no specification the median
     is null and all shares are 0, never NaN. */
  function summarize(specs, nullValue) {
    var count = { neg: 0, ns: 0, pos: 0 };
    specs.forEach(function (s) { count[classify(s, nullValue)] += 1; });
    var n = specs.length;
    var share = function (k) { return n ? k / n : 0; };
    return {
      n: n,
      median: median(specs.map(function (s) { return s.est; })),
      neg: count.neg, ns: count.ns, pos: count.pos,
      shareNeg: share(count.neg), shareNs: share(count.ns), sharePos: share(count.pos)
    };
  }

  /* Every option of every choice switched on. */
  function allActive(groups) {
    return groups.map(function (g) {
      return g.options.map(function (_, i) { return i; });
    });
  }

  function copyActive(active) {
    return active.map(function (a) { return a.slice(); });
  }

  /* Switch option `oi` of choice `gi` on or off. The last option of a choice
     cannot be switched off; the selection then comes back unchanged (the same
     object). The input is never changed. */
  function toggleOption(active, gi, oi) {
    var cur = active[gi];
    var on = cur.indexOf(oi) !== -1;
    if (on && cur.length === 1) return active;
    var out = copyActive(active);
    if (on) out[gi] = cur.filter(function (o) { return o !== oi; });
    else out[gi] = cur.concat([oi]).sort(function (a, b) { return a - b; });
    return out;
  }

  /* Only option `oi` of choice `gi` on; the other choices stay as they are. */
  function onlyOption(active, gi, oi) {
    var out = copyActive(active);
    out[gi] = [oi];
    return out;
  }

  /* Case, spaces and "+" are ignored, so that "?controls=c1+c2" (where "+" is
     a space) finds the option "c1 + c2". */
  function squash(v) { return String(v).toLowerCase().replace(/[\s+]/g, ""); }

  /* Selection described by the address, e.g. "?x=x1,x2&controls=c1".
     A parameter is named by the key of a choice; values are comma separated
     options (case, spaces and "+" are ignored). Unknown values are ignored, and a
     choice left without a valid option keeps all of its options. */
  function stateFromQuery(query, groups) {
    var params = {};
    String(query || "").replace(/^\?/, "").split("&").forEach(function (part) {
      if (!part) return;
      var eq = part.indexOf("=");
      var key = eq === -1 ? part : part.slice(0, eq);
      var val = eq === -1 ? "" : part.slice(eq + 1);
      try {
        key = decodeURIComponent(key);
        val = decodeURIComponent(val.replace(/\+/g, " "));
      } catch (e) { /* keep raw */ }
      params[key] = val;
    });
    var state = allActive(groups);
    groups.forEach(function (g, gi) {
      if (!Object.prototype.hasOwnProperty.call(params, g.key)) return;
      var wanted = params[g.key].split(",").map(squash);
      var picked = [];
      g.options.forEach(function (o, oi) {
        if (wanted.indexOf(squash(o)) !== -1) picked.push(oi);
      });
      if (picked.length) state[gi] = picked;
    });
    return state;
  }

  /* A "nice" step (1, 2 or 5 times a power of ten) that divides `span` into
     about `target` intervals. */
  function niceStep(span, target) {
    if (!(span > 0)) return 1;
    var raw = span / (target || 5);
    var mag = Math.pow(10, Math.floor(Math.log10(raw)));
    var f = raw / mag;
    var nice = f <= 1 ? 1 : f <= 2 ? 2 : f <= 5 ? 5 : 10;
    return nice * mag;
  }

  /* A fixed y range for the curve that covers every estimate and confidence
     interval and the null value, widened to multiples of a nice step, so that
     the axis does not move when the selection changes.
     Returns { lo, hi, step }. */
  function yDomain(specs, nullValue, target) {
    var nv = isNum(nullValue) ? nullValue : 0;
    var lo = nv, hi = nv;
    specs.forEach(function (s) {
      [s.est, s.lo, s.hi].forEach(function (v) {
        if (!isNum(v)) return;
        if (v < lo) lo = v;
        if (v > hi) hi = v;
      });
    });
    if (lo === hi) { lo -= 1; hi += 1; }
    var step = niceStep(hi - lo, target || 5);
    var k = 1e-9;
    return { lo: Math.floor(lo / step + k) * step, hi: Math.ceil(hi / step - k) * step, step: step };
  }

  /* Number of decimals needed to show multiples of `step` exactly. */
  function stepDigits(step) {
    if (!(step > 0) || step >= 1) return 0;
    return Math.min(10, Math.max(0, Math.ceil(-Math.log10(step) - 1e-9)));
  }

  /* Display helpers. A missing value is shown as an en dash, never as NaN. */
  var MISSING = "–";
  function fmtNumber(v, digits) {
    if (!isNum(v)) return MISSING;
    var s = v.toFixed(digits);
    if (parseFloat(s) === 0) s = (0).toFixed(digits);   // no "-0.000"
    return s.replace("-", "−");
  }
  function fmtShare(v) {
    if (!isNum(v)) return MISSING;
    return Math.round(v * 100) + "%";
  }
  function fmtP(p) {
    if (!isNum(p)) return MISSING;
    if (p < 0.001) return "< .001";
    return p.toFixed(3).replace(/^0/, "");
  }

  return {
    filterSpecs: filterSpecs, sortSpecs: sortSpecs, median: median,
    classify: classify, summarize: summarize,
    allActive: allActive, toggleOption: toggleOption, onlyOption: onlyOption,
    stateFromQuery: stateFromQuery,
    niceStep: niceStep, yDomain: yDomain, stepDigits: stepDigits,
    fmtNumber: fmtNumber, fmtShare: fmtShare, fmtP: fmtP
  };
});
