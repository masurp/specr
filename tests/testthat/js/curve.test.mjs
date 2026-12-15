// Tests for inst/explore_curve/curve.js, the pure logic of the page written by
// explore_curve(). Run by tests/testthat/test-explore_curve.R (which passes the
// path of curve.js in SPECR_CURVE_JS), or from the package root with
//   node --test tests/testthat/js/curve.test.mjs
//
// Expected values are derived by hand from the small fixture below (the
// derivation is in the comment of each test), never from the code under test.
// Adapted from the tests of the explainer "Build a specification curve" of
// the specr workshop.

import { test } from "node:test";
import assert from "node:assert/strict";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";

const require = createRequire(import.meta.url);
const C = require(process.env.SPECR_CURVE_JS ||
  fileURLToPath(new URL("../../../inst/explore_curve/curve.js", import.meta.url)));

// Choices: x = [a, b], y = [u, v], controls = [none, age], subsets = [all, male]
const GROUPS = [
  { key: "x", options: ["a", "b"] },
  { key: "y", options: ["u", "v"] },
  { key: "controls", options: ["none", "age"] },
  { key: "subsets", options: ["all", "male"] }
];
// Six made-up specifications (c = option index per choice).
//      x  y  controls subsets  est    CI              class at null 0 (by hand)
//  A   a  u  none     all      0.30  [ 0.20, 0.40]   pos
//  B   a  v  none     all     -0.20  [-0.30,-0.10]   neg
//  C   b  u  age      all      0.10  [ 0.00, 0.20]   ns  (lower bound exactly 0)
//  D   b  v  age      male     0     [-0.10, 0.10]   ns
//  E   a  u  age      male    -0.05  [-0.15, 0.00]   ns  (upper bound exactly 0)
//  F   b  u  none     male     0.20  [ 0.001, 0.40]  pos (lower bound just above 0)
const mk = (id, c, est, lo, hi) => ({ id, c, est, lo, hi, p: 0.5, n: 100 });
const A = mk("A", [0, 0, 0, 0], 0.30, 0.20, 0.40);
const B = mk("B", [0, 1, 0, 0], -0.20, -0.30, -0.10);
const Cc = mk("C", [1, 0, 1, 0], 0.10, 0.00, 0.20);
const D = mk("D", [1, 1, 1, 1], 0, -0.10, 0.10);
const E = mk("E", [0, 0, 1, 1], -0.05, -0.15, 0.00);
const F = mk("F", [1, 0, 0, 1], 0.20, 0.001, 0.40);
const FIX = [A, B, Cc, D, E, F];
const ALL = [[0, 1], [0, 1], [0, 1], [0, 1]];
const ids = (specs) => specs.map((s) => s.id);
const near = (a, b, tol = 1e-9) => Math.abs(a - b) < tol;   // binary floating point only

test("filter: all options on keeps all six specifications", () => {
  // Source: every row uses only listed options; counted by hand: 6.
  assert.deepEqual(C.allActive(GROUPS), ALL);
  assert.deepEqual(ids(C.filterSpecs(FIX, ALL)), ["A", "B", "C", "D", "E", "F"]);
});

test("filter: switching off one option removes exactly the rows that use it", () => {
  // Source: hand count from the fixture table. Rows with x = b are C, D, F,
  // so A, B, E remain. Rows with subsets = male are D, E, F, so A, B, C remain.
  assert.deepEqual(ids(C.filterSpecs(FIX, [[0], [0, 1], [0, 1], [0, 1]])), ["A", "B", "E"]);
  assert.deepEqual(ids(C.filterSpecs(FIX, [[0, 1], [0, 1], [0, 1], [0]])), ["A", "B", "C"]);
});

test("filter: restrictions on several choices combine with AND", () => {
  // Source: hand count. x = a gives A, B, E; of these y = u holds for A and E.
  assert.deepEqual(ids(C.filterSpecs(FIX, [[0], [0], [0, 1], [0, 1]])), ["A", "E"]);
  // x = a, y = v, controls = age: no row of the table has all three.
  assert.deepEqual(C.filterSpecs(FIX, [[0], [1], [1], [0, 1]]), []);
});

test("filter: without any choice, every specification is shown", () => {
  // Source: specification (results whose choices all have a single option).
  const bare = [{ id: "P", c: [], est: 1 }, { id: "Q", c: [], est: 2 }];
  assert.deepEqual(ids(C.filterSpecs(bare, [])), ["P", "Q"]);
});

test("sort: ascending (or descending) by estimate, input left untouched", () => {
  // Source: estimates ordered by hand: -0.20 (B), -0.05 (E), 0 (D), 0.10 (C), 0.20 (F), 0.30 (A).
  assert.deepEqual(ids(C.sortSpecs(FIX)), ["B", "E", "D", "C", "F", "A"]);
  assert.deepEqual(ids(C.sortSpecs(FIX, true)), ["A", "F", "C", "D", "E", "B"]);
  assert.deepEqual(ids(FIX), ["A", "B", "C", "D", "E", "F"]);
});

test("sort: equal estimates keep their input order, in both directions", () => {
  // Source: property of a stable sort; T1 and T2 tie at 0.1 and T1 comes first in the input.
  const t = [mk("T1", [], 0.1), mk("Z", [], -1), mk("T2", [], 0.1)];
  assert.deepEqual(ids(C.sortSpecs(t)), ["Z", "T1", "T2"]);
  assert.deepEqual(ids(C.sortSpecs(t, true)), ["T1", "T2", "Z"]);
});

test("median: odd and even counts, unsorted input, numeric order", () => {
  // Source: hand calculation.
  assert.equal(C.median([5, 1, 3]), 3);            // sorted 1 3 5, middle value
  assert.equal(C.median([4, 1, 3, 2]), 2.5);       // sorted 1 2 3 4, (2 + 3) / 2
  assert.equal(C.median([10, 9, 100]), 10);        // numeric order 9 10 100 (as text it would be 10 100 9)
  assert.equal(C.median([7]), 7);
  assert.equal(C.median([]), null);
});

test("classify: confidence interval against the null value, including the boundaries", () => {
  // Source: the rule of plot() for specr objects (format_results()):
  // blue if conf.low > null, red if conf.high < null, grey otherwise (strict).
  assert.equal(C.classify(A, 0), "pos");
  assert.equal(C.classify(B, 0), "neg");
  assert.equal(C.classify(Cc, 0), "ns");   // lower bound exactly 0 is not above
  assert.equal(C.classify(E, 0), "ns");    // upper bound exactly 0 is not below
  assert.equal(C.classify(F, 0), "pos");   // lower bound 0.001, just above
  assert.equal(C.classify(D, 0), "ns");
  assert.equal(C.classify(A), "pos");      // null defaults to 0
});

test("classify: another null value moves the classes", () => {
  // Source: hand comparison with null = 0.15. A: 0.20 > 0.15, pos. F: CI
  // [0.001, 0.40] contains 0.15, ns. C: [0, 0.20] contains it, ns. B, D, E:
  // upper bounds -0.10, 0.10, 0.00 are all below 0.15, neg.
  assert.deepEqual(FIX.map((s) => C.classify(s, 0.15)), ["pos", "neg", "ns", "neg", "neg", "ns"]);
});

test("classify: without a confidence interval, a specification is grey", () => {
  // Source: specification (plot() colours everything grey without intervals).
  assert.equal(C.classify({ est: 5 }, 0), "ns");
  assert.equal(C.classify({ est: 5, lo: null, hi: null }, 0), "ns");
  assert.equal(C.classify({ est: -5, lo: undefined, hi: NaN }, 0), "ns");
});

test("summarize: counts, median and shares of the six specifications", () => {
  // Source: hand count from the fixture table: pos = A, F (2); neg = B (1);
  // ns = C, D, E (3). Median of -0.20 -0.05 0 0.10 0.20 0.30 is (0 + 0.10) / 2 = 0.05.
  const s = C.summarize(FIX, 0);
  assert.equal(s.n, 6);
  assert.equal(s.pos, 2); assert.equal(s.neg, 1); assert.equal(s.ns, 3);
  assert.ok(near(s.median, 0.05, 1e-12));
  assert.ok(near(s.sharePos, 2 / 6, 1e-12));
  assert.ok(near(s.shareNeg, 1 / 6, 1e-12));
  assert.ok(near(s.shareNs, 3 / 6, 1e-12));
});

test("summarize: shares sum to 1 for every non-empty subset of the fixture", () => {
  // Source: invariant (the three classes partition the specifications).
  for (let mask = 1; mask < 64; mask++) {
    const sub = FIX.filter((_, i) => mask & (1 << i));
    const s = C.summarize(sub, 0);
    assert.ok(near(s.sharePos + s.shareNeg + s.shareNs, 1, 1e-12), "mask " + mask);
    assert.equal(s.pos + s.neg + s.ns, sub.length);
  }
});

test("empty selection: defined result and nothing displayed as NaN", () => {
  // Source: specification of the edge case: n 0, no median, shares 0, a dash on screen.
  const s = C.summarize([], 0);
  assert.deepEqual(s, { n: 0, median: null, neg: 0, ns: 0, pos: 0, shareNeg: 0, shareNs: 0, sharePos: 0 });
  assert.deepEqual(C.sortSpecs([]), []);
  const shown = [C.fmtNumber(s.median, 3), C.fmtShare(s.sharePos), C.fmtNumber(NaN, 3),
                 C.fmtShare(NaN), C.fmtP(NaN), C.fmtP(null), C.fmtNumber(undefined, 2)];
  assert.deepEqual(shown, ["–", "0%", "–", "–", "–", "–", "–"]);
});

test("formatting: decimals, minus sign, percent and p value", () => {
  // Source: hand-written strings. U+2212 is the typographic minus sign.
  assert.equal(C.fmtNumber(0.0588, 3), "0.059");
  assert.equal(C.fmtNumber(-0.1088, 3), "−0.109");
  assert.equal(C.fmtNumber(-0.0001, 3), "0.000");     // no negative zero
  assert.equal(C.fmtNumber(1234.5678, 1), "1234.6");
  assert.equal(C.fmtShare(2 / 3), "67%");
  assert.equal(C.fmtP(0.0021), ".002");
  assert.equal(C.fmtP(0.001), ".001");                // exactly .001 is not "< .001"
  assert.equal(C.fmtP(0.00004), "< .001");
});

test("toggle: switches an option off and on and keeps the options ordered", () => {
  // Source: specification. Off removes the option, on puts it back in its place.
  const off = C.toggleOption(ALL, 0, 0);
  assert.deepEqual(off, [[1], [0, 1], [0, 1], [0, 1]]);
  assert.deepEqual(ALL[0], [0, 1]);                    // the input is not changed
  assert.deepEqual(C.toggleOption(off, 0, 0)[0], [0, 1]);
  const three = [[2, 0]];                              // unordered input
  assert.deepEqual(C.toggleOption([[0, 2]], 0, 1)[0], [0, 1, 2]);
  assert.deepEqual(C.toggleOption(three, 0, 1)[0], [0, 1, 2]);
});

test("toggle: the last option of a choice cannot be switched off", () => {
  // Source: rule of the page (at least one option per choice stays on); the
  // page detects the refusal by getting the same object back.
  const one = [[1], [0, 1], [0, 1], [0, 1]];
  const after = C.toggleOption(one, 0, 1);
  assert.equal(after, one);
  assert.equal(C.filterSpecs(FIX, after).length, 3);  // C, D, F still shown
});

test("only: keeps one option of one choice and leaves the others", () => {
  // Source: specification of shift-click / double-click.
  const before = [[0, 1], [1], [0, 1], [0, 1]];
  assert.deepEqual(C.onlyOption(before, 2, 1), [[0, 1], [1], [1], [0, 1]]);
  assert.deepEqual(before[2], [0, 1]);                // the input is not changed
  // x = b only: C, D, F (hand count)
  assert.deepEqual(ids(C.filterSpecs(FIX, C.onlyOption(ALL, 0, 1))), ["C", "D", "F"]);
});

const REAL = [
  { key: "x", options: ["x1", "x2"] },
  { key: "controls", options: ["no covariates", "c1", "c1 + c2"] },
  { key: "subsets", options: ["all", "male", "male & old"] }
];

test("address: options by name, case and spaces ignored, unknown values ignored", () => {
  // Source: the documented meaning of the parameters, written out by hand.
  assert.deepEqual(C.stateFromQuery("?x=x2", REAL), [[1], [0, 1, 2], [0, 1, 2]]);
  assert.deepEqual(C.stateFromQuery("?x=X1&controls=No%20Covariates,c1", REAL), [[0], [0, 1], [0, 1, 2]]);
  // "+" in an address is a space; "c1+c2" and "c1%20%2B%20c2" both mean "c1 + c2"
  assert.deepEqual(C.stateFromQuery("?controls=c1+c2", REAL)[1], [2]);
  assert.deepEqual(C.stateFromQuery("?controls=c1%20%2B%20c2", REAL)[1], [2]);
  assert.deepEqual(C.stateFromQuery("?subsets=male%20%26%20old", REAL)[2], [2]);
  // listed in the order of the options, whatever the order in the address
  assert.deepEqual(C.stateFromQuery("?x=x2,x1", REAL)[0], [0, 1]);
  // nothing valid for x: all of x stays on; other parameters are ignored
  assert.deepEqual(C.stateFromQuery("?x=nonsense&dark&hl=3", REAL), [[0, 1], [0, 1, 2], [0, 1, 2]]);
  assert.deepEqual(C.stateFromQuery("", REAL), [[0, 1], [0, 1, 2], [0, 1, 2]]);
  assert.deepEqual(C.stateFromQuery("?x=%E0%A4%A", REAL), [[0, 1], [0, 1, 2], [0, 1, 2]]);  // malformed
});

test("niceStep: 1, 2 or 5 times a power of ten", () => {
  // Source: hand calculation of span / target and rounding up to 1, 2, 5, 10.
  assert.ok(near(C.niceStep(1, 5), 0.2));       // 0.2 -> 2 * 0.1
  assert.ok(near(C.niceStep(0.37, 6), 0.1));    // 0.0617 -> 10 * 0.01
  assert.ok(near(C.niceStep(7, 5), 2));         // 1.4 -> 2
  assert.ok(near(C.niceStep(2.5, 5), 0.5));     // 0.5 exactly stays 0.5
  assert.ok(near(C.niceStep(300, 5), 100));     // 60 -> 10 * 10
  assert.equal(C.niceStep(0, 5), 1);            // degenerate span
});

test("yDomain: covers every estimate and interval and the null value", () => {
  // Source: hand calculation. Bounds -0.1088 and 0.2059: span 0.3147 / 6 =
  // 0.0525 -> step 0.1, so the axis runs from -0.2 to 0.3.
  const d1 = C.yDomain([{ est: 0, lo: -0.1088, hi: 0.03 }, { est: 0.1, lo: 0.01, hi: 0.2059 }], 0, 6);
  assert.ok(near(d1.lo, -0.2) && near(d1.hi, 0.3) && near(d1.step, 0.1), JSON.stringify(d1));
  // all positive: starts at the null value 0; 0.31 / 5 = 0.062 -> 0.1, up to 0.4
  const d2 = C.yDomain([{ est: 0.2, lo: 0.12, hi: 0.31 }], 0, 5);
  assert.ok(near(d2.lo, 0) && near(d2.hi, 0.4), JSON.stringify(d2));
  // the null value 1 lies above all estimates: 0.2 .. 1, 0.8 / 5 = 0.16 -> 0.2
  const d3 = C.yDomain([{ est: 0.3, lo: 0.2, hi: 0.4 }], 1, 5);
  assert.ok(near(d3.lo, 0.2) && near(d3.hi, 1), JSON.stringify(d3));
  // without intervals, the estimates count: -3 .. 0, 3 / 5 = 0.6 -> 1
  const d4 = C.yDomain([{ est: -3 }, { est: -1, lo: null, hi: null }], 0, 5);
  assert.ok(near(d4.lo, -3) && near(d4.hi, 0), JSON.stringify(d4));
  // everything at the null value: widened by 1 to either side, 2 / 5 = 0.4 -> 0.5
  const d5 = C.yDomain([{ est: 2 }], 2, 5);
  assert.ok(near(d5.lo, 1) && near(d5.hi, 3), JSON.stringify(d5));
});

test("stepDigits: decimals needed for the tick labels", () => {
  // Source: hand count of decimals of each step.
  assert.equal(C.stepDigits(0.1), 1);
  assert.equal(C.stepDigits(0.05), 2);
  assert.equal(C.stepDigits(0.002), 3);
  assert.equal(C.stepDigits(1), 0);
  assert.equal(C.stepDigits(20), 0);
});
