// Exercise the same calculator as the interactive reference and offline site.
const assert = require("node:assert/strict");
const {calculate} = require("../../pkgdown/extra.js");
for (const [y, p] of [
  [[0,0,1,1], [50,50,50,50]],
  [[0,1,0,0,1], [5,15,15,30,50]],
  [[0,1,0,1,0,1], [20,20,50,50,80,80]],
  [[0,1], [10,90]],
  [[0,1], [90,10]],
  [[1,1], [10,90]]
]) {
  const r = calculate("gini", {y, p});
  const reversed = calculate("gini", {y: [...y].reverse(), p: [...p].reverse()});
  assert.deepEqual(r.gain, reversed.gain);
  assert.equal(r.gain.length, new Set(p).size + 1);
  assert.equal(r.value, reversed.value);
  console.log(JSON.stringify({y, p, value: r.value}));
}
