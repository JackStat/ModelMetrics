// Read the knitted M3 widget payload from standard input.
const assert = require("node:assert/strict");
const { forecastComparison } = require("../../pkgdown/extra.js");
const data = JSON.parse(require("node:fs").readFileSync(0, "utf8"));
const wins = { Naive2: 0, Theta: 0, Tie: 0 };
assert.equal(data.series.length, 3003);
for (const [i, id] of data.series.entries()) {
  const y = data.actual[i], forecasts = [data.naive2[i], data.theta[i]];
  const { labels, winner } = forecastComparison(y, forecasts);
  const shown = labels.map(parseFloat);
  const expected = forecasts.map(f => 100 * Math.abs(y - f) / ((y + f) / 2));
  for (const [j, value] of shown.entries()) {
    assert.ok(Math.abs(value - expected[j]) <= 0.005000001, id);
    assert.equal(value === 0, expected[j] === 0, id);
  }
  assert.equal(Math.sign(shown[0] - shown[1]), Math.sign(expected[0] - expected[1]), id);
  assert.equal(winner, shown[0] === shown[1] ? "Tie" : shown[0] < shown[1] ? "Naive2" : "Theta", id);
  wins[winner]++;
}
assert.deepEqual(wins, { Naive2: 1213, Theta: 1790, Tie: 0 });
assert.equal(forecastComparison(100, [100, 100]).winner, "Tie");
console.log("Verified the displayed errors and winners for all 3,003 M3 series.");
