// Compute the same decision examples as the installed R package in preview.R.
const lab = require("../../pkgdown/extra.js");
const cases = [
  lab.example("tnr"),
  {y:[0,1], p:[50,90]}, // Tie at the cutoff
  {y:[0,1], p:[10,20]}, // No predicted positives
  {y:[0,1], p:[70,90]}, // No predicted negatives
  {y:[0,0], p:[30,90]}, // F-score is zero
  {y:[0,0], p:[30,20]}  // F-score is undefined
];
for (const example of cases) {
  const s = {cut:50, beta:2, ...example};
  const values = {};
  for (const name of lab.names.filter(lab.classification)) {
    const {value, cm} = lab.calculate(name, s);
    values[name] = name === "confusionMatrix" ? [cm.tn, cm.fp, cm.fn, cm.tp] : value;
  }
  // JSON represents undefined numeric results (NaN) as null.
  console.log(JSON.stringify({y:s.y, p:s.p, cut:s.cut, beta:s.beta, values}));
}
