// Score the cases on standard input with the code behind the probability demo and
// the table filters. verify.R compares the answers with the installed package.
const lab = require("../../pkgdown/extra.js");
const {cases, rows, choices} = JSON.parse(require("fs").readFileSync(0, "utf8"));
const scored = cases.map(({y, p, cut}) => {
  const r = lab.whatIf(y, p, cut);
  return [r.auc, r.brier, r.logLoss, r.recall, r.precision, r.tn, r.fp, r.fn, r.tp, r.pairs.wins, r.pairs.ties, r.pairs.count];
});
const shown = choices.map(chosen => rows.map(row => +lab.fits(row, chosen)).join(""));
console.log(JSON.stringify({scored, shown}));  // NaN becomes null
