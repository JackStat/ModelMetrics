# The table of metrics in articles/choosing. tools/mm-27/verify.R checks it against the package.
tasks <- c(event = "A yes or no event", classes = "Several classes", amounts = "An amount")
inputs <- c(scores = "Scores", probabilities = "Probabilities", decisions = "Yes/no or class decisions",
            amounts = "Amounts")
goals <- c(rank = "Rank the cases", probability = "Check the probabilities", decide = "Check decisions",
           size = "Measure the size of errors")
cutoffs <- c(yes = "Uses a cutoff", no = "Doesn’t use a cutoff")
# best is the value of a perfect model. NA means that the function has no single value or no limit.
metric <- function(functions, tells, note, give, best, goal, task = "event", input = c("scores", "probabilities"),
                   cutoff = "no", shown = if (is.na(best)) "No single value" else format(best)) {
  list(functions = functions, tells = tells, note = note, give = give, best = best, goal = goal,
       task = task, input = input, cutoff = cutoff, shown = shown)
}
at_cutoff <- function(functions, tells, note, best, ...) {
  metric(functions, tells, note, "Scores and a cutoff", best, "decide",
         input = c("scores", "probabilities", "decisions"), cutoff = "yes", ...)
}
metrics <- list(
  metric("auc", "How often an event scores above a non-event", "Ties count half. Says nothing about the size of the probabilities.",
         "Scores", 1, "rank"),
  metric(c("gini", "somers_d"), "The same ranking, from -1 to 1", "Twice the AUC minus one, so report one of them.",
         "Scores", 1, "rank"),
  metric("ranking_curves", "ROC and precision–recall curves, with the area under each",
         "Average precision depends on how common the event is.", "Scores", 1, "rank"),
  metric("gains_table", "How many events are in the top 10%, 20% and so on", "Equal scores stay together, so a group can be larger than 10%.",
         "Scores", NA, "rank"),
  metric("brier", "Average squared gap between probability and outcome", "Compare it with giving everyone the event rate.",
         "Probabilities", 0, "probability", input = "probabilities"),
  metric("logLoss", "How little probability the model gave to what happened", "A few confident mistakes can decide the result.",
         "Probabilities", 0, "probability", input = "probabilities"),
  metric("calibration_table", "Whether events given 30% happen 30% of the time", "The gap depends on the bins. Needs more rows than the others.",
         "Probabilities", 0, "probability", input = "probabilities", shown = "0 for the gap"),
  at_cutoff("confusionMatrix", "True and false positives and negatives", "Start here. The other cutoff metrics come from these four counts.", NA),
  at_cutoff("accuracy", "Share of decisions that are right", "Misleading if the event is rare.", 1),
  metric("ce", "Share of decisions that are wrong", "Misleading if one class is rare.", "Decisions", 0, "decide",
         task = c("event", "classes"), input = "decisions"),
  at_cutoff(c("recall", "sensitivity", "tpr"), "Share of the events that you find", "Flagging everyone gives 1.", 1),
  at_cutoff("fnr", "Share of the events that you miss", "One minus the recall.", 0),
  at_cutoff(c("ppv", "precision"), "Share of the flagged cases that are events", "Falls when the event gets rarer.", 1),
  at_cutoff(c("tnr", "specificity"), "Share of the non-events that you don’t flag", "Flagging nobody gives 1.", 1),
  at_cutoff("fpr", "Share of the non-events that you flag", "A small share of many non-events can be a lot of alerts.", 0),
  at_cutoff("npv", "Share of the unflagged cases that are non-events", "High for any model if the event is rare.", 1),
  at_cutoff(c("f1Score", "fScore"), "Precision and recall in one number", "Ignores true negatives. A beta above 1 favors recall.", 1),
  at_cutoff("jaccard", "Events found, out of all events and false alarms", "Puts models in the same order as F1.", 1),
  at_cutoff("balancedAccuracy", "Average of recall and specificity", "0.5 if every case gets the same decision.", 1),
  at_cutoff("youdenJ", "Recall plus specificity, minus one", "Puts models in the same order as balanced accuracy.", 1),
  at_cutoff("mcc", "Correlation between decision and outcome", "Undefined if every case gets the same decision.", 1),
  at_cutoff("kappa", "Agreement beyond what chance would give", "Depends on how common the event is.", 1),
  at_cutoff("lrPlus", "Share of events flagged, divided by the same share for non-events", "Undefined without false alarms.", NA, shown = "No upper limit"),
  at_cutoff("lrMinus", "Share of events not flagged, divided by the same share for non-events", "1 means that the decision tells you nothing.", 0),
  at_cutoff("diagnosticOdds", "Both likelihood ratios in one number", "Undefined without misses or without false alarms.", NA, shown = "No upper limit"),
  metric("mauc", "How well each class is separated from the rest", "Each class counts the same unless you set the average.",
         "A score for each class", 1, "rank", "classes"),
  metric("mlogLoss", "How little probability the model gave to the right class", "The probabilities of the other classes don’t count.",
         "A probability for each class", 0, "probability", "classes", "probabilities"),
  metric("mae", "Average size of the error, in the original units", "An error twice as large counts twice as much.",
         "Amounts", 0, "size", "amounts", "amounts"),
  metric(c("rmse", "mse"), "Size of the error, with large errors counting more", "One outlier can decide the result. The MSE is in squared units.",
         "Amounts", 0, "size", "amounts", "amounts"),
  metric(c("rmsle", "msle"), "Size of the error as a ratio", "Too low costs more than too high by the same amount.",
         "Amounts, zero or more", 0, "size", "amounts", "amounts"),
  metric(c("modelMetrics", "binaryMetrics"), "Several of these at once, for all rows or by group", "Choose the metrics before you see the results.",
         "Scores or probabilities", NA, c("rank", "probability", "decide"), c("event", "classes"), cutoff = c("yes", "no"))
)

picker <- function(topics) {
  # Names may wrap before a capital or after an underscore on a narrow screen.
  link <- function(f) sprintf('<a href="../reference/%s.html"><code>%s()</code></a>', topics[[f]],
                              gsub("_", "_<wbr>", gsub("([a-z])([A-Z])", "\\1<wbr>\\2", f)))
  field <- function(name, label, any, choices) {
    sprintf('<label>%s<select name="%s"><option value="">%s</option>%s</select></label>', label, name, any,
            paste0(sprintf('<option value="%s">%s</option>', names(choices), choices), collapse = ""))
  }
  row <- function(m) {
    data <- vapply(c("task", "input", "goal", "cutoff"), function(k) sprintf('data-%s="%s"', k, paste(m[[k]], collapse = " ")), "")
    sprintf('<tr %s><td>%s</td><td>%s<small>%s</small></td><td>%s</td><td>%s</td></tr>', paste(data, collapse = " "),
            paste(vapply(m$functions, link, ""), collapse = "<br>"), sub(" -1 ", " −1 ", m$tells), m$note, m$give, m$shown)
  }
  c('<div class="mm-picker"><div class="mm-filters" hidden>',
    field("task", "You predict", "Anything", tasks), field("input", "You have", "Any predictions", inputs),
    field("goal", "You want to", "Anything", goals), field("cutoff", "Cutoff", "With or without", cutoffs), '</div>',
    sprintf('<p class="mm-count" aria-live="polite" hidden>%d of %d rows</p>', length(metrics), length(metrics)),
    '<table><thead><tr><th scope="col">Function</th><th scope="col">What it tells you</th><th scope="col">Give it</th><th scope="col">Best</th></tr></thead><tbody>',
    vapply(metrics, row, ""), '</tbody></table></div>')
}

# Where each exported name is documented.
topics <- local({
  found <- lapply(list.files(rprojroot::find_package_root_file("man"), "[.]Rd$", full.names = TRUE), function(f) {
    lines <- readLines(f, encoding = "UTF-8")
    alias <- sub("^\\\\alias\\{(.*)\\}$", "\\1", grep("^\\\\alias\\{", lines, value = TRUE))
    stats::setNames(rep(sub("[.]Rd$", "", basename(f)), length(alias)), alias)
  })
  unlist(found)
})
cat(picker(topics), "\n", sep = "")
