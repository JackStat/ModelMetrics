# Characterize the installed API without treating either version as a correctness oracle.
exports <- sort(getNamespaceExports(ns))
methods <- getNamespaceInfo(ns, "S3methods")
signature <- function(f) {
  list(type = typeof(f), formals = trimws(paste(head(deparse(args(f)), -1L), collapse = " ")))
}
api <- lapply(setNames(exports, exports), function(n) signature(getExportedValue(ns, n)))
s3 <- lapply(setNames(seq_len(nrow(methods)), methods[, 3]), function(i) {
  c(list(generic = methods[i, 1], class = methods[i, 2]), signature(get(methods[i, 3], ns)))
})
describe <- function(x) {
  list(type = typeof(x), class = class(x), length = length(x), names = names(x),
       dim = dim(x), dimnames = dimnames(x),
       value = if (is.list(x)) lapply(x, describe) else as.vector(x))
}
observe <- function(name, ...) {
  warnings <- messages <- character()
  result <- tryCatch(withCallingHandlers(
    describe(getExportedValue(ns, name)(...)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }), error = function(e) list(error = conditionMessage(e)))
  c(result, list(warnings = warnings, messages = messages))
}

# Asymmetric off-diagonal counts and exact cutoff ties make orientation observable.
y <- c(0, 0, 0, 0, 1, 1, 1, 1)
p <- c(.1, .5, .6, .7, .5, .6, .8, .9)
labels <- as.integer(p > .5)
classes <- factor(rep(c("a", "b", "c"), 2))
probs <- cbind(a = c(.7,.2,.1,.2,.1,.3), b = c(.2,.7,.2,.5,.8,.1))
probs <- cbind(probs, c = 1 - rowSums(probs))
cases <- lapply(setNames(exports, exports), function(n) {
  if (n %in% c("mauc", "mlogLoss")) return(observe(n, classes, probs))
  if (n == "ce") return(observe(n, y, labels))
  if (n == "mcc") return(observe(n, y, p, cutoff = .5))
  observe(n, y, p)
})
cases$named_matrix <- observe("confusionMatrix", y, p, use_names = TRUE)
cases$auc_factor <- observe("auc", factor(y), p)
cases$auc_character <- observe("auc", as.character(y), p)
cases$auc_multiclass <- observe("auc", classes, probs[, 1])
cases$mcc_no_cutoff <- observe("mcc", y, p)

# Use a small common binary data set. Keep rpart predictions one per observation
# with an anova tree. A class tree returns a two-column matrix by default.
dat <- data.frame(x = rep(0:1, each = 4), y = c(0,0,0,1,0,1,1,1))
train <- dat[rep(1:8, 12), ]
train$group <- factor(rep(1:12, each = 8))
train$y[train$group %in% 1:3 & train$x == 0] <- 1
train$y[train$group %in% 10:12 & train$x == 1] <- 0
fits <- list(
  glm = glm(y ~ x, data = dat, family = binomial()),
  lm = lm(y ~ x, data = dat),
  randomForest = randomForest::randomForest(factor(y) ~ x, train, ntree = 100),
  glmerMod = lme4::glmer(y ~ x + (1 | group), data = train, family = binomial()),
  gbm = gbm::gbm(y ~ x, data = train, distribution = "bernoulli", n.trees = 20,
                 n.cores = 1, verbose = FALSE),
  rpart = rpart::rpart(y ~ x, data = train, method = "anova", y = TRUE)
)
cases$glm_labels <- observe("ce", dat$y, as.integer(fitted(fits$glm) > .5))
cases$ce_class_tree <- observe("ce", rpart::rpart(factor(y) ~ x, data = train,
                                                  method = "class", y = TRUE))
for (i in which(methods[, 2] != "default")) {
  model <- fits[[methods[i, 2]]]
  stopifnot(inherits(model, methods[i, 2]))
  cases[[methods[i, 3]]] <- observe(methods[i, 1], model)
}
snapshot <- list(exports = api, s3 = s3, observations = cases,
                 inputs = list(actual = y, scores = p, labels = labels,
                               classes = as.character(classes), probabilities = probs,
                               glm = dat, fitted = unname(fitted(fits$glm)), seed = 1234))
jsonlite::write_json(snapshot, file.path(out, "api.json"), pretty = TRUE, auto_unbox = TRUE,
                     digits = NA, null = "null", na = "string")
cat(length(api), "exports,", length(s3), "S3 methods,", length(cases), "observations\n")
