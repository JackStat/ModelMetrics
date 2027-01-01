# Run once. All routes and repetitions use the same held-out scores.
suppressPackageStartupMessages(library(caret))
out <- "artifacts/mm-50"
set.seed(1538)
d <- twoClassSim(500)
control <- trainControl(method = "cv", number = 10, classProbs = TRUE,
                        savePredictions = "final", allowParallel = FALSE)
elapsed <- system.time(fit <- train(Class ~ ., d, method = "glm",
                                   family = binomial(), trControl = control))[["elapsed"]]
stopifnot(identical(as.character(fit$levels), c("Class1", "Class2")),
          nrow(fit$pred) == 500L, !anyDuplicated(fit$pred$rowIndex),
          length(unique(fit$pred$Resample)) == 10L,
          all(is.finite(fit$pred$Class1)))
saveRDS(fit, file.path(out, "fit.rds"))
writeLines(paste("GLM with 10-fold CV, elapsed seconds", elapsed), file.path(out, "fit.txt"))
pred <- fit$pred[c("Resample", names(fit$bestTune), "rowIndex", "obs", "Class1")]
pred$Class1 <- sprintf("%.17g", pred$Class1)
write.table(pred, file.path(out, "predictions.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
cuts <- seq(.01, .99, by = .01)
writeLines(sprintf("%.17g", cuts), file.path(out, "cutoffs.txt"))
print(table(pred$Resample, pred$obs))
print(fit$bestTune)
print(elapsed)
