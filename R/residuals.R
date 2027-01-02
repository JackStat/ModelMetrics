# One shared mask for scalar calls and combined evaluations. Log metrics
# impose their nonnegative domain only when requested.
.residual_metrics <- function(actual, predicted, metrics, weights = NULL,
                              na_rm = FALSE, event = NULL) {
  log_scale <- any(metrics %in% c("msle", "rmsle"))
  kind <- if ("brier" %in% metrics) "probability" else if (log_scale) "nonnegative" else "regression"
  d <- .metric_inputs(actual, predicted, kind, weights, event = event, na_rm = na_rm)
  if (.undefined_input(d)) {
    result <- rep.int(NA_real_, length(metrics))
    names(result) <- metrics
    return(result)
  }
  values <- residual_means_(d$actual, d$predicted, d$weights, d$keep, d$weight_sum,
                            "mae" %in% metrics, any(metrics %in% c("mse", "rmse", "brier")),
                            log_scale)
  values[metrics]
}
