# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Greedy backward elimination of thresholds
#' @export
agg_step <- function(obj, K, loss = c("L1", "L2"), init = NULL, fixed = NULL) {
  loss <- match.arg(loss); ff <- if (loss == "L1") loss1 else loss2
  th <- sort(unique(c(init, fixed, ceiling(obj$range[1]) + 1:floor(obj$range[2] - 1))))
  history <- list()
  while (length(setdiff(th, fixed)) > K) {
    vals <- sapply(setdiff(th, fixed), function(t) ff(obj, setdiff(th, t), fixed))
    drop <- setdiff(th, fixed)[which.min(vals)]
    th <- setdiff(th, drop)
    history[[length(history) + 1]] <- list(drop = drop, loss = min(vals))
  }
  list(thresholds = c(obj$range[1], th, obj$range[2]), history = history)
}
