# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Greedy forward selection of thresholds
#' @export
div_step <- function(obj, K, loss = c("L1", "L2"), fixed = NULL) {
  loss <- match.arg(loss); ff <- if (loss == "L1") loss1 else loss2
  th <- sort(fixed)
  history <- list()
  cand <- setdiff(seq(ceiling(obj$range[1]) + 1, floor(obj$range[2]) - 1), th)
  while (length(setdiff(th, fixed)) < K) {
    vals <- sapply(cand, function(t) ff(obj, sort(c(th, t)), fixed))
    add  <- cand[which.min(vals)]
    th   <- sort(c(th, add)); cand <- setdiff(cand, add)
    history[[length(history) + 1]] <- list(add = add, loss = min(vals))
  }
  list(thresholds = c(obj$range[1], th, obj$range[2]), history = history)
}
