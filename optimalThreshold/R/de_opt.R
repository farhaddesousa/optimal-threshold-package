# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Differential‑Evolution search for optimal thresholds
#'
#' @param obj   a `WtDist` object.
#' @param K     number of interior thresholds to estimate.
#' @param loss  either "L1" or "L2".
#' @param fixed optional numeric vector of fixed cut‑offs.
#' @param ...   further args passed to [DEoptim::DEoptim()].
#' @return list with `thresholds` (including end‑points) and `objective`.
#' @export
de_opt <- function(obj, K = 4, loss = c("L1", "L2"), fixed = NULL, ...) {
  loss <- match.arg(loss)
  ff   <- if (loss == "L1") loss1 else loss2
  lo <- obj$range[1]; hi <- obj$range[2]
  bounds <- cbind(rep(lo, K), rep(hi, K))
  pen <- function(z) { diffz <- diff(sort(z)); 1e6 * sum(pmax(-diffz, 0)^2) }
  fn  <- function(par, ...) ff(obj, sort(par), fixed) + pen(par)
  out <- DEoptim::DEoptim(fn, lower = bounds[, 1], upper = bounds[, 2], ...)
  best <- sort(out$optim$bestmem)
  list(thresholds = c(obj$range[1], fixed, best, obj$range[2]),
       objective   = out$optim$bestval)
}
