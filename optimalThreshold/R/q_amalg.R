# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Piece‑wise linearised quantiles after applying candidate cut‑offs
#'
#' @param obj   a `WtDist` object.
#' @param cuts  numeric vector of **strictly increasing** interior thresholds.
#' @param fixed optional numeric vector of additional fixed cut‑offs (e.g., 70, 181).
#' @return List of length *n* containing amalgamated quantile vectors.
#' @keywords internal
q_amalg <- function(obj, cuts, fixed = NULL) {
  stopifnot(inherits(obj, "WtDist"))
  tm <- sort(c(fixed, cuts))
  n  <- length(obj$data)
  res <- vector("list", n)
  for (i in seq_len(n)) {
    Fi <- obj$ecdfs[[i]]
    pk <- c(0, Fi(tm), 1)                     # probabilities at knots
    qk <- quantile(obj$data[[i]], probs = pk, names = FALSE, type = 8)
    res[[i]] <- approx(pk, qk, xout = obj$grid, ties = "ordered")$y
  }
  res
}

#' @keywords internal
w2_matrix <- function(qts) {
  n <- length(qts)
  mat <- matrix(0, n, n)
  for (i in 1:(n - 1))
    for (j in (i + 1):n)
      mat[i, j] <- was_sq(qts[[i]], qts[[j]])
  mat
}
