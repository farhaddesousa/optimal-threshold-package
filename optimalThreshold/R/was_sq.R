# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Squared 2‑Wasserstein distance on an equally‑spaced grid
#'
#' Computes
#' \deqn{ d_W^2(q_1,q_2)=\int_0^1 \bigl[q_1(u)-q_2(u)\bigr]^2\,du }
#' when the two quantile functions \eqn{q_1} and \eqn{q_2} have already been
#' evaluated on the **same, equally‑spaced probability grid** (including
#' end‑points 0 and 1).  The integral is approximated by the simple arithmetic
#' mean across grid points.
#'
#' @param q1,q2 Numeric vectors **of equal length** containing the quantile
#'   values for the two distributions.
#'
#' @return A single numeric value – the squared 2‑Wasserstein distance.
#'
#' @examples
#' probs <- seq(0, 1, length.out = 102)
#' q1 <- qnorm(probs, mean = 0)
#' q2 <- qnorm(probs, mean = 1)
#' was_sq(q1, q2)
#' @export
was_sq <- function(q1, q2) {
  stopifnot(is.numeric(q1), is.numeric(q2), length(q1) == length(q2))
  mean((q1 - q2)^2)
}
