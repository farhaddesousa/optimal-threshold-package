# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Loss 1 – distribution fidelity
#'
#' Implements equation (1) of the paper:
#' \deqn{ \mathcal{L}_1(t;h) \;=\;
#'   \frac{1}{n}\sum_{i=1}^{n} d_W^2\bigl(h_i, h_i^{(t)}\bigr), }
#' where \eqn{d_W} is the squared 2‑Wasserstein distance computed on an
#' equally‑spaced grid of quantile values.
#'
#' @param obj  A [`WtDist`] object.
#' @param cuts Numeric vector of *interior* thresholds to optimise.
#' @param fixed Optional numeric vector of additional fixed thresholds.
#'
#' @return A single numeric value – the Loss 1 objective.
#' @export
loss1 <- function(obj, cuts, fixed = NULL) {
  qa <- q_amalg(obj, cuts, fixed)
  mean(vapply(seq_along(qa),
              function(i) was_sq(obj$qtiles[[i]], qa[[i]]),
              numeric(1)))
}
