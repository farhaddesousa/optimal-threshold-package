# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Loss 2 – geometry preservation
#'
#' Implements equation (2) of the paper:
#' \deqn{ \mathcal{L}_2(t;h) \;=\;
#'   \frac{2}{n(n-1)}\sum_{i<j}
#'   \Bigl[d_W(h_i,h_j)-d_W\bigl(h_i^{(t)},h_j^{(t)}\bigr)\Bigr]^2. }
#'
#' @inheritParams loss1
#' @return A single numeric value – the Loss 2 objective.
#' @export
loss2 <- function(obj, cuts, fixed = NULL) {
  if (is.null(obj$distM))
    obj$distM <- w2_matrix(obj$qtiles)
  qa <- q_amalg(obj, cuts, fixed)
  da <- w2_matrix(qa)
  n  <- length(qa)
  2 * sum((obj$distM - da)^2) / (n * (n - 1))
}
