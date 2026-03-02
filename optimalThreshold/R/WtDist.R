# Generated from optimal-thresholds-Litr-Package.Rmd: do not edit by hand

#' Wearable‑time Distribution (WtDist)
#'
#' @param data list of numeric vectors (measurements per subject)
#' @param ran  numeric length‑2 range; defaults to the global min / max.
#' @param M    number of interior points for quantile evaluation.
#' @export
WtDist <- function(data, ran = NULL, M = 200) {
  stopifnot(is.list(data), M >= 50)
  dat <- lapply(data, as.numeric)
  if (is.null(ran)) {
    rng <- c(min(vapply(dat, min, 0)),
           max(vapply(dat, max, 0)))
  } else {
    rng <- ran
  }
  gr  <- seq(0, 1, length.out = M + 2)  # include endpoints 0 and 1
  qts <- lapply(dat, quantile, probs = gr, names = FALSE, type = 8)
  ecf <- lapply(dat, ecdf)              # empirical CDFs
  structure(list(data   = dat,
                 range  = rng,
                 M      = M,
                 grid   = gr,
                 qtiles = qts,
                 ecdfs  = ecf,
                 distM  = NULL),
            class = "WtDist")
}

#' @export
print.WtDist <- function(x, ...) {
  cat("WtDist with", length(x$data), "subjects; M =", x$M, "\n")
}
