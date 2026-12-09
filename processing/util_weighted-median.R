# util_weighted-median.R
# Weighted median with the algorithm of spatstat.geom 3.2.9 (R 4.2.x), type = 2 (default there).
# The saved data (input/data/proc/elsoc_long_clean.RData) were built with that version.
# In newer spatstat (weighted.median moved to spatstat.univar) the same call returns slightly
# different values (e.g. wave 1: 164166.7 vs 165000), which changes the income groups.
# Using this function makes the result independent of the installed spatstat version.
weighted_median_legacy <- function(x, w, na.rm = TRUE) {
  x <- as.numeric(as.vector(x)); w <- as.numeric(as.vector(w))
  stopifnot(length(x) == length(w))
  ok <- !(is.na(x) | is.na(w)); x <- x[ok]; w <- w[ok]
  if (length(x) == 0) stop("At least one non-NA value is required")
  stopifnot(all(w >= 0)); if (all(w == 0)) stop("All weights are zero")
  oo <- order(x); x <- x[oo]; w <- w[oo]
  Fx <- cumsum(w) / sum(w)
  if (anyDuplicated(x)) { dup <- rev(duplicated(rev(x))); x <- x[!dup]; Fx <- Fx[!dup] }
  if (length(x) > 1) {
    unname(stats::approx(Fx, x, xout = 0.5, ties = "ordered", rule = 2,
                         method = "constant", f = 1/2)$y)
  } else x
}
