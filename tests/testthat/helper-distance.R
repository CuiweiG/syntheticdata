# Nearest-neighbor distance ratio worked out directly from row indices,
# to check which records the package samples and in which order.
# `si` indexes synthetic rows, `ri` real rows.
distance_ratio_by_hand <- function(real, syn, si, ri) {
  center <- colMeans(real)
  spread <- apply(real, 2, sd)
  standardize <- function(d) {
    sweep(sweep(as.matrix(d), 2, center), 2, spread, "/")
  }
  r <- standardize(real)
  s <- standardize(syn)
  nearest <- function(point, pool) {
    min(sqrt(rowSums(sweep(pool, 2, point)^2)))
  }
  to_real <- vapply(si, function(i) nearest(s[i, ], r), numeric(1))
  within_real <- vapply(ri, function(i) {
    nearest(r[i, ], r[-i, , drop = FALSE])
  }, numeric(1))
  median(to_real) / median(within_real)
}
