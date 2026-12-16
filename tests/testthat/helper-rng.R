# RNG helpers for the tests of seeded calls.

# Evaluates `code` with no RNG state in the global environment and returns
# whether it left one behind. The caller's state is put back afterward.
seed_left_behind <- function(code) {
  old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (!is.null(old)) rm(".Random.seed", envir = globalenv())
  on.exit({
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  })
  force(code)
  exists(".Random.seed", envir = globalenv(), inherits = FALSE)
}

# Evaluates `code` under the generator `kind`, then restores the caller's
# generator and RNG state.
with_rng_kind <- function(kind, code) {
  old_kind <- RNGkind()
  old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    RNGkind(old_kind[1], old_kind[2], old_kind[3])
    if (is.null(old)) {
      rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old, envir = globalenv())
    }
  })
  RNGkind(kind)
  force(code)
}
