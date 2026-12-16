#' Compare multiple synthesis methods
#'
#' Runs all three synthesis methods on the same data and returns
#' a comparative validation table.
#'
#' @param data A data frame of real data.
#' @param n Number of synthetic records. Default: same as input.
#' @param seed Random seed: `NULL` or a single whole number. It is
#'   passed to [synthesize()] for each method, and a second seed derived
#'   from it is passed to [validate_synthetic()]. If non-NULL, the whole
#'   table is the same wherever the RNG stream stands at the time of the
#'   call, for a given generator ([RNGkind()]), and the RNG state is
#'   restored afterward. With `NULL` the current RNG stream is used and
#'   advanced.
#' @param strata `NULL` (the default) or the names of columns that define
#'   strata, passed to [synthesize()] for the parametric method, which
#'   then synthesizes each stratum from its own rows. Naming an unordered
#'   categorical column here keeps its associations with the other
#'   columns. The bootstrap and noise methods resample whole rows, which
#'   keeps these associations anyway, and are run without `strata`.
#'
#' @return A `method_comparison` object (tibble) with columns:
#'   `method`, `metric`, `value`, `interpretation`, `status`, `reason`
#'   and `n`, as described in [validate_synthetic()]. Metrics that could
#'   not be estimated for a method stay in the table with `value = NA`.
#'   The seeds used are stored in the `"seeds"` attribute, a list with
#'   elements `synthesis` and `validation`.
#'
#' @details
#' The warnings and messages of [synthesize()] are passed on. In
#' particular, the bootstrap and noise methods each warn when they add
#' continuous noise to numeric columns of few distinct whole numbers, such
#' as 0/1 indicators, counts and scores; such columns are compared as the
#' non-integer columns these methods return. Passed as factors or logical
#' columns, they are copied by these two methods instead.
#'
#' @references
#' Jordon J, et al. (2022). Synthetic Data -- what, why and how?
#' \emph{arXiv preprint} arXiv:2205.03257.
#' \doi{10.48550/arXiv.2205.03257}
#'
#' @export
#' @examples
#' set.seed(42)
#' real <- data.frame(x = rnorm(100), y = rnorm(100))
#' compare_methods(real, seed = 42)
compare_methods <- function(data, n = nrow(data), seed = NULL,
                            strata = NULL) {
  seed <- .validate_seed(seed)
  validation_seed <- .derive_seed(seed, 1L)
  methods <- c("parametric", "bootstrap", "noise")
  results <- lapply(methods, function(m) {
    syn <- synthesize(data, method = m, n = n, seed = seed,
                      retain_real = FALSE,
                      strata = if (m == "parametric") strata else NULL)
    val <- validate_synthetic(syn, real = data, seed = validation_seed)
    val$method_used <- m
    val
  })
  out <- dplyr::bind_rows(results)
  out <- out[, c("method_used", "metric", "value", "interpretation",
                 "status", "reason", "n")]
  names(out)[1] <- "method"
  attr(out, "seeds") <- list(synthesis = seed, validation = validation_seed)
  structure(out, class = c("method_comparison", class(tibble::tibble())))
}

#' @export
print.method_comparison <- function(x, ...) {
  cli::cli_h3("Synthesis method comparison")
  NextMethod()
}
