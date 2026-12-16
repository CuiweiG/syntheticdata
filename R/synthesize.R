#' Generate synthetic data from a real dataset
#'
#' Creates a synthetic version of the input data that preserves
#' marginal distributions and pairwise correlations.
#'
#' @param data A data frame of real clinical data.
#' @param method Synthesis method:
#'   * `"parametric"` (default): a Gaussian copula for continuous, binary
#'     and ordinal columns, with the observed distribution of each column
#'     as its margin; see the section on the parametric method. Columns
#'     may have missing values. Stops with an error if a column has
#'     nothing but missing values, if a column has a type the method does
#'     not handle, or if there are numeric columns and fewer than two
#'     rows.
#'   * `"bootstrap"`: draws real rows with replacement and adds normal
#'     noise to the numeric columns.
#'   * `"noise"`: draws real rows with replacement and adds Laplace noise
#'     to the numeric columns; categorical columns are copied. The noise
#'     is not calibrated to any privacy budget.
#' @param n Number of synthetic records, a whole number of zero or more.
#'   Default: same as input. Must be zero if `data` has no rows.
#' @param noise_level Scale of the noise that the `"bootstrap"` and
#'   `"noise"` methods add to a numeric column, relative to the column's
#'   standard deviation: `noise_level` times that standard deviation is
#'   the standard deviation of the normal noise for `"bootstrap"` and the
#'   scale of the Laplace noise for `"noise"`. A single finite number of
#'   zero or more. Default 0.1.
#' @param seed Random seed for reproducibility: `NULL` or a single
#'   whole number. If non-NULL, the global RNG state is saved before
#'   and restored after synthesis, also when synthesis fails, so that
#'   calling code is not affected. The parametric method then draws its
#'   random numbers from a stream of its own, seeded with one integer
#'   drawn after `set.seed(seed)`, so that it does not reuse the random
#'   numbers of a table simulated after `set.seed(seed)`. With `NULL` the
#'   current RNG stream is used and advanced; a call to `set.seed()` just
#'   before, with the seed a table was simulated from, makes the
#'   parametric method reuse that table's random numbers.
#' @param retain_real If `TRUE` (the default), the returned object keeps
#'   a full copy of `data` in `$real`, which [validate_synthetic()],
#'   [privacy_risk()] and [model_fidelity()] then use. Set to `FALSE` to
#'   get an object without the real records; those functions then need
#'   the table through their `real` argument. A later release will make
#'   `FALSE` the default, so code that relies on `$real` should set
#'   `retain_real = TRUE`.
#' @param strata For the parametric method: `NULL` (the default) or the
#'   names of columns that define strata. The table is split by the
#'   observed combinations of their values and each part is synthesized
#'   from its own rows, which keeps the association of these columns
#'   with all others; see the section on the parametric method. An error
#'   with the `"bootstrap"` and `"noise"` methods.
#'
#' @return A `synthetic_data` object (list) with components:
#'   `$synthetic` (tibble of synthetic records), `$real` (tibble of
#'   the original data, present only if `retain_real = TRUE`),
#'   `$method`, `$n_original`, `$n_synthetic`, `$variables` and
#'   `$retains_real`. With the parametric method there is also `$roles`,
#'   a named character vector with the role of each column:
#'   `"continuous"`, `"ordinal"`, `"nominal"`, `"constant"` or
#'   `"stratum"`.
#'
#' @section What the returned object contains:
#' With the default `retain_real = TRUE` the object holds the complete
#' real table. Saving or sending the whole object, for example with
#' `saveRDS(syn)`, therefore saves or sends the real records too. To
#' pass on synthetic records only, create the object with
#' `retain_real = FALSE`, or save `syn$synthetic` on its own.
#'
#' Leaving out the real table does not make the synthetic table
#' anonymous. The `"bootstrap"` and `"noise"` methods resample real
#' rows: categorical values are copied as they are, and with
#' `noise_level = 0` so are the numeric ones. The `"parametric"` method
#' returns observed values in its ordinal, nominal and constant columns,
#' and in its continuous columns values between observed ones, which can
#' coincide with an observed value. Whether synthetic rows repeat real
#' records has to be checked separately before release.
#'
#' The object holds no estimate made from the real table, such as the
#' latent correlation matrix of the parametric method; `$roles` gives the
#' role of each column and nothing else.
#'
#' Column names always come from `data`, and a factor column keeps all
#' its levels, including levels that no synthetic row uses. Identifiers
#' and free text should therefore be removed from `data` before
#' synthesis. Attributes of atomic columns (numeric, integer, character,
#' logical, factor, `Date`, `POSIXct` and similar), such as variable and
#' value labels, are not copied: such a column keeps only the attributes
#' its type needs, such as its class, factor levels and time zone. With
#' the `"bootstrap"` and `"noise"` methods, list, `POSIXlt`, data-frame
#' and S4 columns are copied with their attributes.
#'
#' @section The parametric method:
#' Each column gets a role, decided from its observed values and
#' reported in `$roles`:
#'
#' * `"ordinal"`: logical columns; ordered factors; other factors and
#'   character columns with two observed values; numbers, dates,
#'   date-times and time differences with two distinct values, or with at
#'   most 20 distinct values and at least 5 observations per distinct
#'   value on average. The categories are ordered by value, as
#'   `FALSE < TRUE`, by the order of the factor levels, or, for character
#'   columns, as sorted in the C locale.
#' * `"continuous"`: all other numeric columns, and all other `Date`,
#'   `POSIXct` and `difftime` columns through the numbers that represent
#'   them.
#' * `"nominal"`: unordered factors and character columns with three or
#'   more observed values.
#' * `"constant"`: columns with a single observed value, which is
#'   returned.
#'
#' A numeric code with more distinct values than this rule allows is
#' taken as continuous. To have it treated as ordinal, pass it as an
#' ordered factor.
#'
#' Continuous and ordinal columns are joined by a Gaussian copula: each
#' is taken to be a monotone function of a latent standard normal
#' variable, and the latent variables are jointly normal. The latent
#' correlation of each pair of columns is estimated from the rows in
#' which both are observed. For two continuous columns it is the Pearson
#' correlation of their normal scores, `qnorm(rank / (n + 1))` with
#' average ranks for ties. For an ordinal and a continuous column it is
#' the polyserial correlation, computed with the normal scores of the
#' continuous column standardized to mean 0 and variance 1, and for two
#' ordinal columns the polychoric correlation (the tetrachoric correlation
#' for two binary columns), both by two-step maximum likelihood: the
#' thresholds come from the cumulative proportions of the ordinal column,
#' and the correlation is then found in the interval from -0.999 to 0.999
#' (Olsson 1979; Olsson, Drasgow and Dorans 1982). The estimation uses no
#' random numbers. A pair with fewer than 10 rows observed together, or
#' with a column that is constant in those rows, gets the correlation 0
#' and is named in a warning. If the matrix of pairwise estimates is not
#' positive definite, its eigenvalues are raised to a small positive value
#' and it is rescaled to unit diagonal; a message gives the largest change
#' of an entry if that exceeds 0.02.
#'
#' Synthetic rows are drawn from the multivariate normal distribution
#' with this correlation matrix and transformed column by column. A
#' continuous column is drawn through the quantiles of its observed
#' values (`quantile()` with `type = 7`) and rounded to whole numbers if
#' all observed values are whole. An ordinal column takes the category
#' whose interval of cumulative proportions contains the drawn
#' probability. Columns come back in their type and class: integer,
#' double, logical, character, factor with the same levels and order,
#' `Date`, `POSIXct` with its time zone, `difftime` with its units.
#' Numeric columns of another class come back as plain numbers. Columns
#' of other types (list, data-frame and matrix columns, `POSIXlt`,
#' complex and raw vectors, S4 objects) are an error.
#'
#' Nominal columns stay outside the copula. Each is drawn from its
#' observed frequencies, independently of every other column, so its
#' associations with other columns are not reproduced; a message names
#' these columns. Naming such a column in `strata` keeps its
#' associations.
#'
#' With `strata`, the table is split by the observed combinations of the
#' named columns, where a missing value counts as a value of its own.
#' The number of synthetic rows of each stratum is drawn from a
#' multinomial distribution with the observed shares, each stratum is
#' synthesized from its own rows as described above (with the roles
#' decided from the whole table and the stratum columns constant), and
#' the rows are returned in random order. The stratum columns are only
#' copied, so they can be vectors of any type. A column without an
#' observed value in a stratum is missing in all synthetic rows of that
#' stratum. A stratum with a single row is an error. Strata with fewer
#' than 30 rows give a warning: correlations estimated from so few rows
#' are unstable, and the synthetic values stay close to the observed
#' ones.
#'
#' Missing values are allowed in every column. Each synthetic row takes
#' the pattern of missing values of one real row, drawn with replacement
#' (within the stratum, if there are strata) and independently of the
#' synthetic values. This keeps the rate of missing values of each column
#' and which columns are missing together. Correlations are estimated
#' from pairwise complete rows, which is appropriate when values are
#' missing completely at random. Any relation between missingness and
#' the values is not reproduced.
#'
#' What the method does not do:
#'
#' * It reproduces pairwise monotone association only: no interactions
#'   and no non-monotone relations.
#' * A combination of values that never occurs in the real table (a
#'   structural zero) can occur in the synthetic one, as with any
#'   Gaussian copula.
#' * Ordinal columns and rounded whole-number columns return observed
#'   values or values between observed ones, so values of rare categories
#'   and extreme values of the real table can reappear in the synthetic
#'   one.
#' * For a seeded call, the result differs from that of versions up to
#'   0.1.1, which fitted the copula to the numeric columns only, treated
#'   0/1 columns as continuous and drew every other column on its own.
#'
#' @details
#' The bootstrap and noise methods keep whole rows, so non-numeric
#' columns keep their type and their associations; numeric columns,
#' including integer and 0/1 columns, receive continuous noise and are
#' returned as double. A warning names the numeric columns whose observed
#' values are few distinct whole numbers (two, or at most 20 with on
#' average at least 5 observations per value), such as 0/1 indicators,
#' counts and scores, when noise is added to them. Passed as factors or
#' logical columns, such columns are copied instead.
#'
#' @references
#' Jordon J, et al. (2022). Synthetic Data -- what, why and how?
#' \emph{arXiv preprint} arXiv:2205.03257.
#' \doi{10.48550/arXiv.2205.03257}
#'
#' Olsson U (1979). Maximum likelihood estimation of the polychoric
#' correlation coefficient. \emph{Psychometrika}, 44(4):443--460.
#' \doi{10.1007/BF02296207}
#'
#' Olsson U, Drasgow F, Dorans NJ (1982). The polyserial correlation
#' coefficient. \emph{Psychometrika}, 47(3):337--347.
#' \doi{10.1007/BF02294164}
#'
#' @examples
#' set.seed(42)
#' real <- data.frame(
#'   age = rnorm(200, 65, 10),
#'   sbp = rnorm(200, 130, 20),
#'   sex = sample(c("M", "F"), 200, replace = TRUE),
#'   outcome = rbinom(200, 1, 0.3)
#' )
#' # `syn` keeps the real table in `syn$real`; the print-out says so.
#' syn <- synthesize(real, method = "parametric", seed = 42)
#' syn
#'
#' # An object that can be passed on: synthetic records only.
#' shareable <- synthesize(real, method = "parametric", seed = 42,
#'                         retain_real = FALSE)
#' names(shareable)
#' validate_synthetic(shareable, real = real, seed = 1)
#'
#' # Roles of the columns under the parametric method. `sex` and
#' # `outcome` have two values each and enter the copula as ordinal.
#' syn$roles
#'
#' # A column with three or more unordered categories is drawn on its
#' # own unless it is named in `strata`.
#' real$site <- sample(c("A", "B", "C"), 200, replace = TRUE)
#' real$sbp <- real$sbp + 15 * (real$site == "C")
#' by_site <- synthesize(real, seed = 42, strata = "site",
#'                       retain_real = FALSE)
#' by_site$roles
#' tapply(real$sbp, real$site, mean)
#' tapply(by_site$synthetic$sbp, by_site$synthetic$site, mean)
#'
#' @export
synthesize <- function(data, method = c("parametric", "bootstrap", "noise"),
                       n = nrow(data), noise_level = 0.1, seed = NULL,
                       retain_real = TRUE, strata = NULL) {
  method <- match.arg(method)
  if (!is.data.frame(data)) cli::cli_abort("{.arg data} must be a data frame.")
  seed <- .validate_seed(seed)
  if (!is.logical(retain_real) || length(retain_real) != 1L ||
      is.na(retain_real)) {
    cli::cli_abort("{.arg retain_real} must be TRUE or FALSE.")
  }
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 0 ||
      n != floor(n)) {
    cli::cli_abort("{.arg n} must be a single whole number, zero or more.")
  }
  if (!is.numeric(noise_level) || length(noise_level) != 1L ||
      !is.finite(noise_level) || noise_level < 0) {
    cli::cli_abort(
      "{.arg noise_level} must be a single finite number, zero or more."
    )
  }
  if (n > 0 && nrow(data) == 0L) {
    cli::cli_abort("{.arg data} has no rows to draw {n} record{?s} from.")
  }
  if (!is.null(strata)) {
    if (method != "parametric") {
      cli::cli_abort(c(
        "{.arg strata} is used by the parametric method only.",
        "i" = "The bootstrap and noise methods resample whole rows."
      ))
    }
    if (!is.character(strata) || length(strata) == 0L || anyNA(strata) ||
        anyDuplicated(strata) > 0L) {
      cli::cli_abort(paste(
        "{.arg strata} must be NULL or a character vector of distinct",
        "column names."
      ))
    }
    absent <- setdiff(strata, names(data))
    if (length(absent) > 0L) {
      cli::cli_abort(paste(
        "{.arg strata} names column{?s} not found in {.arg data}:",
        "{.val {absent}}."
      ))
    }
  }

  vars <- names(data)
  n_orig <- nrow(data)
  num_cols <- vapply(data, is.numeric, logical(1))
  if (method == "parametric" && any(num_cols) && n_orig < 2L) {
    cli::cli_abort(c(
      "The parametric method needs at least two rows for numeric columns.",
      "i" = "{.arg data} has {n_orig} row{?s}."
    ))
  }
  roles <- NULL
  if (method == "parametric") {
    roles <- .copula_roles(data, strata)
    nominal <- vars[roles %in% "nominal"]
    if (length(nominal) > 0L) {
      cli::cli_inform(c(
        if (is.null(strata)) {
          paste(
            "Nominal column{?s} {.val {nominal}} {?is/are} drawn from",
            "{?its/their} observed frequencies: {?its/their} associations",
            "with other columns are not modeled."
          )
        } else {
          paste(
            "Nominal column{?s} {.val {nominal}} {?is/are} drawn from",
            "{?its/their} observed frequencies within each stratum:",
            "{?its/their} associations with columns outside {.arg strata}",
            "are not modeled."
          )
        },
        "i" = paste(
          "{cli::qty(length(nominal))}Name {?it/them} in {.arg strata} to",
          "keep these associations; pass ordinal data as an ordered factor."
        )
      ))
    }
  }

  if (method != "parametric" && noise_level > 0 && n > 0) {
    discrete <- vars[num_cols][vapply(data[num_cols], .few_whole_values,
                                      logical(1))]
    if (length(discrete) > 0L) {
      cli::cli_warn(c(
        paste(
          "The {method} method adds continuous noise to",
          "{length(discrete)} numeric column{?s} with few distinct whole",
          "numbers: {.val {discrete}}."
        ),
        "i" = paste(
          "{cli::qty(length(discrete))}{?It is/They are} returned as",
          "non-integer values, some below the smallest or above the",
          "largest observed value. Pass {?it/them} as",
          "{?a factor or logical column/factors or logical columns},",
          "which this method copies, or use the parametric method."
        )
      ))
    }
  }

  syn_df <- .with_preserved_seed(seed, switch(method,
    parametric = {
      # The fit uses no random numbers, so the copula would draw from the
      # head of the stream that `seed` starts, the stream a table simulated
      # under the same seed was drawn from; its rows could then come back.
      # The synthesis draws from a stream of its own instead, seeded by
      # one number from that stream.
      if (!is.null(seed)) set.seed(sample.int(.Machine$integer.max, 1L))
      .synth_parametric(data, n, roles, strata)
    },
    bootstrap  = .synth_bootstrap(data, n, noise_level, num_cols),
    noise      = .synth_noise(data, n, noise_level, num_cols)
  ))

  out <- list(
    synthetic  = .plain_tibble(syn_df),
    real       = tibble::as_tibble(data),
    method     = method,
    n_original = n_orig,
    n_synthetic = n,
    variables  = vars,
    retains_real = retain_real
  )
  if (!retain_real) out$real <- NULL
  if (method == "parametric") out$roles <- roles
  structure(out, class = "synthetic_data")
}

#' Tibble holding the columns of `x` and nothing else
#'
#' Row names and attributes set on the input data frame are left behind,
#' and so are names on the elements of a column and column attributes the
#' type does not need, such as variable and value labels, which the
#' resampling methods would otherwise copy from the real rows.
#' @noRd
.plain_tibble <- function(x) {
  cols <- lapply(seq_along(x), function(j) {
    col <- x[[j]]
    if (is.null(dim(col))) names(col) <- NULL else rownames(col) <- NULL
    # S4 objects keep their slots as attributes, and list-based columns
    # (data frames, POSIXlt) need theirs, so only atomic S3 columns are cleaned
    if (is.atomic(col) && !isS4(col)) {
      needed <- c("class", "dim", "dimnames",
                  if (is.factor(col)) c("levels", "contrasts"),
                  if (inherits(col, "POSIXt")) "tzone",
                  if (inherits(col, c("difftime", "units"))) "units")
      for (a in setdiff(names(attributes(col)), needed)) attr(col, a) <- NULL
    }
    col
  })
  names(cols) <- names(x)
  tibble::as_tibble(cols)
}

#' Parametric method: latent Gaussian copula for mixed columns
#'
#' `roles` comes from `.copula_roles()`. Without strata the whole table is
#' one stratum. Returns the synthetic columns as a named list; the helpers
#' are in `copula.R`.
#' @noRd
.synth_parametric <- function(data, n, roles, strata = NULL) {
  vars <- names(data)
  n_orig <- nrow(data)
  cols <- lapply(seq_along(vars), function(j) data[[j]])
  in_strata <- vars %in% strata
  model <- which(!in_strata)
  kinds <- vapply(cols[model], .column_kind, character(1))
  work <- Map(.column_values, cols[model], kinds)
  whole <- vapply(seq_along(model), function(i) {
    roles[model[i]] %in% "continuous" &&
      all(work[[i]] == round(work[[i]]), na.rm = TRUE)
  }, logical(1))

  rows <- list(seq_len(n_orig))
  counts <- n
  stratified <- any(in_strata) && n_orig > 0L
  if (stratified) {
    groups <- .strata_rows(cols[in_strata], vars[in_strata])
    rows <- groups$rows
    sizes <- lengths(rows)
    if (any(sizes < 2L)) {
      single <- groups$labels[sizes < 2L]
      cli::cli_abort(c(
        "Every stratum needs at least two rows.",
        "x" = "{length(single)} strat{?um/a} with one row: {.val {single}}.",
        "i" = "Merge small strata, or name fewer columns in {.arg strata}."
      ))
    }
    if (any(sizes < 30L)) {
      small <- groups$labels[sizes < 30L]
      cli::cli_warn(c(
        paste(
          "{length(small)} strat{?um/a} with fewer than 30 rows:",
          "{.val {small}}."
        ),
        "i" = paste(
          "Estimates from so few rows are unstable, and the synthetic",
          "values stay close to the observed ones."
        )
      ))
    }
    counts <- as.vector(stats::rmultinom(1L, n, sizes))
  }

  pieces <- lapply(seq_along(rows), function(g) {
    .copula_table(lapply(work, function(v) v[rows[[g]]]), length(rows[[g]]),
                  roles[model], whole, counts[g])
  })

  out <- stats::setNames(vector("list", length(vars)), vars)
  for (i in seq_along(model)) {
    drawn <- unlist(lapply(pieces, function(piece) piece$values[[i]]),
                    use.names = FALSE)
    out[[model[i]]] <- .restore_column(drawn, cols[[model[i]]], kinds[i])
  }
  if (any(in_strata)) {
    # the stratum columns are constant within a stratum; the rows are then
    # shuffled so that the strata do not come in blocks
    from <- if (stratified) rep(groups$first, counts) else integer(0)
    for (j in which(in_strata)) out[[j]] <- cols[[j]][from]
    shuffle <- sample.int(n)
    out <- lapply(out, function(v) v[shuffle])
  }

  skipped <- unlist(lapply(seq_along(pieces), function(g) {
    pairs <- pieces[[g]]$skipped
    if (nrow(pairs) == 0L) return(character(0))
    label <- paste(vars[model][pairs[, 1L]], "~", vars[model][pairs[, 2L]])
    if (stratified) paste0(label, " (", groups$labels[g], ")") else label
  }))
  if (length(skipped) > 0L) {
    cli::cli_warn(c(
      paste(
        "The latent correlation of {length(skipped)} pair{?s} of columns",
        "could not be estimated and was set to 0: {.val {skipped}}."
      ),
      "i" = paste(
        "A pair needs 10 rows in which both columns are observed and",
        "neither is constant."
      )
    ))
  }
  change <- max(vapply(pieces, function(piece) piece$change, numeric(1)))
  if (change > 0.02) {
    largest <- format(round(change, 3), nsmall = 3)
    cli::cli_inform(c(
      paste(
        "A matrix of pairwise latent correlations was not positive",
        "definite and was replaced by a nearby correlation matrix."
      ),
      "i" = "Largest change of an entry: {largest}."
    ))
  }
  out
}

#' Whether a numeric column holds few distinct whole numbers
#'
#' Columns whose observed values are all whole numbers and that the
#' parametric method takes as ordinal: two distinct values, or at most 20
#' with on average at least 5 observations per value. Such columns, 0/1
#' indicators, counts and scores among them, are what the continuous noise
#' of the bootstrap and noise methods turns into non-integer values, some
#' of them below the smallest or above the largest observed value.
#' @noRd
.few_whole_values <- function(x) {
  seen <- x[!is.na(x)]
  identical(.column_role(x, "numeric"), "ordinal") &&
    all(seen == round(seen))
}

#' @noRd
.synth_bootstrap <- function(data, n, noise_level, num_cols) {
  idx <- sample(nrow(data), n, replace = TRUE)
  syn <- data[idx, , drop = FALSE]
  rownames(syn) <- NULL
  for (col in names(data)[num_cols]) {
    syn[[col]] <- syn[[col]] +
      rnorm(n, 0, noise_level * sd(data[[col]], na.rm = TRUE))
  }
  syn
}

#' @noRd
.synth_noise <- function(data, n, noise_level, num_cols) {
  idx <- sample(nrow(data), n, replace = TRUE)
  syn <- data[idx, , drop = FALSE]
  rownames(syn) <- NULL
  for (col in names(data)[num_cols]) {
    scale_param <- noise_level * sd(data[[col]], na.rm = TRUE)
    u <- runif(n, min = -0.5 + .Machine$double.eps,
                  max =  0.5 - .Machine$double.eps)
    noise <- -scale_param * sign(u) * log(1 - 2 * abs(u))
    syn[[col]] <- syn[[col]] + noise
  }
  syn
}

#' @export
print.synthetic_data <- function(x, ...) {
  cli::cli_h3("Synthetic data ({x$method})")
  cli::cli_text("{x$n_original} real -> {x$n_synthetic} synthetic records")
  cli::cli_text("Variables: {paste(x$variables, collapse = ', ')}")
  role_counts <- table(factor(x$roles, levels = c(
    "continuous", "ordinal", "nominal", "constant", "stratum"
  )))
  role_counts <- role_counts[role_counts > 0L]
  if (length(role_counts) > 0L) {
    shown <- paste(role_counts, names(role_counts), collapse = ", ")
    cli::cli_text("Column roles: {shown}")
  }
  if (is.null(x$real)) {
    cli::cli_text("Real data retained: no")
  } else {
    cli::cli_alert_warning(
      "Real data retained in {.code $real}: do not share this object as it is."
    )
  }
  invisible(x)
}
