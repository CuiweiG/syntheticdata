# Structural, general-utility and copying diagnostics of
# validate_synthetic(). Column roles and latent correlations come from the
# helpers of the parametric method in R/copula.R, so that the diagnostics
# and the synthesizer describe a column in the same way.

# ---- comparable values ---------------------------------------------------

#' Values of one column in a form that two tables can be compared in
#'
#' Numbers, dates, date-times and time differences become plain numbers;
#' every other column becomes a character vector, so that a factor and a
#' character column with the same labels agree. Values are compared
#' exactly: two numbers that differ in their last binary digit are two
#' values.
#' @noRd
.comparable <- function(x) {
  if (is.factor(x)) return(as.character(x))
  if (is.numeric(x) || inherits(x, c("Date", "POSIXct", "difftime"))) {
    return(as.numeric(unclass(x)))
  }
  as.character(x)
}

#' Codes of two columns over the values seen in either of them
#'
#' A missing value is a value of its own and matches a missing value, so a
#' difference in the rate of missing values is a difference between the two
#' distributions.
#' @noRd
.category_codes <- function(x, y) {
  vx <- .comparable(x)
  vy <- .comparable(y)
  values <- unique(c(vx, vy))
  list(x = match(vx, values), y = match(vy, values), n = length(values))
}

# ---- total variation distance ---------------------------------------------

#' Total variation distance between the marginal of a column in two tables
#'
#' Half the sum, over the values seen in either table, of the absolute
#' difference of the two shares. `NaN` if a table has no rows.
#' @noRd
.tvd <- function(real_col, syn_col) {
  code <- .category_codes(real_col, syn_col)
  p <- tabulate(code$x, code$n) / length(code$x)
  q <- tabulate(code$y, code$n) / length(code$y)
  sum(abs(p - q)) / 2
}

#' Total variation distance between the two-way tables of a pair of columns
#'
#' Cells are numbered as doubles, because the product of the numbers of
#' categories of the two columns can pass the largest integer; doubles hold
#' whole numbers up to 2^53 exactly. Only cells that one of the tables uses
#' are counted, which is enough: a cell that neither uses adds nothing.
#' @noRd
.pair_tvd <- function(real_1, syn_1, real_2, syn_2) {
  a <- .category_codes(real_1, syn_1)
  b <- .category_codes(real_2, syn_2)
  cell_real <- (as.double(a$x) - 1) * b$n + b$x
  cell_syn <- (as.double(a$y) - 1) * b$n + b$y
  cells <- unique(c(cell_real, cell_syn))
  p <- tabulate(match(cell_real, cells), length(cells)) / length(cell_real)
  q <- tabulate(match(cell_syn, cells), length(cells)) / length(cell_syn)
  sum(abs(p - q)) / 2
}

# ---- copied rows ----------------------------------------------------------

#' Plain vectors behind the columns of a table, one value per row
#'
#' A matrix column gives one vector per column of the matrix, a
#' data-frame column the vectors behind its own columns, and a complex
#' column its real and imaginary parts, so that two rows are compared
#' exactly on every value they hold. `shape` gives the number of vectors
#' behind each column. `unusable` names the columns whose values cannot be
#' compared exactly: list columns, S4 objects and arrays of more than two
#' dimensions.
#' @noRd
.row_vectors <- function(tbl) {
  vectors <- list()
  shape <- integer(length(tbl))
  unusable <- character(0)
  for (j in seq_along(tbl)) {
    x <- tbl[[j]]
    parts <- if (isS4(x)) {
      NULL
    } else if (is.data.frame(x)) {
      inner <- .row_vectors(x)
      if (length(inner$unusable) == 0L) inner$vectors
    } else if (is.complex(x) && length(dim(x)) < 2L) {
      list(Re(x), Im(x))
    } else if (inherits(x, "POSIXlt") ||
               (is.atomic(x) && length(dim(x)) < 2L)) {
      list(x)
    } else if (is.atomic(x) && length(dim(x)) == 2L) {
      inner <- lapply(seq_len(ncol(x)), function(k) {
        .row_vectors(list(x[, k]))$vectors
      })
      c(list(), unlist(inner, recursive = FALSE))
    }
    if (is.null(parts)) {
      unusable <- c(unusable, names(tbl)[j])
    } else {
      vectors <- c(vectors, parts)
      shape[j] <- length(parts)
    }
  }
  list(vectors = vectors, shape = shape, unusable = unusable)
}

#' Why the rows of two tables cannot be compared exactly, or `NULL`
#' @noRd
.row_problem <- function(real, syn) {
  a <- .row_vectors(real)
  b <- .row_vectors(syn)
  quoted <- function(v) paste0("\"", v, "\"", collapse = ", ")
  unusable <- unique(c(a$unusable, b$unusable))
  if (length(unusable) > 0L) {
    return(paste0(
      "the values of column", if (length(unusable) > 1L) "s", " ",
      quoted(unusable), " cannot be compared exactly"
    ))
  }
  if (length(a$shape) != length(b$shape)) {
    return("the two tables have different columns")
  }
  differ <- names(real)[a$shape != b$shape]
  if (length(differ) > 0L) {
    return(paste0(
      "column", if (length(differ) > 1L) "s", " ", quoted(differ),
      if (length(differ) > 1L) " have" else " has",
      " a different shape in the two tables"
    ))
  }
  NULL
}

#' One key per row, equal exactly when two rows hold the same values
#'
#' The two tables hold the same columns in the same order. Each vector
#' behind the columns is coded over the values of both tables, so that the
#' keys of the two tables can be compared. `NULL` when `.row_problem()`
#' finds that the rows cannot be compared exactly.
#' @noRd
.row_keys <- function(real, syn) {
  if (!is.null(.row_problem(real, syn))) return(NULL)
  a <- .row_vectors(real)$vectors
  b <- .row_vectors(syn)$vectors
  if (length(a) == 0L) {
    return(list(real = rep("", nrow(real)), syn = rep("", nrow(syn))))
  }
  codes <- lapply(seq_along(a), function(j) .category_codes(a[[j]], b[[j]]))
  paste_keys <- function(part) {
    do.call(paste, c(lapply(codes, `[[`, part), sep = "\r"))
  }
  list(real = paste_keys("x"), syn = paste_keys("y"))
}

#' Share of synthetic rows that hold the values of a real row
#'
#' `NA` when the rows cannot be compared exactly.
#' @noRd
.identical_row_share <- function(real, syn) {
  keys <- .row_keys(real, syn)
  if (is.null(keys)) return(NA_real_)
  sum(keys$syn %in% keys$real) / nrow(syn)
}

#' Share of real rows that another real row repeats
#'
#' Both copies of a repeated row are counted, so a table of two identical
#' rows gives 1. `NA` when the rows cannot be compared exactly.
#' @noRd
.duplicate_row_share <- function(real) {
  keys <- .row_keys(real, real[0, , drop = FALSE])
  if (is.null(keys)) return(NA_real_)
  repeated <- duplicated(keys$real) | duplicated(keys$real, fromLast = TRUE)
  sum(repeated) / nrow(real)
}

# ---- propensity mean squared error ---------------------------------------

#' How one column enters the propensity model
#'
#' `"number"` for numbers, dates, date-times and time differences,
#' `"logical"` for logical columns and `"category"` for factors and
#' character columns. A column of a type the model frame cannot take gives
#' `NA`, and so does a column that is a number in one table and a category
#' in the other.
#' @noRd
.propensity_kind <- function(real_col, syn_col) {
  kinds <- c(.column_kind(real_col), .column_kind(syn_col))
  if (anyNA(kinds)) return(NA_character_)
  numbers <- c("numeric", "time")
  if (all(kinds %in% numbers)) return("number")
  if (all(kinds == "logical")) return("logical")
  if (any(kinds %in% numbers) || any(kinds == "logical")) {
    return(NA_character_)
  }
  "category"
}

#' Logistic model of membership in the synthetic table
#'
#' Every column enters as a main effect: numbers, dates and times as
#' numbers, logical columns as 0 and 1, factors and character columns as
#' the dummy variables of the levels seen in either table. Columns are
#' renamed, so that a name that is not a syntactic R name is no obstacle.
#' Rows with a missing value are left out, as they are by the other
#' model-based metrics of the package. A column with a single value in the
#' remaining rows of both tables together is left out of the model, as
#' `synthpop::utility.gen()` leaves it out: it cannot separate the tables,
#' and `glm()` cannot take a factor with one level.
#' @noRd
.fit_propensity <- function(real, syn) {
  vars <- names(real)
  kinds <- vapply(vars, function(v) {
    .propensity_kind(real[[v]], syn[[v]])
  }, character(1))
  failed <- function(reason, n = 0L, status = "not_estimable") {
    list(fit = NULL, status = status, reason = reason, n = as.integer(n))
  }
  if (anyNA(kinds)) {
    return(failed(paste0(
      "the propensity model cannot take column ",
      paste0("\"", vars[is.na(kinds)], "\"", collapse = ", ")
    )))
  }
  cols <- lapply(vars, function(v) {
    r <- real[[v]]
    s <- syn[[v]]
    switch(kinds[[v]],
      number = c(as.numeric(unclass(s)), as.numeric(unclass(r))),
      logical = c(as.integer(s), as.integer(r)),
      category = factor(c(as.character(s), as.character(r)))
    )
  })
  names(cols) <- paste0("x", seq_along(vars))
  frame <- as.data.frame(cols, optional = TRUE, stringsAsFactors = FALSE)
  frame$y <- c(rep(1L, nrow(syn)), rep(0L, nrow(real)))
  complete <- stats::complete.cases(frame)
  if (!any(complete & frame$y == 1L) || !any(complete & frame$y == 0L)) {
    return(failed("no complete records in the real or the synthetic table",
                  sum(complete)))
  }
  frame <- frame[complete, , drop = FALSE]
  single <- vapply(frame[names(cols)], function(x) length(unique(x)) < 2L,
                   logical(1))
  frame <- frame[c(names(cols)[!single], "y")]
  fit <- tryCatch(
    suppressWarnings(glm(y ~ ., data = frame, family = binomial(),
                         control = list(maxit = 200L))),
    error = function(e) conditionMessage(e)
  )
  if (is.character(fit)) return(failed(fit, sum(complete), "failed"))
  list(fit = fit, status = "ok", reason = NA_character_, n = length(fit$y))
}

#' Propensity mean squared error and its ratio to the null expectation
#'
#' Snoke, Raab, Nowok, Dibben and Slavkovic (2018): the real and synthetic
#' tables are stacked, a logistic model of membership is fitted, and
#' `pmse` is the mean over the stacked rows of the squared distance of the
#' fitted probability from `c`, the share of synthetic rows. When the
#' synthetic rows are drawn from the real table itself, as a resample or
#' from a correct model fitted to it, the expectation of `pmse` is
#' `(k - 1) * (1 - c)^2 * c / n` for a logistic model with `k` estimated
#' coefficients and `n` stacked rows, so the ratio of the two is 1 on
#' average. Two tables drawn independently from one distribution give
#' `1 / (1 - c)` on average instead, because the sampling noise of the
#' real table then counts as well. Coefficients that the fit could not
#' estimate do not count toward `k`.
#' @noRd
.pmse <- function(real, syn) {
  prop <- .fit_propensity(real, syn)
  if (is.null(prop$fit)) {
    return(list(pmse = NA_real_, ratio = NA_real_, expected = NA_real_,
                k = NA_integer_, n = prop$n, status = prop$status,
                reason = prop$reason, ratio_status = prop$status,
                ratio_reason = prop$reason))
  }
  fit <- prop$fit
  score <- stats::predict(fit, type = "response")
  y <- fit$y
  total <- length(y)
  share <- sum(y == 1) / total
  k <- sum(!is.na(stats::coef(fit)))
  value <- sum((score - share)^2) / total
  expected <- (k - 1) * (1 - share)^2 * share / total
  out <- list(pmse = value, ratio = value / expected, expected = expected,
              k = k, n = total, status = "ok", reason = NA_character_,
              ratio_status = "ok", ratio_reason = NA_character_)
  if (k < 2L) {
    out$ratio <- NA_real_
    out$ratio_status <- "not_estimable"
    out$ratio_reason <- "the propensity model has only an intercept"
  }
  out
}

# ---- roles ----------------------------------------------------------------

#' Role of every column, as the parametric method decides it
#'
#' Decided from the real column, so that both tables are described in the
#' same way: `"continuous"`, `"ordinal"`, `"nominal"`, `"constant"`, or
#' `NA` for a column with no observed value or of a type these diagnostics
#' cannot read.
#' @noRd
.diagnostic_roles <- function(real) {
  vapply(real, function(x) {
    kind <- .column_kind(x)
    if (is.na(kind)) return(NA_character_)
    .column_role(x, kind)
  }, character(1))
}

#' Role of every column within one table, for choosing the estimator
#'
#' Which columns carry an ordering comes from the real table; whether a
#' column is read as ordinal or as continuous comes from the table at hand,
#' because the polychoric estimator costs one bivariate normal probability
#' per cell of the two-way table. A column that the synthesis has turned
#' into a continuous one, as the noise method turns a score into one, is
#' therefore read with normal scores. Both are estimates of the same latent
#' correlation.
#' @noRd
.measurement_roles <- function(tbl, roles, kinds) {
  out <- roles
  for (j in which(roles %in% c("continuous", "ordinal"))) {
    own <- .column_role(tbl[[j]], kinds[j])
    out[j] <- if (is.na(own) || own == "constant") {
      "constant"
    } else if (own == "nominal") {
      "ordinal"
    } else {
      own
    }
  }
  out
}

# ---- pairwise association --------------------------------------------------

#' Positions of every pair out of `k`, the first position running slowest
#' @noRd
.pair_index <- function(k) {
  first <- rep(seq_len(k - 1L), times = rev(seq_len(k - 1L)))
  second <- unlist(lapply(seq_len(k - 1L), function(i) (i + 1L):k))
  list(first = first, second = second)
}

#' Latent correlation of every pair of ordered columns, in both tables
#'
#' The estimators are those of the parametric method: the Pearson
#' correlation of normal scores for two continuous columns, the polyserial
#' correlation for an ordinal with a continuous column, and the polychoric
#' correlation for two ordinal columns. `measure` names the estimator the
#' real table used. A pair with fewer than ten rows in which both columns
#' are observed, or with a column that is constant in one of the tables,
#' has no value.
#'
#' The categories of a factor are put in the order of the levels of the
#' real column, in both tables, as the parametric method orders them; a
#' synthetic value that is not one of those levels counts as missing.
#' Other columns are ordered by their values.
#' @noRd
.association_pairs <- function(real, syn, roles, kinds) {
  pick <- which(roles %in% c("continuous", "ordinal"))
  if (length(pick) < 2L || nrow(real) == 0L || nrow(syn) == 0L) return(NULL)
  vars <- names(real)[pick]
  side <- function(tbl) {
    mroles <- .measurement_roles(tbl[pick], roles[pick], kinds[pick])
    cols <- lapply(seq_along(pick), function(i) {
      like <- real[[pick[i]]]
      v <- if (is.factor(like)) {
        match(as.character(tbl[[pick[i]]]), levels(like))
      } else {
        .comparable(tbl[[pick[i]]])
      }
      if (mroles[i] == "continuous") as.numeric(v) else v
    })
    out <- .latent_correlation(cols, mroles)
    out$roles <- mroles
    out
  }
  a <- side(real)
  b <- side(syn)
  gone <- function(fit, i, j) {
    any(fit$skipped[, 1L] == i & fit$skipped[, 2L] == j)
  }
  name_of <- c(continuous = "normal scores", ordinal = "polychoric")
  grid <- .pair_index(length(pick))
  first <- grid$first
  second <- grid$second
  measure <- vapply(seq_along(first), function(m) {
    pair_roles <- a$roles[c(first[m], second[m])]
    if (any(pair_roles == "constant")) {
      NA_character_
    } else if (pair_roles[1L] == pair_roles[2L]) {
      unname(name_of[pair_roles[1L]])
    } else {
      "polyserial"
    }
  }, character(1))
  usable <- !vapply(seq_along(first), function(m) {
    gone(a, first[m], second[m]) || gone(b, first[m], second[m])
  }, logical(1))
  value <- function(fit) {
    ifelse(usable, fit$r[cbind(first, second)], NA_real_)
  }
  real_value <- value(a)
  syn_value <- value(b)
  tibble::tibble(column_1 = vars[first], column_2 = vars[second],
                 measure = measure, real = real_value,
                 synthetic = syn_value,
                 difference = syn_value - real_value)
}

#' Two-way total variation distance of every pair of categorical columns
#'
#' `real` and `synthetic` are `NA`, because a distance has no value on
#' either side; `difference` is the distance itself.
#' @noRd
.tvd_pairs <- function(real, syn, roles) {
  pick <- which(roles %in% c("nominal", "ordinal", "constant"))
  if (length(pick) < 2L || nrow(real) == 0L || nrow(syn) == 0L) return(NULL)
  vars <- names(real)[pick]
  grid <- .pair_index(length(pick))
  first <- grid$first
  second <- grid$second
  distance <- vapply(seq_along(first), function(m) {
    one <- pick[first[m]]
    two <- pick[second[m]]
    .pair_tvd(real[[one]], syn[[one]], real[[two]], syn[[two]])
  }, numeric(1))
  tibble::tibble(column_1 = vars[first], column_2 = vars[second],
                 measure = "two-way TVD", real = NA_real_,
                 synthetic = NA_real_, difference = distance)
}

#' Empty tibbles of the shape the details carry
#' @noRd
.empty_details <- function(part) {
  if (part == "variables") {
    return(tibble::tibble(column = character(0), role = character(0),
                          measure = character(0), value = numeric(0)))
  }
  tibble::tibble(column_1 = character(0), column_2 = character(0),
                 measure = character(0), real = numeric(0),
                 synthetic = numeric(0), difference = numeric(0))
}
