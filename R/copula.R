# Latent Gaussian copula for mixed columns: the internal helpers of
# synthesize(method = "parametric").

# ---- bivariate normal distribution ---------------------------------------

#' Gauss-Legendre nodes and weights for the interval from -1 to 1
#'
#' Golub-Welsch: the nodes are the eigenvalues of the Jacobi matrix of the
#' Legendre polynomials, the weights twice the squared first components of
#' its eigenvectors.
#' @noRd
.gauss_legendre <- function(m) {
  i <- seq_len(m - 1L)
  off <- i / sqrt(4 * i^2 - 1)
  jacobi <- matrix(0, m, m)
  jacobi[cbind(i, i + 1L)] <- off
  jacobi[cbind(i + 1L, i)] <- off
  e <- eigen(jacobi, symmetric = TRUE)
  list(nodes = e$values, weights = 2 * e$vectors[1L, ]^2)
}

#' Standard bivariate normal distribution function
#'
#' P(X <= h, Y <= k) for correlation `rho` with `abs(rho) < 1`, for vectors
#' `h` and `k` of the same length and a single `rho`:
#'
#'   Phi2(h, k; rho) = pnorm(h) * pnorm(k) + 1 / (2 * pi) *
#'     integral from 0 to asin(rho) of
#'       exp(-(h^2 + k^2 - 2 * h * k * sin(t)) / (2 * cos(t)^2)) dt
#'
#' The integral is taken with a 48-point Gauss-Legendre rule. For an
#' infinite `h` or `k` the integrand is zero and the first term is the
#' exact value.
#' @noRd
.pbinorm <- function(h, k, rho, rule = .gauss_legendre(48L)) {
  out <- pnorm(h) * pnorm(k)
  finite <- is.finite(h) & is.finite(k)
  if (rho == 0 || !any(finite)) return(out)
  h <- h[finite]
  k <- k[finite]
  half <- asin(rho) / 2
  t <- half * (rule$nodes + 1)
  cos2 <- cos(t)^2
  exponent <- outer(h^2 + k^2, 1 / (2 * cos2)) - outer(h * k, sin(t) / cos2)
  out[finite] <- out[finite] +
    drop(exp(-exponent) %*% (rule$weights * half)) / (2 * pi)
  out
}

# ---- latent correlations --------------------------------------------------

#' Normal scores from average ranks
#' @noRd
.normal_scores <- function(x) {
  qnorm(rank(x) / (length(x) + 1))
}

#' Polychoric correlation of a two-way table of counts
#'
#' Two-step maximum likelihood (Olsson 1979): the thresholds are the normal
#' quantiles of the cumulative marginal proportions, and `rho` maximizes the
#' multinomial log-likelihood of the table, whose cell probabilities are
#' rectangle probabilities of the standard bivariate normal distribution
#' between the thresholds. `tab` must have at least two rows and two
#' columns and no empty row or column. A 2 x 2 table gives the tetrachoric
#' correlation.
#' @noRd
.polychoric <- function(tab, rule = .gauss_legendre(48L)) {
  nr <- nrow(tab)
  nc <- ncol(tab)
  total <- sum(tab)
  p_row <- cumsum(rowSums(tab))[-nr] / total
  p_col <- cumsum(colSums(tab))[-nc] / total
  h <- rep(qnorm(p_row), times = nc - 1L)
  k <- rep(qnorm(p_col), each = nr - 1L)
  seen <- tab > 0
  counts <- tab[seen]
  negative_loglik <- function(rho) {
    # distribution function on the grid of thresholds, with the limits
    # -Inf (first row and column) and Inf (last row and column)
    cdf <- matrix(0, nr + 1L, nc + 1L)
    cdf[2:nr, 2:nc] <- .pbinorm(h, k, rho, rule)
    cdf[2:nr, nc + 1L] <- p_row
    cdf[nr + 1L, 2:nc] <- p_col
    cdf[nr + 1L, nc + 1L] <- 1
    cell <- cdf[-1L, -1L] - cdf[-1L, -(nc + 1L)] -
      cdf[-(nr + 1L), -1L] + cdf[-(nr + 1L), -(nc + 1L)]
    -sum(counts * log(pmax(cell[seen], .Machine$double.xmin)))
  }
  stats::optimize(negative_loglik, c(-0.999, 0.999), tol = 1e-7)$minimum
}

#' Polyserial correlation of normal scores and category codes
#'
#' Two-step maximum likelihood (Olsson, Drasgow and Dorans 1982). The
#' scores are first standardized with their mean and their standard
#' deviation (divisor n), as the continuous variable of the two-step
#' estimator is: normal scores have a standard deviation below 1, which
#' would inflate the estimate in small samples. The thresholds are the
#' normal quantiles of the cumulative proportions of the ordinal column,
#' and `rho` maximizes the sum over rows of
#' log(pnorm((tau_k - rho z) / s) - pnorm((tau_{k-1} - rho z) / s)) with
#' s = sqrt(1 - rho^2), where k is the category of the row. `z` must not be
#' constant. `code` holds the categories 1 to `n_cat`, each of them at least
#' once.
#' @noRd
.polyserial <- function(z, code, n_cat) {
  z <- z - mean(z)
  z <- z / sqrt(mean(z^2))
  tau <- c(-Inf, qnorm(cumsum(tabulate(code, n_cat))[-n_cat] / length(code)),
           Inf)
  lower <- tau[code]
  upper <- tau[code + 1L]
  negative_loglik <- function(rho) {
    s <- sqrt(1 - rho^2)
    lo <- (lower - rho * z) / s
    hi <- (upper - rho * z) / s
    # an interval in the upper tail is mirrored into the lower tail, where
    # pnorm() keeps its relative accuracy
    flip <- lo > 0
    mirrored <- -hi[flip]
    hi[flip] <- -lo[flip]
    lo[flip] <- mirrored
    log_hi <- pnorm(hi, log.p = TRUE)
    log_lo <- pnorm(lo, log.p = TRUE)
    # log(pnorm(hi) - pnorm(lo)); an interval that has collapsed in floating
    # point would give -Inf, which optimize() cannot use
    -sum(pmax(log_hi + log1p(-exp(log_lo - log_hi)), -1e10))
  }
  stats::optimize(negative_loglik, c(-0.999, 0.999), tol = 1e-7)$minimum
}

#' Latent correlation matrix of the copula columns
#'
#' `cols` is a list of columns of equal length: the values of a continuous
#' column, the category codes of an ordinal one, `NA` where missing.
#' `roles` gives `"continuous"` or `"ordinal"` for each. Every entry is
#' estimated from the rows in which both columns are observed:
#' continuous with continuous by the Pearson correlation of the normal
#' scores, ordinal with continuous by `.polyserial()`, ordinal with ordinal
#' by `.polychoric()`. A pair with fewer than 10 such rows, or with a
#' column that is constant among them, keeps the entry 0 and is listed in
#' `skipped`, a two-column matrix of column positions.
#'
#' No random numbers are used.
#' @noRd
.latent_correlation <- function(cols, roles) {
  k <- length(cols)
  r <- diag(k)
  skipped <- matrix(integer(0), 0L, 2L)
  if (k < 2L) return(list(r = r, skipped = skipped))
  rule <- .gauss_legendre(48L)

  # scores of a continuous column, codes over the categories present for an
  # ordinal one; NULL if the column is constant
  prepare <- function(x, role) {
    if (role == "continuous") {
      if (min(x) == max(x)) return(NULL)
      return(list(z = .normal_scores(x)))
    }
    present <- sort(unique(x))
    if (length(present) < 2L) return(NULL)
    list(code = match(x, present), n_cat = length(present))
  }
  observed <- lapply(cols, function(x) !is.na(x))
  complete <- vapply(observed, all, logical(1))
  # a column without missing values is prepared once for all its pairs
  ready <- vector("list", k)
  for (j in which(complete)) ready[j] <- list(prepare(cols[[j]], roles[j]))

  for (i in seq_len(k - 1L)) {
    for (j in (i + 1L):k) {
      if (complete[i] && complete[j]) {
        n_pair <- length(cols[[i]])
        a <- ready[[i]]
        b <- ready[[j]]
      } else {
        keep <- observed[[i]] & observed[[j]]
        n_pair <- sum(keep)
        a <- if (n_pair >= 10L) prepare(cols[[i]][keep], roles[i])
        b <- if (n_pair >= 10L) prepare(cols[[j]][keep], roles[j])
      }
      if (n_pair < 10L || is.null(a) || is.null(b)) {
        skipped <- rbind(skipped, c(i, j))
        next
      }
      r[i, j] <- r[j, i] <- if (!is.null(a$z) && !is.null(b$z)) {
        cor(a$z, b$z)
      } else if (!is.null(a$z)) {
        .polyserial(a$z, b$code, b$n_cat)
      } else if (!is.null(b$z)) {
        .polyserial(b$z, a$code, a$n_cat)
      } else {
        counts <- tabulate((b$code - 1L) * a$n_cat + a$code,
                           a$n_cat * b$n_cat)
        .polychoric(matrix(counts, a$n_cat, b$n_cat), rule)
      }
    }
  }
  list(r = r, skipped = skipped)
}

#' Cholesky factor of a correlation matrix, repaired if necessary
#'
#' A matrix assembled from pairwise estimates need not be positive
#' definite. If it is not, its eigenvalues are raised to `floor` and the
#' result is rescaled to unit diagonal. `change` is the largest absolute
#' change of an entry, 0 if the matrix was used as it is.
#' @noRd
.correlation_factor <- function(r, floor = 1e-6) {
  upper <- tryCatch(chol(r), error = function(e) NULL)
  if (!is.null(upper)) return(list(chol = upper, change = 0))
  e <- eigen(r, symmetric = TRUE)
  fixed <- e$vectors %*% (pmax(e$values, floor) * t(e$vectors))
  scale <- 1 / sqrt(diag(fixed))
  fixed <- fixed * tcrossprod(scale)
  fixed <- (fixed + t(fixed)) / 2
  diag(fixed) <- 1
  list(chol = chol(fixed), change = max(abs(fixed - r)))
}

# ---- column types and roles ----------------------------------------------

#' How a column is handled: `"logical"`, `"numeric"`, `"character"`,
#' `"factor"`, `"time"` (Date, POSIXct, difftime), or `NA` if the
#' parametric method cannot handle it (lists, data frames, matrices, S4
#' objects, complex and raw vectors)
#' @noRd
.column_kind <- function(x) {
  if (isS4(x) || !is.atomic(x) || !is.null(dim(x))) return(NA_character_)
  if (is.factor(x)) return("factor")
  if (inherits(x, c("Date", "POSIXct", "difftime"))) return("time")
  switch(typeof(x),
    logical = "logical",
    integer = ,
    double = "numeric",
    character = "character",
    NA_character_
  )
}

#' Plain vector the copula works on
#'
#' Level codes of a factor, 0/1 for a logical column, the numbers behind a
#' date, date-time or time difference. Attributes are left behind.
#' @noRd
.column_values <- function(x, kind) {
  switch(kind,
    factor = as.integer(x),
    logical = as.integer(x),
    character = as.character(x),
    time = as.vector(unclass(x)),
    numeric = if (!is.object(x)) {
      as.vector(x)
    } else if (is.integer(x)) {
      as.integer(x)
    } else {
      as.numeric(x)
    }
  )
}

#' Inverse of `.column_values()`: `v` in the type and class of `like`
#'
#' A numeric column of a class not listed in `.column_kind()` comes back
#' as a plain integer or double vector.
#' @noRd
.restore_column <- function(v, like, kind) {
  switch(kind,
    factor = structure(
      as.integer(v), levels = levels(like),
      class = if (is.ordered(like)) c("ordered", "factor") else "factor"
    ),
    logical = as.logical(v),
    character = as.character(v),
    numeric = if (is.integer(like)) as.integer(v) else as.numeric(v),
    time = {
      v <- if (is.integer(like)) as.integer(v) else as.numeric(v)
      if (inherits(like, "POSIXct")) attr(v, "tzone") <- attr(like, "tzone")
      if (inherits(like, "difftime")) attr(v, "units") <- attr(like, "units")
      oldClass(v) <- oldClass(like)
      v
    }
  )
}

#' Role of one column under the parametric method
#'
#' Decided from the observed values: `"constant"` for one distinct value;
#' `"ordinal"` for logical columns, ordered factors, factors and character
#' columns with two values, and numbers, dates and times with two distinct
#' values or with at most 20 distinct values and at least 5 observations
#' per value on average; `"nominal"` for other factors and character
#' columns; `"continuous"` for other numbers, dates and times. `NA` if
#' nothing is observed.
#' @noRd
.column_role <- function(x, kind) {
  seen <- x[!is.na(x)]
  if (length(seen) == 0L) return(NA_character_)
  n_distinct <- length(unique(seen))
  if (n_distinct == 1L) return("constant")
  if (kind == "logical" || is.ordered(x) || n_distinct == 2L) {
    return("ordinal")
  }
  if (kind %in% c("factor", "character")) return("nominal")
  if (n_distinct <= 20L && length(seen) >= 5 * n_distinct) {
    return("ordinal")
  }
  "continuous"
}

#' Roles of all columns, after checking that each can be handled
#'
#' Columns named in `strata` get the role `"stratum"`; they are only copied,
#' so any vector will do for them.
#' @noRd
.copula_roles <- function(data, strata = NULL) {
  vars <- names(data)
  cols <- lapply(seq_along(vars), function(j) data[[j]])
  kinds <- vapply(cols, .column_kind, character(1))
  in_strata <- vars %in% strata
  copied <- in_strata & vapply(cols, function(x) {
    is.atomic(x) && is.null(dim(x))
  }, logical(1))

  unsupported <- is.na(kinds) & !copied
  if (any(unsupported)) {
    bad <- paste0(vars[unsupported], " (", vapply(
      cols[unsupported], function(x) class(x)[1L], character(1)
    ), ")")
    cli::cli_abort(c(
      paste(
        "The parametric method handles logical, numeric, character,",
        "factor, date, date-time and time-difference columns."
      ),
      "x" = "Column{?s} of another type: {.val {bad}}.",
      "i" = paste(
        "Convert or remove {cli::qty(length(bad))}{?it/them}, or use the",
        "bootstrap or noise method."
      )
    ))
  }

  roles <- rep("stratum", length(vars))
  roles[!in_strata] <- vapply(which(!in_strata), function(j) {
    .column_role(cols[[j]], kinds[j])
  }, character(1))
  unobserved <- vars[is.na(roles)]
  if (nrow(data) > 0L && length(unobserved) > 0L) {
    cli::cli_abort(c(
      "The parametric method draws every column from its observed values.",
      "x" = "No observed value in {.val {unobserved}}.",
      "i" = "Remove such columns, or use the bootstrap or noise method."
    ))
  }
  stats::setNames(roles, vars)
}

# ---- fitting and sampling -------------------------------------------------

#' Marginal distribution of one column within one table
#'
#' `role` is the role in the whole data. Within a stratum a column can
#' have a single value (`"constant"`) or none (`"unobserved"`).
#' @noRd
.fit_margin <- function(v, role) {
  seen <- v[!is.na(v)]
  if (length(seen) == 0L) return(list(role = "unobserved"))
  values <- sort(unique(seen), method = "radix")
  if (length(values) == 1L) return(list(role = "constant", values = values))
  if (role == "continuous") return(list(role = role, observed = seen))
  code <- match(v, values)
  freq <- tabulate(code, length(values))
  list(role = role, values = values, code = code,
       prob = freq / sum(freq), cum = cumsum(freq) / sum(freq))
}

#' Fit the copula to one table and draw `n_out` rows from it
#'
#' `work` holds the columns as returned by `.column_values()`, `roles` their
#' roles in the whole data and `whole` whether a continuous column has
#' whole numbers only. Random numbers are used in this order: the normal
#' deviates of the copula, the nominal columns from left to right, the
#' rows whose pattern of missing values is taken over.
#' @noRd
.copula_table <- function(work, n_in, roles, whole, n_out) {
  p <- length(work)
  margins <- lapply(seq_len(p), function(j) .fit_margin(work[[j]], roles[j]))
  fitted <- vapply(margins, function(m) m$role, character(1))
  cop <- which(fitted %in% c("continuous", "ordinal"))

  latent <- .latent_correlation(
    lapply(cop, function(j) {
      if (fitted[j] == "ordinal") margins[[j]]$code else work[[j]]
    }),
    fitted[cop]
  )
  values <- vector("list", p)
  change <- 0
  if (length(cop) > 0L) {
    root <- .correlation_factor(latent$r)
    change <- root$change
    z <- matrix(rnorm(n_out * length(cop)), n_out, length(cop)) %*%
      root$chol
    u <- pnorm(z)
    for (i in seq_along(cop)) {
      j <- cop[i]
      m <- margins[[j]]
      values[[j]] <- if (fitted[j] == "continuous") {
        drawn <- quantile(m$observed, probs = u[, i], type = 7,
                          names = FALSE)
        if (whole[j]) round(drawn) else drawn
      } else {
        # category whose interval of cumulative proportions contains u
        inner <- m$cum[-length(m$cum)]
        m$values[findInterval(u[, i], inner, left.open = TRUE) + 1L]
      }
    }
  }
  for (j in which(fitted == "nominal")) {
    m <- margins[[j]]
    values[[j]] <- m$values[sample.int(length(m$values), n_out,
                                       replace = TRUE, prob = m$prob)]
  }
  for (j in which(fitted == "constant")) {
    values[[j]] <- rep(margins[[j]]$values, n_out)
  }
  for (j in which(fitted == "unobserved")) values[[j]] <- rep(NA, n_out)

  # each synthetic row takes the pattern of missing values of one real row
  incomplete <- which(fitted != "unobserved" &
                        vapply(work, anyNA, logical(1)))
  if (length(incomplete) > 0L && n_out > 0L) {
    from <- sample.int(n_in, n_out, replace = TRUE)
    for (j in incomplete) values[[j]][is.na(work[[j]])[from]] <- NA
  }

  skipped <- latent$skipped
  skipped[] <- cop[skipped]
  list(values = values, skipped = skipped, change = change)
}

#' Rows of each stratum, in order of first appearance, with a label
#'
#' A missing value is a value like any other, so it forms its own stratum.
#' @noRd
.strata_rows <- function(cols, vars) {
  id <- rep(1, length(cols[[1L]]))
  for (x in cols) {
    part <- match(x, unique(x))
    id <- (id - 1) * max(part) + part
    id <- match(id, unique(id))
  }
  rows <- unname(split(seq_along(id), id))
  first <- vapply(rows, function(r) r[1L], integer(1))
  labels <- do.call(paste, c(lapply(seq_along(cols), function(j) {
    paste0(vars[j], " = ", as.character(cols[[j]][first]))
  }), sep = ", "))
  list(rows = rows, first = first, labels = labels)
}
