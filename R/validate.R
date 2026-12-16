#' Validate synthetic data quality
#'
#' Computes utility and privacy metrics comparing synthetic data
#' to the original real dataset.
#'
#' @param x A `synthetic_data` object from [synthesize()].
#' @param metrics Character vector of groups of metrics:
#'   * `"distributional"`: KS statistic per numeric column and total
#'     variation distance per categorical or discrete column.
#'   * `"correlation"`: Frobenius norm of the difference between the real
#'     and synthetic correlation matrices, divided by `p^2`; the largest
#'     difference of a single pair's association; the largest two-way
#'     total variation distance.
#'   * `"discriminative"`: in-sample AUC of a real-versus-synthetic
#'     logistic regression.
#'   * `"utility"`: propensity mean squared error and its ratio to the
#'     value expected when the synthetic records are drawn from the real
#'     table itself.
#'   * `"privacy"`: nearest-neighbor distance ratio, the share of
#'     synthetic records that hold the values of a real record, and the
#'     share of real records that the real table repeats.
#' @param real The real data to compare against. Needed only if `x`
#'   was created with `retain_real = FALSE`; columns are matched by
#'   name.
#' @param seed Random seed for the records sampled by the
#'   nearest-neighbor metric: `NULL` or a single whole number. If
#'   non-NULL, the result does not depend on where the RNG stream stands
#'   at the time of the call, and the RNG state is restored afterward.
#'   The generator selected with [RNGkind()] still matters. With `NULL`
#'   the current RNG stream is used and advanced.
#'
#' @return A `synthetic_validation` object (tibble) with one row per
#'   metric and columns:
#'   * `metric`, `value`, `interpretation`;
#'   * `status`: `"ok"`, `"failed"` (a model fit raised an error) or
#'     `"not_estimable"` (the metric is undefined for these data);
#'   * `reason`: why a metric was not estimated, otherwise `NA`;
#'   * `n`: number of records the value rests on (real records for the
#'     KS statistic and the structural metrics, complete real records for
#'     the correlation difference, rows used in the classifier or
#'     propensity fit, sampled records per side for the distance ratio,
#'     synthetic records for `identical_row_share` and real records for
#'     `real_duplicate_share`).
#'
#'   A metric that could not be computed has `value = NA` and
#'   `interpretation = "Not estimated"`, never a label such as
#'   `"Indistinguishable"`. A metric for which no published threshold is
#'   known carries the label `"-"` and is printed without one.
#'
#'   The `"details"` attribute holds two tibbles behind the summary rows:
#'   * `variables`: one row per column and measure, with `column`, `role`,
#'     `measure` (`"KS"` or `"total variation"`) and `value`.
#'   * `pairs`: one row per pair of columns and measure, with `column_1`,
#'     `column_2`, `measure`, `real`, `synthetic` and `difference`. For a
#'     distance (`"two-way TVD"`) there is no value on either side:
#'     `real` and `synthetic` are `NA` and `difference` is the distance.
#'
#'   Both tibbles hold only the rows of the groups that `metrics` asked
#'   for, and are empty when no group needs them.
#'
#' @details
#' Utility metrics assess how well the synthetic data preserves
#' statistical properties. The privacy metrics are heuristic diagnostics
#' of how close the synthetic records are to the real ones, not an
#' estimate of the probability that a person can be re-identified.
#'
#' The words in `interpretation`, such as "Good fidelity", "Excellent" or
#' "Indistinguishable", are reading aids only: fixed thresholds on the
#' value, not tests. None of them says that a table is fit for a purpose
#' or safe to share.
#'
#' Each column is given the role the parametric method of [synthesize()]
#' would give it, decided from the real table: `"continuous"`,
#' `"ordinal"` (a logical column, an ordered factor, any column with two
#' values, or a number, date or time with at most 20 distinct values and
#' on average at least 5 records per value), `"nominal"` (another factor
#' or character column) or `"constant"`. "Categorical or discrete" below
#' means a column whose role is `"nominal"`, `"ordinal"` or `"constant"`.
#' A numeric column with few distinct values is therefore read twice, once
#' as a number and once as a set of categories.
#'
#' `ks_statistic_mean` is the mean Kolmogorov-Smirnov statistic over the
#' numeric columns and `tvd_mean` the mean total variation distance over
#' the categorical and discrete columns: half the sum, over the values
#' seen in either table, of the absolute difference of the two shares. A
#' missing value counts as a value of its own, so a difference in the rate
#' of missing values shows up in the distance; the KS statistic instead
#' leaves missing values out.
#'
#' `correlation_diff` is the Frobenius norm of the difference between the
#' real and synthetic correlation matrices of the numeric columns,
#' divided by `p^2`, where `p` is the number of numeric columns. Its
#' labels use fixed thresholds (0.05 and 0.1), so they become more
#' lenient as columns are added.
#'
#' `correlation_max_diff` is the largest absolute difference of a single
#' pair's association, so that one badly reproduced pair cannot hide in
#' an average. It does not use the correlations of `correlation_diff`: the
#' association of a pair is the correlation of the latent normal variables
#' behind the two columns, which the parametric method fits and which a
#' Pearson correlation of discrete values understates. It is estimated by
#' the Pearson correlation of normal scores for two continuous columns, by
#' the polyserial correlation for an ordinal with a continuous column, and
#' by the polychoric correlation for two ordinal columns; the `measure`
#' column of the pair details names the estimator the real table used.
#' The categories of a factor are taken in the order of its levels in the
#' real table, in both tables, as [synthesize()] takes them.
#' Which of the three is used depends on the number of distinct values a
#' column has in the table at hand, so it can differ between the two
#' tables when the synthesis has changed that number, as the noise method
#' does; all three estimate the same latent correlation. An unordered
#' categorical column carries no ordering, so a pair that holds one has no
#' correlation and is not covered by this row.
#'
#' `pair_tvd_max` is the largest total variation distance between the
#' two-way tables of a pair of categorical or discrete columns. It covers
#' the pairs of an unordered column with another categorical or discrete
#' column, which `correlation_max_diff` leaves out, and reads any
#' difference in a joint distribution, not only a monotone one. A pair of
#' an unordered column with a continuous one is covered by neither row.
#'
#' `pmse` is the propensity score mean squared error of Snoke et al.
#' (2018), computed from a logistic model of membership in which every
#' column is a main effect and nothing else: the two tables are stacked,
#' the model is fitted, and `pmse` is the mean over the stacked rows of the
#' squared distance between the fitted probability and `c`, the share of
#' synthetic rows. With main effects only, the model can use differences
#' in the means of numeric columns and in the shares of categories, but
#' not in spread or in the association between columns: two tables with
#' the same means and shares give a fit with the intercept alone and a
#' `pmse` of 0, whatever their associations. `pmse` therefore cannot see a
#' change in the association between columns; `correlation_max_diff` and
#' `pair_tvd_max` look at pairs.
#' `pmse_ratio` divides it by `(k - 1) * (1 - c)^2 * c / n` for a model
#' with `k` estimated coefficients and `n` stacked rows. That is the
#' expectation of `pmse` when the synthetic records are drawn from the
#' real table itself, as a resample or from a correct model fitted to it,
#' so the ratio is then 1 on average: over five simulated designs in which
#' the synthetic table was a resample of the real records, it averaged
#' 1.01 to 1.04. Two tables drawn independently from one distribution do
#' not give 1, because the sampling noise of the real table then counts as
#' well: their ratio averages about `1 / (1 - c)`, 2 for tables of equal
#' size (1.99 over 1,000 simulated pairs of normal tables of 200 rows). A
#' larger ratio means the model can tell the two tables apart. Neither row
#' carries a verdict word, because no published threshold separates an
#' acceptable ratio from a poor one.
#' Rows with a missing value are left out of the fit, and a column with a
#' single value in the rows of the fit is left out of the model. On tables
#' without missing values both values agree with
#' `synthpop::utility.gen(method = "logit", maxorder = 0)` apart from a
#' few cases, which the vignette lists
#' (`vignette("introduction", package = "syntheticdata")`).
#'
#' `identical_row_share` is the share of synthetic records that hold the
#' values of some real record, compared exactly over all columns; a matrix
#' or data-frame column is compared on each of its own columns, and a
#' complex column on its real and imaginary parts. It is reported next to
#' `real_duplicate_share`, the share of real records that the real table
#' itself repeats, because a table whose records repeat can be reproduced
#' without copying anything: a synthetic record that matches a real one is
#' only evidence of copying when the real table does not hand out that
#' combination of values freely.
#'
#' `discriminative_auc` is the in-sample AUC of a main-effects logistic
#' regression of real versus synthetic rows. It is labeled
#' "Indistinguishable" when `abs(value - 0.5) < 0.05`, "Acceptable" when
#' `abs(value - 0.5) < 0.1` and "Distinguishable" otherwise. It detects
#' differences in means much better than differences in spread or
#' dependence, and its labels depend on the numbers of rows and columns.
#' When the means are equal, tables that differ in skewness can still
#' score away from 0.5, on either side, however large they are: a single
#' standard lognormal column against a normal column with the same mean
#' and standard deviation scores about 0.46 or 0.54.
#' `membership_inference_acc` in [privacy_risk()], from the same
#' classifier, scores about 0.40 or 0.60 for that column, but for normal
#' columns that differ only in their means the AUC is further from 0.5.
#'
#' `nn_distance_ratio` divides the median distance from a synthetic record
#' to the nearest real record by the median distance from a real record to
#' the nearest other real record, on numeric columns scaled to unit
#' variance and at most 200 sampled records per side. Its three bands are
#' calibrated, and are the same in [privacy_risk()]: a synthetic table
#' drawn independently of the real one, from the same distribution, was
#' simulated 100,000 times over five shapes of distribution, 1 to 10
#' columns and 50 to 2,000 records, with the 200 sampled records per side
#' of this function. The median ratio was 1.00 and the pooled 5 percent
#' point 0.79, which rounds to the upper edge, 0.8; about 0.2 percent of
#' the ratios fell below the lower edge, 0.5 (0.16 percent, with a
#' simulation standard error of 0.01 percent). The bands are `"typical of
#' independent synthesis"` from 0.8 up, `"closer than independent
#' synthesis"` from 0.5, `"very close to the real records"` below. The
#' lower tail of the simulation depends on the shape of the table, from a
#' 5 percent point of 0.54 for one column and 50 records to 0.94 for ten
#' columns and 2,000, so a value in the middle band is weak evidence on a
#' narrow or short table. [privacy_risk()] samples the records in the same
#' way, so with the same `seed` the two functions report the same ratio
#' and the same band. Without a seed they do so when the two tables hold
#' the same number of records, at most 200, because every record is then
#' used.
#'
#' No band says that the data are private. Duplicated or near-identical
#' real records, and coarse or discrete columns, shrink the real-to-real
#' reference distance and inflate the ratio, so a ratio in the top band,
#' or far above it, is no evidence that records were not copied. Of these
#' cases, only a reference distance of zero is reported as not estimable.
#' `identical_row_share` counts the synthetic records that match a real
#' record exactly; a record copied with noise added, as the bootstrap
#' method makes it, does not match and is not counted.
#'
#' The distance ratio is undefined, and reported as not estimable, when
#' duplicated real records make its denominator zero, when numeric columns
#' have missing or infinite values or when the distances overflow. The
#' correlation difference is not estimable when a numeric column is
#' constant or has infinite values or when one of the tables has fewer
#' than two complete records, and the KS statistic when a numeric column
#' has no observed values in one of the tables. `correlation_max_diff` is
#' not estimable when every pair has fewer than ten records in which both
#' columns are observed or a column that is constant in one of the tables.
#' `identical_row_share` and `real_duplicate_share` are not estimable, with
#' `n = 0`, when a column holds values that cannot be compared exactly (a
#' list column, an S4 object or an array of more than two dimensions), and
#' `identical_row_share` also when a column has a different shape in the
#' two tables, such as a matrix column with a different number of columns.
#' A requested metric that needs numeric columns is listed as not
#' estimable, with `n = 0`, when the table has none, and so is the
#' correlation difference when it has fewer than two, `tvd_mean` when the
#' table has no categorical or discrete column, `correlation_max_diff` and
#' `pair_tvd_max` when it has fewer than two columns of the kind they
#' need, and every row that rests on the synthetic table when that table
#' has no records.
#'
#' @references
#' Snoke J, Raab GM, Nowok B, Dibben C, Slavkovic A (2018). General and
#' specific utility measures for synthetic data. \emph{Journal of the
#' Royal Statistical Society A}, 181(3):663--688.
#' \doi{10.1111/rssa.12358}
#'
#' @examples
#' set.seed(42)
#' real <- data.frame(age = rnorm(100, 65, 10), sbp = rnorm(100, 130, 20))
#' syn <- synthesize(real, seed = 42)
#' val <- validate_synthetic(syn, seed = 1)
#' val
#'
#' # which column or pair is behind a summary row
#' attr(val, "details")$variables
#' attr(val, "details")$pairs
#'
#' @export
validate_synthetic <- function(x,
                               metrics = c("distributional", "correlation",
                                           "discriminative", "utility",
                                           "privacy"),
                               real = NULL, seed = NULL) {
  if (!inherits(x, "synthetic_data"))
    cli::cli_abort("{.arg x} must be a {.cls synthetic_data} object.")

  metrics <- match.arg(metrics, several.ok = TRUE)
  seed <- .validate_seed(seed)
  real <- .resolve_real(x, real)
  syn  <- x$synthetic
  num_cols <- vapply(real, is.numeric, logical(1))
  num_names <- names(real)[num_cols]
  # roles come from the real table and are those of the parametric method
  kinds <- vapply(real, .column_kind, character(1))
  roles <- .diagnostic_roles(real)
  cat_names <- names(real)[roles %in% c("nominal", "ordinal", "constant")]
  ordered_names <- names(real)[roles %in% c("continuous", "ordinal")]
  no_records <- nrow(real) == 0L || nrow(syn) == 0L
  row <- function(...) .metric_row(..., label_col = "interpretation")
  # a metric that the column layout rules out is listed, not dropped
  ruled_out <- function(metric, reason) {
    row(metric, NA_real_, NA_character_, n = 0L, status = "not_estimable",
        reason = reason)
  }
  # a row whose value has no published threshold carries no verdict word
  plain <- function(metric, value, n) row(metric, value, "-", n = n)

  results <- list()
  detail_vars <- list()
  detail_pairs <- list()

  if ("distributional" %in% metrics && any(num_cols)) {
    unobserved <- vapply(num_names, function(col) {
      all(is.na(real[[col]])) || all(is.na(syn[[col]]))
    }, logical(1))
    if (any(unobserved)) {
      results <- c(results, list(row(
        "ks_statistic_mean", NA_real_, NA_character_, n = nrow(real),
        status = "not_estimable",
        reason = "a numeric column has no observed values"
      )))
    } else {
      ks_vals <- vapply(num_names, function(col) {
        suppressWarnings(ks.test(real[[col]], syn[[col]])$statistic)
      }, numeric(1))
      results <- c(results, list(row(
        "ks_statistic_mean", unname(mean(ks_vals)),
        ifelse(mean(ks_vals) < 0.1, "Good fidelity",
        ifelse(mean(ks_vals) < 0.2, "Acceptable", "Poor")),
        n = nrow(real)
      )))
      detail_vars <- c(detail_vars, list(tibble::tibble(
        column = num_names, role = unname(roles[num_names]),
        measure = "KS", value = unname(ks_vals)
      )))
    }
  } else if ("distributional" %in% metrics) {
    results <- c(results, list(ruled_out("ks_statistic_mean",
                                         "no numeric columns")))
  }

  if ("distributional" %in% metrics && length(cat_names) > 0L &&
      !no_records) {
    tvd_vals <- vapply(cat_names, function(col) {
      .tvd(real[[col]], syn[[col]])
    }, numeric(1))
    results <- c(results, list(plain("tvd_mean", unname(mean(tvd_vals)),
                                     n = nrow(real))))
    detail_vars <- c(detail_vars, list(tibble::tibble(
      column = cat_names, role = unname(roles[cat_names]),
      measure = "total variation", value = unname(tvd_vals)
    )))
  } else if ("distributional" %in% metrics) {
    results <- c(results, list(ruled_out(
      "tvd_mean",
      if (length(cat_names) == 0L) {
        "no categorical or discrete columns"
      } else {
        "one of the tables has no records"
      }
    )))
  }

  if ("correlation" %in% metrics && sum(num_cols) >= 2) {
    n_complete <- sum(stats::complete.cases(real[, num_names, drop = FALSE]))
    n_complete_syn <- sum(stats::complete.cases(syn[, num_names,
                                                    drop = FALSE]))
    few <- min(n_complete, n_complete_syn) < 2L
    infinite <- any(is.infinite(as.matrix(real[, num_names, drop = FALSE]))) ||
      any(is.infinite(as.matrix(syn[, num_names, drop = FALSE])))
    if (few || infinite) {
      frob <- NULL
    } else {
      frob <- suppressWarnings({
        cor_real <- cor(real[, num_names, drop = FALSE], use = "complete.obs")
        cor_syn  <- cor(syn[, num_names, drop = FALSE], use = "complete.obs")
        sqrt(sum((cor_real - cor_syn)^2)) / length(cor_real)
      })
    }
    if (is.null(frob)) {
      results <- c(results, list(row(
        "correlation_diff", NA_real_, NA_character_, n = n_complete,
        status = "not_estimable",
        reason = if (few) {
          "fewer than two complete records in one of the tables"
        } else {
          "infinite values in the numeric columns"
        }
      )))
    } else if (is.na(frob)) {
      results <- c(results, list(row(
        "correlation_diff", NA_real_, NA_character_, n = n_complete,
        status = "not_estimable", reason = "a numeric column is constant"
      )))
    } else {
      results <- c(results, list(row(
        "correlation_diff", frob,
        ifelse(frob < 0.05, "Excellent", ifelse(frob < 0.1, "Good", "Poor")),
        n = n_complete
      )))
    }
  } else if ("correlation" %in% metrics) {
    results <- c(results, list(ruled_out("correlation_diff",
                                         "fewer than two numeric columns")))
  }

  if ("correlation" %in% metrics) {
    if (length(ordered_names) < 2L) {
      results <- c(results, list(ruled_out(
        "correlation_max_diff", "fewer than two continuous or ordinal columns"
      )))
    } else if (no_records) {
      results <- c(results, list(ruled_out(
        "correlation_max_diff", "one of the tables has no records"
      )))
    } else {
      pairs <- .association_pairs(real, syn, roles, kinds)
      detail_pairs <- c(detail_pairs, list(pairs))
      gap <- abs(pairs$difference)
      if (all(is.na(gap))) {
        results <- c(results, list(row(
          "correlation_max_diff", NA_real_, NA_character_, n = nrow(real),
          status = "not_estimable",
          reason = "no pair of columns could be estimated"
        )))
      } else {
        results <- c(results, list(plain("correlation_max_diff",
                                         max(gap, na.rm = TRUE),
                                         n = nrow(real))))
      }
    }
  }

  if ("correlation" %in% metrics) {
    if (length(cat_names) < 2L) {
      results <- c(results, list(ruled_out(
        "pair_tvd_max", "fewer than two categorical or discrete columns"
      )))
    } else if (no_records) {
      results <- c(results, list(ruled_out(
        "pair_tvd_max", "one of the tables has no records"
      )))
    } else {
      two_way <- .tvd_pairs(real, syn, roles)
      detail_pairs <- c(detail_pairs, list(two_way))
      results <- c(results, list(plain("pair_tvd_max",
                                       max(two_way$difference),
                                       n = nrow(real))))
    }
  }

  if ("discriminative" %in% metrics && any(num_cols)) {
    disc <- .fit_discriminator(real[, num_names, drop = FALSE],
                               syn[, num_names, drop = FALSE])
    if (is.null(disc$fit)) {
      results <- c(results, list(row(
        "discriminative_auc", NA_real_, NA_character_, n = disc$n,
        status = disc$status, reason = disc$reason
      )))
    } else {
      pred <- predict(disc$fit, type = "response")
      auc  <- .compute_auc(pred, disc$fit$y)
      results <- c(results, list(row(
        "discriminative_auc", auc,
        ifelse(abs(auc - 0.5) < 0.05, "Indistinguishable",
        ifelse(abs(auc - 0.5) < 0.1, "Acceptable", "Distinguishable")),
        n = disc$n
      )))
    }
  } else if ("discriminative" %in% metrics) {
    results <- c(results, list(ruled_out("discriminative_auc",
                                         "no numeric columns")))
  }

  if ("utility" %in% metrics) {
    pm <- .pmse(real, syn)
    results <- c(results, list(
      row("pmse", pm$pmse, "-", n = pm$n, status = pm$status,
          reason = pm$reason),
      row("pmse_ratio", pm$ratio, "-", n = pm$n, status = pm$ratio_status,
          reason = pm$ratio_reason)
    ))
  }

  if ("privacy" %in% metrics && any(num_cols)) {
    nn <- .with_preserved_seed(seed, .nn_distance_ratio(
      real[, num_names, drop = FALSE], syn[, num_names, drop = FALSE],
      n_max = 200L
    ))
    results <- c(results, list(row(
      "nn_distance_ratio", nn$value, .distance_ratio_label(nn$value),
      n = nn$n, status = nn$status, reason = nn$reason
    )))
  } else if ("privacy" %in% metrics) {
    results <- c(results, list(ruled_out("nn_distance_ratio",
                                         "no numeric columns")))
  }

  if ("privacy" %in% metrics) {
    # matrix and data-frame columns are compared on each of their columns;
    # a column whose values cannot be compared exactly rules both rows out
    copy_problem <- .row_problem(real, syn)
    repeat_problem <- .row_problem(real, real[0, , drop = FALSE])
    results <- c(results, list(
      if (nrow(syn) == 0L) {
        ruled_out("identical_row_share", "no synthetic records")
      } else if (!is.null(copy_problem)) {
        ruled_out("identical_row_share", copy_problem)
      } else {
        plain("identical_row_share", .identical_row_share(real, syn),
              n = nrow(syn))
      },
      if (nrow(real) == 0L) {
        ruled_out("real_duplicate_share", "no real records")
      } else if (!is.null(repeat_problem)) {
        ruled_out("real_duplicate_share", repeat_problem)
      } else {
        plain("real_duplicate_share", .duplicate_row_share(real),
              n = nrow(real))
      }
    ))
  }

  out <- dplyr::bind_rows(results)
  out <- structure(out, class = c("synthetic_validation",
                                  class(tibble::tibble())))
  attr(out, "details") <- list(
    variables = if (length(detail_vars) == 0L) {
      .empty_details("variables")
    } else {
      dplyr::bind_rows(detail_vars)
    },
    pairs = if (length(detail_pairs) == 0L) {
      .empty_details("pairs")
    } else {
      dplyr::bind_rows(detail_pairs)
    }
  )
  out
}

#' @export
print.synthetic_validation <- function(x, ...) {
  cli::cli_h3("Synthetic data validation")
  for (i in seq_len(nrow(x))) {
    shown <- .format_metric(x$value[i], x$interpretation[i],
                            x[["reason"]][i])
    cli::cli_text("  {x$metric[i]}: {shown}")
  }
  invisible(x)
}
