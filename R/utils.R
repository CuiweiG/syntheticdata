#' @noRd
.validate_seed <- function(seed) {
  if (is.null(seed)) return(NULL)
  limit <- .Machine$integer.max
  if (length(seed) != 1L || !is.numeric(seed) || is.na(seed) ||
      seed != floor(seed) || abs(seed) > limit) {
    cli::cli_abort("{.arg seed} must be NULL or a single whole number.")
  }
  as.integer(seed)
}

#' Evaluate `code` under `seed`, then put the caller's RNG state back
#'
#' The state is restored on exit, so also when `code` fails. With
#' `seed = NULL` the ambient stream is used and advanced as usual.
#' @noRd
.with_preserved_seed <- function(seed, code) {
  if (is.null(seed)) return(force(code))

  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  }
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(),
                      inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  }, add = TRUE)
  set.seed(seed)
  force(code)
}

#' Seed for a later stage of a seeded call
#' @noRd
.derive_seed <- function(seed, stream) {
  if (is.null(seed)) return(NULL)
  modulus <- as.double(.Machine$integer.max)
  as.integer((as.double(seed) + as.double(stream) * 104729) %% modulus)
}

#' Real table to compare against: `real` if given, else the retained copy
#' @noRd
.resolve_real <- function(x, real = NULL) {
  if (is.null(real)) real <- x$real
  if (is.null(real)) {
    cli::cli_abort(c(
      "The real data are needed for this comparison.",
      "i" = "{.arg x} does not retain them; supply the table as {.arg real}."
    ))
  }
  if (!is.data.frame(real)) {
    cli::cli_abort("{.arg real} must be a data frame.")
  }
  absent <- setdiff(names(x$synthetic), names(real))
  if (length(absent) > 0) {
    cli::cli_abort(paste(
      "{.arg real} has no column{?s} {.val {absent}} found in the",
      "synthetic data."
    ))
  }
  tibble::as_tibble(real)[, names(x$synthetic), drop = FALSE]
}

#' One row of a diagnostic table
#'
#' `status` is `"ok"`, `"failed"` (a model fit raised an error) or
#' `"not_estimable"` (the quantity is undefined for these data). Rows that
#' are not `"ok"` carry `value = NA` and the label "Not estimated".
#' @noRd
.metric_row <- function(metric, value, label, label_col, n,
                        status = "ok", reason = NA_character_) {
  if (status != "ok") {
    value <- NA_real_
    label <- "Not estimated"
  }
  out <- tibble::tibble(metric = metric, value = as.numeric(value))
  out[[label_col]] <- label
  out$status <- status
  out$reason <- reason
  out$n <- as.integer(n)
  out
}

#' Logistic real-versus-synthetic classifier on the numeric columns
#'
#' Returns the fit, or the error message if fitting fails, so that a
#' failed fit is reported as missing rather than as a chance-level score.
#' Rows with missing values are dropped by `glm()`; if that leaves one of
#' the two tables without rows there is nothing to tell apart.
#' @noRd
.fit_discriminator <- function(real, syn) {
  combined <- rbind(
    data.frame(real, .label = rep(1L, nrow(real))),
    data.frame(syn, .label = rep(0L, nrow(syn)))
  )
  complete <- stats::complete.cases(combined)
  if (!any(complete & combined$.label == 1L) ||
      !any(complete & combined$.label == 0L)) {
    return(list(
      fit = NULL, status = "not_estimable", n = sum(complete),
      reason = "no complete records in the real or the synthetic table"
    ))
  }
  fit <- tryCatch(
    suppressWarnings(glm(.label ~ ., data = combined, family = binomial(),
                         na.action = stats::na.omit)),
    error = function(e) conditionMessage(e)
  )
  if (is.character(fit)) {
    return(list(fit = NULL, status = "failed", reason = fit,
                n = sum(complete)))
  }
  list(fit = fit, status = "ok", reason = NA_character_, n = length(fit$y))
}

#' Nearest-neighbor distance ratio
#'
#' Median distance from sampled synthetic records to their nearest real
#' record, over the median distance from sampled real records to their
#' nearest other real record. The ratio is undefined when the denominator
#' is zero, which happens once half of the sampled real records have an
#' exact duplicate.
#'
#' At most `n_max` records are sampled from each table, the real ones
#' first. [validate_synthetic()] and [privacy_risk()] both sample 200, so
#' that with the same seed they report the same ratio.
#' @noRd
.nn_distance_ratio <- function(real, syn, n_max) {
  real_mat <- as.matrix(real)
  syn_mat <- as.matrix(syn)
  not_estimable <- function(reason, n = 0L) {
    list(value = NA_real_, status = "not_estimable", reason = reason, n = n)
  }
  if (nrow(real_mat) < 2L) {
    return(not_estimable("fewer than two real records"))
  }
  if (nrow(syn_mat) < 1L) {
    return(not_estimable("no synthetic records"))
  }
  if (anyNA(real_mat) || anyNA(syn_mat)) {
    return(not_estimable("missing values in the numeric columns"))
  }
  if (!all(is.finite(real_mat)) || !all(is.finite(syn_mat))) {
    return(not_estimable("infinite values in the numeric columns"))
  }

  sds <- apply(real_mat, 2, sd)
  sds[sds == 0] <- 1
  real_sc <- scale(real_mat, center = TRUE, scale = sds)
  syn_sc <- scale(syn_mat, center = colMeans(real_mat), scale = sds)

  n_sample <- min(n_max, nrow(real_sc), nrow(syn_sc))
  ri <- sample.int(nrow(real_sc), n_sample)
  si <- sample.int(nrow(syn_sc), n_sample)

  d_sr <- vapply(si, function(i) {
    diffs <- sweep(real_sc, 2, syn_sc[i, ])
    min(sqrt(rowSums(diffs^2)))
  }, numeric(1))
  d_rr <- vapply(ri, function(i) {
    diffs <- sweep(real_sc[-i, , drop = FALSE], 2, real_sc[i, ])
    min(sqrt(rowSums(diffs^2)))
  }, numeric(1))

  denominator <- median(d_rr)
  # values near the largest double overflow when centered and scaled
  if (!is.finite(denominator) || !is.finite(median(d_sr))) {
    return(not_estimable("distances are not finite", n_sample))
  }
  if (denominator < .Machine$double.eps) {
    return(not_estimable(
      "duplicated real records make the reference distance zero",
      n_sample
    ))
  }
  list(value = median(d_sr) / denominator, status = "ok",
       reason = NA_character_, n = n_sample)
}

#' Band the nearest-neighbor distance ratio falls in
#'
#' One rule for [validate_synthetic()] and [privacy_risk()]. In 100,000
#' simulated independent syntheses with 200 sampled records per side, the
#' 5 percent point was 0.79, which rounds to the upper edge, and about 0.2
#' percent of the ratios (0.16 percent, simulation standard error 0.01
#' percent) fell below the lower edge, 0.5; the median was 1.00. The words
#' name what the number is; none of them says that the data are private,
#' because the ratio cannot show that.
#' @noRd
.distance_ratio_label <- function(value) {
  ifelse(value >= 0.8, "typical of independent synthesis",
  ifelse(value >= 0.5, "closer than independent synthesis",
                       "very close to the real records"))
}

#' AUC as the Wilcoxon-Mann-Whitney statistic, ties counted as one half
#'
#' Pairs with a missing prediction or label are left out.
#' @noRd
.compute_auc <- function(pred, lab) {
  keep <- !is.na(pred) & !is.na(lab)
  pred <- pred[keep]
  lab <- lab[keep]
  # doubles: the integer product n1 * n0 overflows past 2^31 - 1
  n1 <- as.numeric(sum(lab == 1))
  n0 <- as.numeric(sum(lab == 0))
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(pred)
  (sum(r[lab == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' Text shown for one diagnostic row by the print methods
#'
#' A row whose label is `"-"` has no verdict word to show, so only its
#' value is printed, to four significant digits: some of these values,
#' such as `pmse`, are small enough that four decimal places would print
#' them as one digit or as 0.
#' @noRd
.format_metric <- function(value, label, reason) {
  if (is.na(value)) {
    if (length(reason) == 0L || is.na(reason)) return("not estimated")
    return(paste0("not estimated (", reason, ")"))
  }
  if (identical(label, "-")) return(as.character(signif(value, 4)))
  paste0(round(value, 4), " (", label, ")")
}
