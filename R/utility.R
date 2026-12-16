#' Downstream model fidelity test
#'
#' Trains a predictive model on synthetic data and evaluates it
#' on real data. Compares to a model trained on real data (gold
#' standard). Measures whether synthetic data preserves
#' predictive signal.
#'
#' @param x A `synthetic_data` object from [synthesize()].
#' @param outcome Character. Name of the outcome column.
#' @param predictors Character vector (optional). Predictor columns.
#'   Default: all other numeric columns. Factor and character columns are
#'   accepted when named here; they enter both models as the dummy
#'   variables of their levels.
#' @param real The real data to train the baseline on, and to evaluate
#'   both models on when `holdout` is not given. Needed only if `x` was
#'   created with `retain_real = FALSE`; columns are matched by name.
#' @param holdout Real records held out of the synthesis, on which to
#'   evaluate both models. With `holdout`, neither model is scored on the
#'   data it was trained on. The function cannot check that these records
#'   were in fact held out: it is for the caller to split the real table
#'   before calling [synthesize()] on one part.
#'
#' @return A tibble with columns `train_data`, `metric`, `value`,
#'   `status` and `reason`.
#'   For binary outcomes the metric is AUC. An outcome is binary when all
#'   its observed values are 0 or 1, when it is logical, or when it is a
#'   factor or character column with two observed values; `TRUE`, the
#'   later of the two factor levels, or the later of two character values
#'   in sorted order is coded 1. A factor or character outcome with more
#'   than two values is an error. For other numeric outcomes the metric is
#'   `r2`, the squared correlation between predicted and observed values.
#'   A row that could not be scored has `value = NA` with
#'   `status = "failed"` (the fit or the prediction raised an error, with
#'   the message in `reason`) or `status = "not_estimable"` (the quantity
#'   is undefined for these data: an outcome with a single value in the
#'   training data, which leaves the model nothing to learn, fewer than two
#'   records with a prediction and an outcome, a single outcome class in
#'   the evaluation data for an AUC, or constant predictions for an `r2`).
#'   A model that is fitted but predicts the same value for every record
#'   gets an AUC of exactly 0.5, the value for a model that cannot rank the
#'   records. The `"bootstrap"` and `"noise"` methods add
#'   continuous noise to a 0/1 outcome column, so the logistic fit on the
#'   synthetic table can fail; it is then reported in these columns rather
#'   than as a bare `NA`.
#'
#' @details
#' Without `holdout`, the real-data baseline uses in-sample evaluation
#' (train and test on the same real data) to provide an upper bound on
#' achievable performance. The synthetic-data model is also evaluated on
#' real data, so the comparison reflects how well the synthetic data
#' preserves predictive signal.
#'
#' Without `holdout`, both rows are evaluated on the records the synthetic
#' data were generated from, so neither is an out-of-sample estimate; with
#' `holdout`, both are. For continuous outcomes `r2` is a squared
#' correlation: it ignores bias and scale errors in the predictions and is
#' not the out-of-sample coefficient of determination.
#'
#' Rows with a missing predictor or outcome value are left out of the
#' fits and of the evaluation. A logical outcome counts as 0 for `FALSE`
#' and 1 for `TRUE`, so one table may hold the outcome as a logical column
#' and another as a 0/1 column; an outcome that is logical in one table and
#' numeric with values other than 0 and 1 in another is an error. Whether a
#' numeric outcome is read as binary is decided from its observed values in
#' both the real and the evaluation table. The classes of a factor or
#' character outcome are the values observed in the real, the evaluation
#' and the synthetic table; a logical or numeric column among them adds the
#' values it holds.
#'
#' A model fitted to one table cannot score a record whose factor level
#' that table does not hold. The synthetic table need not hold every
#' level of a predictor, so the synthetic row can come back as
#' `"failed"` with a message about new levels while the real row is
#' scored.
#'
#' @references
#' Jordon J, et al. (2022). Synthetic Data -- what, why and how?
#' \emph{arXiv preprint} arXiv:2205.03257.
#' \doi{10.48550/arXiv.2205.03257}
#'
#' @export
#' @examples
#' set.seed(42)
#' real <- data.frame(
#'     x1 = rnorm(200), x2 = rnorm(200),
#'     y = rbinom(200, 1, 0.3))
#' syn <- synthesize(real, seed = 42)
#' model_fidelity(syn, outcome = "y")
#'
#' # with records held out of the synthesis, neither model is scored on
#' # the records it was trained on
#' train <- real[1:150, ]
#' held <- real[151:200, ]
#' model_fidelity(synthesize(train, seed = 42), outcome = "y",
#'                holdout = held)
model_fidelity <- function(x, outcome, predictors = NULL, real = NULL,
                           holdout = NULL) {
  if (!inherits(x, "synthetic_data"))
    cli::cli_abort("{.arg x} must be a {.cls synthetic_data} object.")
  real <- .resolve_real(x, real)
  if (!outcome %in% names(real))
    cli::cli_abort("Column {.val {outcome}} not found in data.")

  syn  <- x$synthetic

  if (is.null(predictors)) {
    num_cols <- vapply(real, is.numeric, logical(1))
    predictors <- setdiff(names(real)[num_cols], outcome)
  }
  if (length(predictors) == 0)
    cli::cli_abort("No predictors available.")
  absent <- setdiff(predictors, names(real))
  if (length(absent) > 0) {
    cli::cli_abort("Predictor{?s} {.val {absent}} not found in data.")
  }
  cols <- c(outcome, predictors)
  if (is.null(holdout)) {
    test <- real
  } else {
    if (!is.data.frame(holdout)) {
      cli::cli_abort("{.arg holdout} must be a data frame.")
    }
    missing_cols <- setdiff(cols, names(holdout))
    if (length(missing_cols) > 0) {
      cli::cli_abort("{.arg holdout} has no column{?s} {.val {missing_cols}}.")
    }
    test <- tibble::as_tibble(holdout)
  }

  # backslashes are escaped first, as the parser reads escapes inside
  # backticks
  quoted <- gsub("\\", "\\\\", predictors, fixed = TRUE)
  quoted <- gsub("`", "\\`", quoted, fixed = TRUE)
  formula <- stats::reformulate(sprintf("`%s`", quoted),
                                response = as.name(outcome))

  # a logical outcome is binary and a numeric one with values other than 0
  # and 1 is continuous, so one of each cannot be scored by either metric
  tables <- c("real", if (is.null(holdout)) "real" else "holdout",
              "synthetic")
  columns <- list(real[[outcome]], test[[outcome]], syn[[outcome]])
  is_logical <- vapply(columns, is.logical, logical(1))
  is_continuous <- vapply(columns, function(v) {
    is.numeric(v) && any(!is.na(v) & !v %in% c(0, 1))
  }, logical(1))
  if (any(is_logical) && any(is_continuous)) {
    logical_in <- unique(tables[is_logical])
    continuous_in <- unique(tables[is_continuous])
    cli::cli_abort(c(
      paste(
        "The outcome {.val {outcome}} is logical in one table and",
        "continuous in another."
      ),
      "x" = "Logical in the {logical_in} table{?s}.",
      "x" = paste(
        "Numeric with values other than 0 and 1 in the {continuous_in}",
        "table{?s}."
      ),
      "i" = "Hold a binary outcome as logical or as 0/1 in every table."
    ))
  }

  # a factor or character outcome with two classes is binary: its second
  # class is coded 1. A logical outcome needs no coding, because `FALSE`
  # and `TRUE` already count as 0 and 1 below
  classes <- .outcome_classes(
    list(real[[outcome]], test[[outcome]], syn[[outcome]]), outcome
  )
  if (!is.null(classes)) {
    real[[outcome]] <- match(as.character(real[[outcome]]), classes) - 1L
    test[[outcome]] <- match(as.character(test[[outcome]]), classes) - 1L
    syn[[outcome]] <- match(as.character(syn[[outcome]]), classes) - 1L
  }
  observed <- c(real[[outcome]], test[[outcome]])
  observed <- observed[!is.na(observed)]
  is_binary <- length(observed) > 0 && all(observed %in% c(0, 1))
  metric <- if (is_binary) "auc" else "r2"

  .fit_and_eval <- function(train, label) {
    out <- function(value, status = "ok", reason = NA_character_) {
      tibble::tibble(
        train_data = label, metric = metric,
        value = if (status == "ok") as.numeric(value) else NA_real_,
        status = status, reason = reason
      )
    }
    fit <- tryCatch(
      if (is_binary) {
        glm(formula, data = train, family = binomial(),
            na.action = stats::na.omit)
      } else {
        lm(formula, data = train, na.action = stats::na.omit)
      },
      error = function(e) conditionMessage(e)
    )
    if (is.character(fit)) return(out(NA, "failed", fit))
    # a model fitted to a single value of the outcome has learned nothing:
    # its predictions differ, if at all, by rounding error, and a score
    # computed from them would be noise
    response <- stats::model.response(stats::model.frame(fit))
    if (length(unique(response)) < 2L) {
      return(out(NA, "not_estimable",
                 "the outcome has a single value in the training data"))
    }
    # a factor level the training data did not hold makes predict() stop;
    # that is reported here rather than raised. The warning that predict()
    # gives for a rank-deficient fit is held back and passed on only if the
    # row is scored: a row that is not scored says why in `reason`
    rank_warning <- NULL
    scored_row <- function(value) {
      if (!is.null(rank_warning)) warning(rank_warning)
      out(value)
    }
    pred <- tryCatch(
      withCallingHandlers(
        if (is_binary) {
          predict(fit, newdata = evaluation, type = "response")
        } else {
          predict(fit, newdata = evaluation)
        },
        warning = function(w) {
          if (.is_rank_deficiency_warning(w)) {
            rank_warning <<- w
            invokeRestart("muffleWarning")
          }
        }
      ),
      error = function(e) conditionMessage(e)
    )
    if (is.character(pred)) return(out(NA, "failed", pred))
    scored <- stats::complete.cases(pred, evaluation[[outcome]])
    if (sum(scored) < 2L) {
      return(out(NA, "not_estimable",
                 "fewer than two records with a prediction and an outcome"))
    }
    seen <- evaluation[[outcome]][scored]
    if (is_binary && length(unique(seen)) < 2L) {
      return(out(NA, "not_estimable",
                 "the outcome has a single class in the evaluation data"))
    }
    if (is_binary) {
      return(scored_row(.compute_auc(pred, evaluation[[outcome]])))
    }
    r2 <- suppressWarnings(cor(pred[scored], seen))^2
    if (is.na(r2)) {
      return(out(NA, "not_estimable",
                 "the predictions or the observed values are constant"))
    }
    scored_row(r2)
  }

  evaluation <- as.data.frame(test[, cols])
  real_result <- .fit_and_eval(as.data.frame(real[, cols]), "real")
  syn_result <- .fit_and_eval(as.data.frame(syn[, cols]), "synthetic")
  dplyr::bind_rows(real_result, syn_result)
}

#' Classes of an outcome that is not a number, the second one coded 1
#'
#' `columns` holds the outcome in the real, the evaluation and the
#' synthetic table. `NULL` when none of them is a factor or a character
#' column, so that logical and 0/1 numeric columns go down the numeric
#' path together. Otherwise the values observed in any of them, as text,
#' in the order of the levels of the real column if it is a factor, and
#' else sorted in the C locale, which puts `"FALSE"` before `"TRUE"`. When
#' at most one distinct value is observed in the three columns and the
#' real column is a factor with two levels, the classes are its two
#' levels; the levels of a factor in the other two columns are not used.
#' More than two classes is an error.
#' @noRd
.outcome_classes <- function(columns, outcome) {
  categorical <- vapply(columns, function(v) {
    is.factor(v) || is.character(v)
  }, logical(1))
  if (!any(categorical)) return(NULL)
  seen <- unique(unlist(lapply(columns, function(v) {
    as.character(v[!is.na(v)])
  })))
  like <- columns[[1L]]
  order <- if (is.factor(like)) {
    levels(like)
  } else {
    character(0)
  }
  classes <- c(intersect(order, seen),
               sort(setdiff(seen, order), method = "radix"))
  if (length(classes) > 2L) {
    cli::cli_abort(c(
      "The outcome {.val {outcome}} has {length(classes)} classes.",
      "i" = paste(
        "A factor or character outcome must have two classes, and a",
        "logical or numeric column beside it adds the values it holds as",
        "classes; an outcome that is numeric in every table, with values",
        "other than 0 and 1, is scored by {.code r2}."
      )
    ))
  }
  if (length(classes) < 2L && length(order) == 2L) classes <- order
  classes
}

#' Whether a warning is the one predict.lm() gives for a rank-deficient fit
#'
#' The message is compared in the language R runs in. From R 4.3.0 it
#' begins "prediction from rank-deficient fit"; before, it was "prediction
#' from a rank-deficient fit may be misleading".
#' @noRd
.is_rank_deficiency_warning <- function(w) {
  msg <- conditionMessage(w)
  startsWith(msg, gettext("prediction from rank-deficient fit",
                          domain = "R-stats")) ||
    identical(msg, gettext(
      "prediction from a rank-deficient fit may be misleading",
      domain = "R-stats"
    ))
}
