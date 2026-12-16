#' Disclosure measures for chosen keys and a target
#'
#' Computes the identity and attribute disclosure measures of Raab, Nowok
#' and Dibben (2024) for a set of key columns (quasi-identifiers) and,
#' optionally, one target column: replicated uniques (`repU`) and DiSCO,
#' with the measures from the real data that are reported beside them
#' (`UiO` and `Dorig`) and the intermediate measures. The definitions are
#' those of `disclosure()` in the 'synthpop' package with its default
#' settings. The tests of this package compare the values with that
#' function and with counts made by hand; the vignette lists the cases in
#' which the two functions gave different values.
#'
#' @param x A `synthetic_data` object from [synthesize()], or a data frame
#'   of synthetic records made by any tool.
#' @param keys Character vector naming the key columns: what someone who
#'   looks for a person in the data is assumed to know about that person.
#'   The columns must be in both tables.
#' @param target Name of one column, not among `keys`, whose value such a
#'   person would want to learn. With `NULL`, the default, only the
#'   identity measures are returned.
#' @param real The real data. Needed if `x` is a data frame or was
#'   created with `retain_real = FALSE`; columns are matched by name.
#'
#' @return A `disclosure_assessment` object (tibble) with one row per
#'   measure and columns:
#'   * `measure`: the name used by 'synthpop';
#'   * `type`: `"identity"` or `"attribute"`;
#'   * `percent`: `100 * count / n`;
#'   * `count`: number of records that meet the condition;
#'   * `n`: number of records in the table the percentage refers to;
#'   * `table`: `"real"` or `"synthetic"`, the table whose records are
#'     counted;
#'   * `description`: the condition in words.
#'
#'   The attributes `"keys"` and `"target"` hold the two arguments.
#'
#' @details
#' Every column is read as categorical. Values are compared by their text
#' form, as given by `as.character()`, so a factor in one table matches a
#' character column in the other, and each distinct value of a numeric
#' column is a category of its own. One kind of number is written in
#' another way: a finite whole number below 1e15 in absolute value is
#' written without an exponent, so the integer `100000L`, the double
#' `100000` (for which `as.character()` gives `"1e+05"`) and the label
#' `"100000"` are one category. Any other number is compared by its
#' `as.character()` text, which keeps 15 significant digits, so two
#' numbers that are equal when rounded to 15 significant digits, such as
#' `0.1 + 0.2` and `0.3`, are one category; only a number from 1e15 on
#' that `as.character()` writes without an exponent is written as a whole
#' number with all its digits. Text is compared as it stands: the text
#' value `"1e+05"` is not the same category as the number `100000`. A
#' numeric column with a class attribute, such as a date, a date-time or
#' a labeled column from an import package, is left to `as.character()`
#' as a whole, so the rule for whole numbers does not apply to it.
#' `disclosure()` in 'synthpop' also takes each distinct value of a
#' numeric column as a category when it is not asked to group it, but its
#' values for such a column can differ from the ones here; see the
#' vignette.
#' A continuous key should be grouped first, for example with [cut()],
#' with the same breaks in both tables: ungrouped, nearly every real record
#' is unique and hardly any synthetic record has the same value, so `UiO`
#' is close to 100 and `repU` and `DiSCO` are close to 0 whatever the
#' synthetic data hold. The function does not group columns itself.
#'
#' A missing value is a category of its own in the keys and in the target,
#' as with the defaults `usekeysNA = TRUE` and `usetargetNA = TRUE` of
#' 'synthpop'. Records are never dropped.
#'
#' A key combination is the set of values a record has in the key columns.
#' The identity measures count key combinations that occur once:
#' * `UiO`: percentage of real records whose key combination is unique in
#'   the real data.
#' * `UiS`: percentage of synthetic records whose key combination is unique
#'   in the synthetic data.
#' * `UiOiS`: percentage of real records whose key combination is unique in
#'   the real data and occurs in the synthetic data.
#' * `repU`, replicated uniques: percentage of real records whose key
#'   combination is unique in the real data and unique in the synthetic
#'   data.
#'
#' The attribute measures ask what the synthetic data would tell someone
#' who knows the keys of a real record and looks up the target of the
#' synthetic records with the same keys:
#' * `Dorig`: percentage of real records whose key combination has a single
#'   target value in the real data. This is what the real data themselves
#'   would disclose, and the value to read `DiSCO` against.
#' * `Dsyn`: percentage of synthetic records whose key combination has a
#'   single target value in the synthetic data.
#' * `iS`: percentage of real records whose key combination occurs in the
#'   synthetic data.
#' * `DiS`: percentage of real records whose key combination has a single
#'   target value in the synthetic data.
#' * `DiSCO`, disclosive in synthetic, correct in original: percentage of
#'   real records whose key combination has a single target value in the
#'   synthetic data, and that value is the record's own.
#' * `DiSDiO`: percentage of real records that are counted in `DiSCO` and
#'   whose key combination also has a single target value in the real
#'   data.
#'
#' All percentages have the number of real records as denominator, except
#' `UiS` and `Dsyn`, which have the number of synthetic records.
#'
#' What the measures do not say:
#' * They depend on the keys. Another choice of keys, or coarser or finer
#'   categories, gives other values, and the function cannot tell which
#'   columns someone could know. A column left out of `keys` plays no part.
#' * `repU` says nothing about records whose key combination is not unique
#'   in the real data, and counts a match on the keys only: the two records
#'   may differ in every other column.
#' * `DiSCO` counts a correct value also when it could be guessed without
#'   the synthetic data, for instance when nearly all records with a key
#'   value share one target value. 'synthpop' has checks and exclusions for
#'   such cases (`denom_lim`, `not.targetlev`, `exclude.keys` and others);
#'   this function has none of them, nor grouping of numeric columns,
#'   the correct attribution probabilities (`DCAP`, `TCAP`) or several
#'   synthetic tables in one call.
#' * A synthetic key combination with different target values is not
#'   counted, however strongly one value dominates.
#' * A low value, or a value of zero, is not a guarantee: the measures
#'   cover one scenario, exact matching on the chosen keys, and no other
#'   way of learning about a person from the synthetic data.
#' * They are sample percentages without an interval, and a second
#'   synthetic table from the same call would give other values.
#'
#' The values can differ from those of `disclosure()` in 'synthpop'
#' 1.9-2, for example when only one of the two tables holds some values
#' of the target or of a single key. The vignette lists the differences
#' found (`vignette("introduction", package = "syntheticdata")`).
#'
#' @references
#' Raab, G. M., Nowok, B. and Dibben, C. (2024). Practical privacy metrics
#' for synthetic data. arXiv:2406.16826.
#' <https://arxiv.org/abs/2406.16826>
#'
#' @seealso [privacy_risk()] for distance-based diagnostics on numeric
#'   columns, [validate_synthetic()] for the share of copied records.
#'
#' @export
#' @examples
#' set.seed(1)
#' real <- data.frame(
#'   sex = sample(c("F", "M"), 200, replace = TRUE),
#'   age_group = sample(c("18-39", "40-64", "65+"), 200, replace = TRUE),
#'   region = sample(paste("region", 1:8), 200, replace = TRUE),
#'   diagnosis = sample(c("A", "B", "C"), 200, replace = TRUE)
#' )
#' syn <- synthesize(real, method = "bootstrap", seed = 1)
#' disclosure_risk(syn, keys = c("sex", "age_group", "region"),
#'                 target = "diagnosis")
disclosure_risk <- function(x, keys, target = NULL, real = NULL) {
  if (inherits(x, "synthetic_data")) {
    real <- .resolve_real(x, real)
    syn <- x$synthetic
  } else if (is.data.frame(x)) {
    syn <- x
    if (is.null(real)) {
      cli::cli_abort(
        "{.arg real} is needed when {.arg x} is a data frame."
      )
    }
    if (!is.data.frame(real)) {
      cli::cli_abort("{.arg real} must be a data frame.")
    }
  } else {
    cli::cli_abort(paste(
      "{.arg x} must be a {.cls synthetic_data} object or a data frame of",
      "synthetic records."
    ))
  }
  .check_disclosure_columns(real, syn, keys, target)
  if (nrow(real) == 0L || nrow(syn) == 0L) {
    cli::cli_abort(
      "The real and the synthetic table must each have at least one record."
    )
  }

  n_real <- nrow(real)
  n_syn <- nrow(syn)
  from_real <- seq_len(n_real)
  key <- .combination_id(real, syn, keys)
  key_real <- key[from_real]
  key_syn <- key[-from_real]
  n_keys <- max(key)
  per_key_real <- tabulate(key_real, n_keys)
  per_key_syn <- tabulate(key_syn, n_keys)

  unique_real <- per_key_real[key_real] == 1L
  counts <- c(
    UiO = sum(unique_real),
    UiS = sum(per_key_syn[key_syn] == 1L),
    UiOiS = sum(unique_real & per_key_syn[key_real] > 0L),
    repU = sum(unique_real & per_key_syn[key_real] == 1L)
  )
  type <- rep("identity", 4L)
  table <- c("real", "synthetic", "real", "real")

  if (!is.null(target)) {
    value <- .combination_id(real, syn, target)
    value_real <- value[from_real]
    value_syn <- value[-from_real]
    single_real <- .single_target(key_real, value_real, n_keys)
    single_syn <- .single_target(key_syn, value_syn, n_keys)
    # the one target value the synthetic records with these keys hold
    told <- single_syn$value[key_real]
    correct <- single_syn$single[key_real] & told == value_real
    counts <- c(
      counts,
      Dorig = sum(single_real$single[key_real]),
      Dsyn = sum(single_syn$single[key_syn]),
      iS = sum(per_key_syn[key_real] > 0L),
      DiS = sum(single_syn$single[key_real]),
      DiSCO = sum(correct),
      DiSDiO = sum(correct & single_real$single[key_real])
    )
    type <- c(type, rep("attribute", 6L))
    table <- c(table, "real", "synthetic", rep("real", 4L))
  }

  n <- ifelse(table == "real", n_real, n_syn)
  out <- tibble::tibble(
    measure = names(counts),
    type = type,
    percent = 100 * unname(counts) / n,
    count = as.integer(counts),
    n = as.integer(n),
    table = table,
    description = unname(.disclosure_descriptions()[names(counts)])
  )
  attr(out, "keys") <- keys
  attr(out, "target") <- target
  structure(out, class = c("disclosure_assessment", class(tibble::tibble())))
}

#' @noRd
.check_disclosure_columns <- function(real, syn, keys, target) {
  if (!is.character(keys) || length(keys) == 0L || anyNA(keys)) {
    cli::cli_abort(
      "{.arg keys} must be a character vector of column names."
    )
  }
  if (anyDuplicated(keys) > 0L) {
    cli::cli_abort("{.arg keys} must not name a column twice.")
  }
  if (!is.null(target)) {
    if (!is.character(target) || length(target) != 1L || is.na(target)) {
      cli::cli_abort("{.arg target} must be NULL or one column name.")
    }
    if (target %in% keys) {
      cli::cli_abort("{.arg target} must not be one of {.arg keys}.")
    }
  }
  columns <- c(keys, target)
  absent <- setdiff(columns, intersect(names(real), names(syn)))
  if (length(absent) > 0L) {
    cli::cli_abort(paste(
      "Column{?s} {.val {absent}} must be in the real and in the",
      "synthetic data."
    ))
  }
  repeated <- columns[vapply(columns, function(col) {
    sum(names(real) == col) > 1L || sum(names(syn) == col) > 1L
  }, logical(1))]
  if (length(repeated) > 0L) {
    cli::cli_abort(paste(
      "Column name{?s} {.val {repeated}} must not occur more than once in",
      "the real or in the synthetic data."
    ))
  }
  nested <- columns[!vapply(columns, function(col) {
    is.atomic(real[[col]]) && is.null(dim(real[[col]])) &&
      is.atomic(syn[[col]]) && is.null(dim(syn[[col]]))
  }, logical(1))]
  if (length(nested) > 0L) {
    cli::cli_abort(paste(
      "Column{?s} {.val {nested}} {?is/are} not {?a plain vector/plain",
      "vectors} and cannot be read as categories."
    ))
  }
  invisible(NULL)
}

#' One integer per distinct combination of values in `columns`
#'
#' The real records come first, then the synthetic ones. Values are
#' compared as text and a missing value is a category of its own; the
#' codes of the columns, not their labels, are joined, so no label can
#' run into another.
#' @noRd
.combination_id <- function(real, syn, columns) {
  codes <- lapply(columns, function(col) {
    text <- c(.category_text(real[[col]]), .category_text(syn[[col]]))
    match(text, unique(text))
  })
  joined <- do.call(paste, c(codes, sep = " "))
  match(joined, unique(joined))
}

#' The text by which the values of a column are compared
#'
#' `as.character()`, except for whole numbers stored as doubles: it writes
#' 100000 as "1e+05", which would not match the integer 100000L or the
#' label "100000". Below 1e15 every whole double is written exactly by
#' "%.0f"; adding 0 turns -0 into 0.
#' @noRd
.category_text <- function(values) {
  text <- as.character(values)
  if (is.double(values) && !is.object(values)) {
    whole <- is.finite(values) & values == trunc(values) &
      abs(values) < 1e15
    text[whole] <- sprintf("%.0f", values[whole] + 0)
  }
  text
}

#' Which key combinations hold a single target value, and which value
#' @noRd
.single_target <- function(key, value, n_keys) {
  pairs <- unique(cbind(key, value))
  distinct <- tabulate(pairs[, 1L], n_keys)
  only <- rep(NA_integer_, n_keys)
  only[pairs[, 1L]] <- pairs[, 2L]
  only[distinct != 1L] <- NA_integer_
  list(single = distinct == 1L, value = only)
}

#' @noRd
.disclosure_descriptions <- function() {
  c(
    UiO = "real records with a key combination unique in the real data",
    UiS = paste("synthetic records with a key combination unique in the",
                "synthetic data"),
    UiOiS = paste("real records with a key combination unique in the real",
                  "data that occurs in the synthetic data"),
    repU = paste("real records with a key combination unique in the real",
                 "and in the synthetic data"),
    Dorig = paste("real records whose key combination has one target value",
                  "in the real data"),
    Dsyn = paste("synthetic records whose key combination has one target",
                 "value in the synthetic data"),
    iS = "real records whose key combination occurs in the synthetic data",
    DiS = paste("real records whose key combination has one target value",
                "in the synthetic data"),
    DiSCO = paste("real records whose key combination has one target value",
                  "in the synthetic data, their own"),
    DiSDiO = paste("real records that are counted in DiSCO and whose key",
                   "combination also has one target value in the real data")
  )
}

#' @export
print.disclosure_assessment <- function(x, ...) {
  # the class survives `[`; without its columns the object prints as a tibble
  needed <- c("measure", "percent", "count", "n", "table")
  if (!all(needed %in% names(x))) {
    return(NextMethod())
  }
  keys <- attr(x, "keys")
  target <- attr(x, "target")
  cli::cli_h3("Disclosure measures")
  if (!is.null(keys)) cli::cli_text("Keys: {.val {keys}}")
  if (!is.null(target)) cli::cli_text("Target: {.val {target}}")
  for (i in seq_len(nrow(x))) {
    shown <- formatC(x$percent[i], format = "f", digits = 2)
    cli::cli_text(
      "  {x$measure[i]}: {shown}% ({x$count[i]} of {x$n[i]} {x$table[i]}",
      " records)"
    )
  }
  if (all(c("repU", "UiO") %in% x$measure)) {
    cli::cli_text("Read {.field repU} against {.field UiO}.")
  }
  if (all(c("DiSCO", "Dorig") %in% x$measure)) {
    cli::cli_text("Read {.field DiSCO} against {.field Dorig}.")
  }
  cli::cli_text(
    "The values hold for these keys only; a low value is not a guarantee."
  )
  invisible(x)
}
