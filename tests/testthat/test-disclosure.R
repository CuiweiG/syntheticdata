# Reference values from synthpop::disclosure(), first synthesis, in the
# order of the rows of disclosure_risk()
synthpop_disclosure <- function(syn, real, keys, target, ...) {
  out <- NULL
  utils::capture.output(
    out <- synthpop::disclosure(syn, real, keys = keys, target = target,
                                print.flag = FALSE, ...)
  )
  c(unlist(out$ident[1, c("UiO", "UiS", "UiOiS", "repU")]),
    unlist(out$attrib[1, c("Dorig", "Dsyn", "iS", "DiS", "DiSCO",
                           "DiSDiO")]))
}

# Every comparison must have records counted in DiSCO, so that none can
# pass on zeros.
expect_matches_synthpop <- function(syn, real, keys, target, ...) {
  mine <- disclosure_risk(syn, keys = keys, target = target, real = real)
  theirs <- synthpop_disclosure(syn, real, keys, target, ...)
  expect_equal(mine$measure, names(theirs))
  expect_equal(mine$percent, unname(theirs), tolerance = 1e-12)
  expect_gt(mine$count[mine$measure == "DiSCO"], 0)
}

# Eight real and nine synthetic records whose measures can be counted by
# hand. Real record 1 has a key combination that is unique in both tables,
# with the same target in both; (a, y) has a constant target in the real
# table only; (b, x) has a constant target in the synthetic table only;
# (b, y) is absent from the synthetic table; record 7 has a missing target
# and record 8 a missing key.
small_tables <- function() {
  real <- data.frame(
    k1 = c("a", "a", "a", "b", "b", "b", "c", NA),
    k2 = c("x", "y", "y", "x", "x", "y", "x", "x"),
    t = c("p", "p", "p", "p", "q", "q", NA, "q"),
    stringsAsFactors = TRUE
  )
  syn <- data.frame(
    k1 = c("a", "a", "a", "b", "b", "c", "c", NA, "d"),
    k2 = c("x", "y", "y", "x", "x", "x", "x", "x", "z"),
    t = c("p", "p", "q", "q", "q", NA, NA, "p", "q"),
    stringsAsFactors = TRUE
  )
  list(real = real, syn = syn)
}

random_tables <- function(n_real = 300, n_syn = 280, seed = 11) {
  withr::local_seed(seed)
  draw <- function(n) {
    data.frame(
      sex = factor(sample(c("F", "M"), n, TRUE)),
      agegr = factor(sample(c("a", "b", "c", "d"), n, TRUE)),
      region = factor(sample(paste0("r", 1:12), n, TRUE)),
      smoke = factor(sample(c("no", "yes", "ex"), n, TRUE,
                            c(0.6, 0.3, 0.1)))
    )
  }
  list(real = draw(n_real), syn = draw(n_syn))
}

test_that("the measures of a small example equal the counts made by hand", {
  tabs <- small_tables()
  got <- disclosure_risk(tabs$syn, keys = c("k1", "k2"), target = "t",
                         real = tabs$real)
  expect_s3_class(got, "disclosure_assessment")
  expect_named(got, c("measure", "type", "percent", "count", "n", "table",
                      "description"))
  expect_equal(got$measure, c("UiO", "UiS", "UiOiS", "repU", "Dorig",
                              "Dsyn", "iS", "DiS", "DiSCO", "DiSDiO"))
  expect_equal(got$type, rep(c("identity", "attribute"), c(4L, 6L)))
  expect_equal(got$count, c(4L, 3L, 3L, 2L, 6L, 7L, 7L, 5L, 3L, 2L))
  expect_equal(got$n, c(8L, 9L, 8L, 8L, 8L, 9L, 8L, 8L, 8L, 8L))
  expect_equal(got$table == "synthetic", got$measure %in% c("UiS", "Dsyn"))
  expect_equal(got$percent, 100 * got$count / got$n)
  expect_false(anyNA(got$description))
  expect_equal(attr(got, "keys"), c("k1", "k2"))
  expect_equal(attr(got, "target"), "t")
  expect_no_error(print(got))
})

test_that("the small example agrees with synthpop::disclosure()", {
  skip_if_not_installed("synthpop")
  # agreement was checked against synthpop 1.9-2; a later version may
  # differ, so these comparisons do not run on CRAN
  skip_on_cran()
  tabs <- small_tables()
  expect_matches_synthpop(tabs$syn, tabs$real, c("k1", "k2"), "t")
})

test_that("random categorical tables agree with synthpop::disclosure()", {
  skip_if_not_installed("synthpop")
  skip_on_cran()
  tabs <- random_tables()
  keys <- c("sex", "agegr", "region")
  expect_matches_synthpop(tabs$syn, tabs$real, keys, "smoke")
  # a single key, and keys named in another order than the columns; one
  # region gets a constant target so that DiSCO is not zero
  constant <- tabs$syn
  constant$smoke[constant$region == "r5"] <- "no"
  constant$agegr[constant$region == "r5"] <- "a"
  expect_matches_synthpop(constant, tabs$real, "region", "smoke")
  expect_matches_synthpop(constant, tabs$real, c("region", "sex"), "agegr")
  # records copied from the real table
  withr::local_seed(3)
  copied <- tabs$real[sample(nrow(tabs$real), replace = TRUE), ]
  expect_matches_synthpop(copied, tabs$real, keys, "smoke")
  # character columns in both tables
  as_text <- function(tbl) {
    tbl[] <- lapply(tbl, as.character)
    tbl
  }
  expect_matches_synthpop(as_text(tabs$syn), as_text(tabs$real), keys,
                          "smoke")
  # levels of a key and of the target that only one table holds
  fewer <- tabs$syn[tabs$syn$smoke != "ex" & tabs$syn$region != "r3", ]
  expect_matches_synthpop(droplevels(fewer), tabs$real, keys, "smoke")
  fewer <- droplevels(tabs$real[tabs$real$smoke != "yes", ])
  expect_matches_synthpop(tabs$syn, fewer, keys, "smoke")
})

test_that("a constant target within every key combination agrees", {
  skip_if_not_installed("synthpop")
  skip_on_cran()
  tabs <- random_tables()
  # the target is a function of one key, so every key combination holds one
  # target value in both tables and every match is a correct attribution
  for (name in c("real", "syn")) {
    tabs[[name]]$band <- factor(
      ifelse(tabs[[name]]$agegr %in% c("a", "b"), "low", "high")
    )
  }
  keys <- c("sex", "agegr", "region")
  expect_matches_synthpop(tabs$syn, tabs$real, keys, "band")
  got <- disclosure_risk(tabs$syn, keys, "band", real = tabs$real)
  value <- stats::setNames(got$percent, got$measure)
  expect_equal(value[["Dorig"]], 100)
  expect_equal(value[["Dsyn"]], 100)
  expect_equal(value[["DiSCO"]], value[["iS"]])
  expect_equal(value[["DiSDiO"]], value[["DiSCO"]])
})

test_that("missing values in keys and target agree with synthpop", {
  skip_if_not_installed("synthpop")
  skip_on_cran()
  tabs <- random_tables()
  keys <- c("sex", "agegr", "region")
  real <- tabs$real
  real$smoke[c(3, 50, 77)] <- NA
  real$region[c(5, 9)] <- NA
  syn <- tabs$syn
  syn$smoke[c(1, 2)] <- NA
  syn$region[4] <- NA
  # missing values in both tables
  expect_matches_synthpop(syn, real, keys, "smoke")
  # in one table only. With a factor target that has missing values in
  # the real table only, or in the synthetic table only, synthpop stops
  # unless compare.synorig = FALSE is set (both directions need it)
  expect_matches_synthpop(tabs$syn, real, keys, "smoke",
                          compare.synorig = FALSE)
  expect_matches_synthpop(syn, tabs$real, keys, "smoke",
                          compare.synorig = FALSE)
  # with a factor key that has them in one table only it does not
  only_key <- tabs$real
  only_key$region[c(5, 9)] <- NA
  expect_matches_synthpop(tabs$syn, only_key, keys, "smoke")
  only_key <- tabs$syn
  only_key$region[4] <- NA
  expect_matches_synthpop(only_key, tabs$real, keys, "smoke")
})

test_that("numeric and logical columns agree with synthpop::disclosure()", {
  skip_if_not_installed("synthpop")
  skip_on_cran()
  withr::local_seed(5)
  real <- data.frame(k1 = sample(1:5, 200, TRUE),
                     k2 = sample(c(TRUE, FALSE), 200, TRUE),
                     k3 = sample(1:9, 200, TRUE),
                     t = sample(0:1, 200, TRUE))
  syn <- data.frame(k1 = sample(1:6, 150, TRUE),
                    k2 = sample(c(TRUE, FALSE), 150, TRUE),
                    k3 = sample(1:9, 150, TRUE),
                    t = sample(0:1, 150, TRUE))
  expect_matches_synthpop(syn, real, c("k1", "k2", "k3"), "t")

  # survey data with a numeric key (age in years), factors with missing
  # values and a numeric target with many values
  survey <- synthpop::SD2011[1:1500, c("sex", "age", "edu", "marital",
                                       "ls", "income")]
  shuffled <- survey
  for (col in c("edu", "marital", "ls", "income")) {
    shuffled[[col]] <- sample(shuffled[[col]])
  }
  shuffled <- shuffled[sample(1500, 1200), ]
  keys <- c("sex", "age", "edu", "marital")
  expect_matches_synthpop(shuffled, survey, keys, "ls")
  # The real table holds income values that the synthetic one lacks. The
  # comparison is valid all the same because income has missing values in
  # both tables; without them synthpop misaligns the categories of such a
  # target (see the next test).
  expect_true(anyNA(survey$income) && anyNA(shuffled$income))
  expect_gt(length(setdiff(survey$income, shuffled$income)), 0)
  expect_matches_synthpop(shuffled, survey, keys, "income")
})

test_that("a numeric value in one table only is counted as by hand", {
  # As text "10" and "11" sort before "9". The target value 11 is in the
  # real table only. Keys a and b hold one target value in both tables,
  # the same one; c and d hold one value in each table, but another one in
  # the synthetic table than in the real one.
  real <- data.frame(k = c("a", "a", "b", "b", "c", "d"),
                     t = c(9, 9, 10, 10, 9, 11))
  syn <- data.frame(k = c("a", "b", "b", "c", "d"),
                    t = c(9, 10, 10, 10, 9))
  got <- disclosure_risk(syn, "k", "t", real = real)
  expect_equal(got$measure, c("UiO", "UiS", "UiOiS", "repU", "Dorig",
                              "Dsyn", "iS", "DiS", "DiSCO", "DiSDiO"))
  expect_equal(got$count, c(2L, 3L, 2L, 2L, 6L, 5L, 6L, 6L, 4L, 4L))

  # a single numeric key with a value, 11, that the synthetic table lacks
  real <- data.frame(k = c(9, 10, 10, 11), t = c("p", "q", "q", "p"))
  syn <- data.frame(k = c(9, 10, 10), t = c("p", "q", "q"))
  got <- disclosure_risk(syn, "k", "t", real = real)
  expect_equal(got$count, c(2L, 1L, 1L, 1L, 4L, 3L, 3L, 3L, 3L, 3L))
})

test_that("a whole number is one category as integer, double or label", {
  real <- data.frame(k = c(100000L, 200000L, 100000L, 200000L),
                     t = c(200000L, 100000L, 200000L, 100000L))
  as_double <- data.frame(k = as.numeric(real$k), t = as.numeric(real$t))
  expect_equal(as.character(as_double$k[1]), "1e+05")
  as_label <- data.frame(k = factor(c("100000", "200000"))[c(1, 2, 1, 2)],
                         t = factor(c("100000", "200000"))[c(2, 1, 2, 1)])
  for (syn in list(as_double, as_label)) {
    got <- disclosure_risk(syn, "k", "t", real = real)
    count <- stats::setNames(got$count, got$measure)
    expect_equal(count[["iS"]], nrow(real))
    expect_equal(count[["DiS"]], nrow(real))
    expect_equal(count[["DiSCO"]], nrow(real))
    expect_equal(got, disclosure_risk(real, "k", "t", real = real))
  }
  # other numbers keep the text as.character() gives them
  expect_equal(.category_text(c(-0, 0.5, 1e15, 123456789012, NA, -3e5)),
               c("0", "0.5", "1e+15", "123456789012", NA, "-300000"))
  expect_equal(.category_text(as.Date("2026-01-05")), "2026-01-05")
})

test_that("a text value with an exponent is not the whole number", {
  # Only numbers are rewritten: a whole double is written without an
  # exponent, and text is compared as it stands and never parsed. The text
  # "1e+05" is what as.character() gives for the double 100000, but here
  # the double is the category "100000", so the two do not match and no
  # real record finds its key in the synthetic table.
  real <- data.frame(k = c("1e+05", "2e+05", "1e+05", "2e+05"),
                     t = c("p", "q", "p", "q"))
  syn <- data.frame(k = c(100000, 200000, 100000, 200000), t = real$t)
  expect_equal(as.character(syn$k), real$k)
  got <- disclosure_risk(syn, "k", "t", real = real)
  count <- stats::setNames(got$count, got$measure)
  expect_equal(count[["iS"]], 0L)
  expect_equal(count[["DiSCO"]], 0L)
  # the same keys as text in both tables do match
  same <- disclosure_risk(real, "k", "t", real = real)
  expect_equal(same$count[same$measure == "iS"], nrow(real))
})

test_that("values are compared as text, and labels cannot run together", {
  tabs <- small_tables()
  keys <- c("k1", "k2")
  expected <- disclosure_risk(tabs$syn, keys, "t", real = tabs$real)
  # a factor in one table and a character column in the other
  text <- tabs$syn
  text[] <- lapply(text, as.character)
  expect_equal(disclosure_risk(text, keys, "t", real = tabs$real), expected)

  # the value "Missing" is not a missing value, and a separator inside a
  # value does not join two key combinations
  real <- data.frame(k1 = c("a | b", "a", NA, "Missing"),
                     k2 = c("c", "b | c", "c", "c"))
  got <- disclosure_risk(real, keys, real = real)
  expect_equal(got$count[got$measure == "UiO"], 4L)
  expect_equal(got$count[got$measure == "repU"], 4L)
})

test_that("without a target only the identity measures are returned", {
  tabs <- small_tables()
  both <- disclosure_risk(tabs$syn, c("k1", "k2"), "t", real = tabs$real)
  got <- disclosure_risk(tabs$syn, c("k1", "k2"), real = tabs$real)
  expect_equal(got$measure, c("UiO", "UiS", "UiOiS", "repU"))
  expect_equal(got$count, both$count[1:4])
  expect_null(attr(got, "target"))
  expect_no_error(print(got))
})

test_that("a synthetic_data object is accepted, with or without real data", {
  tabs <- random_tables(n_real = 120)
  kept <- synthesize(tabs$real, method = "bootstrap", seed = 1)
  dropped <- synthesize(tabs$real, method = "bootstrap", seed = 1,
                        retain_real = FALSE)
  keys <- c("sex", "agegr", "region")
  from_object <- disclosure_risk(kept, keys, "smoke")
  expect_equal(disclosure_risk(dropped, keys, "smoke", real = tabs$real),
               from_object)
  expect_equal(disclosure_risk(kept$synthetic, keys, "smoke",
                               real = tabs$real), from_object)
  expect_error(disclosure_risk(dropped, keys, "smoke"), "real")
})

test_that("unusable arguments are refused", {
  tabs <- small_tables()
  real <- tabs$real
  syn <- tabs$syn
  expect_error(disclosure_risk(syn, "k1", "t"), "real")
  expect_error(disclosure_risk(syn, "k1", "t", real = 1), "data frame")
  expect_error(disclosure_risk(1:3, "k1", "t", real = real),
               "synthetic_data")
  expect_error(disclosure_risk(syn, character(0), real = real), "keys")
  expect_error(disclosure_risk(syn, 1, real = real), "keys")
  expect_error(disclosure_risk(syn, c("k1", "k1"), real = real), "twice")
  expect_error(disclosure_risk(syn, "k1", c("k2", "t"), real = real),
               "target")
  expect_error(disclosure_risk(syn, c("k1", "t"), "t", real = real),
               "target")
  expect_error(disclosure_risk(syn, c("k1", "zip"), "t", real = real),
               "zip")
  expect_error(disclosure_risk(syn[, c("k1", "k2")], "k1", "t",
                               real = real), "must be in the real")
  expect_error(disclosure_risk(syn[0, ], "k1", "t", real = real),
               "at least one record")
  nested <- real
  nested$k1 <- I(as.list(seq_len(nrow(real))))
  expect_error(disclosure_risk(syn, "k1", "t", real = nested),
               "cannot be read as categories")
  twice <- real
  names(twice) <- c("k1", "k1", "t")
  expect_error(disclosure_risk(syn, "k1", "t", real = twice),
               "more than once")
  twice <- syn
  names(twice) <- c("k1", "t", "t")
  expect_error(disclosure_risk(twice, "k1", "t", real = real),
               "more than once")
  # a repeated name among the columns that are not used does no harm
  expect_no_error(disclosure_risk(twice, "k1", real = real))
})

test_that("a subset of the result prints without the columns it lost", {
  tabs <- small_tables()
  got <- disclosure_risk(tabs$syn, c("k1", "k2"), "t", real = tabs$real)
  shown <- function(x) {
    paste(c(cli::cli_fmt(out <- utils::capture.output(print(x))), out),
          collapse = "\n")
  }
  full <- shown(got)
  expect_match(full, "Read repU against UiO.", fixed = TRUE)
  expect_match(full, "Read DiSCO against Dorig.", fixed = TRUE)

  # without the columns the lines are made of, it prints as a tibble
  expect_no_warning(narrow <- shown(got[, c("measure", "type")]))
  expect_no_match(narrow, "of records", fixed = TRUE)
  expect_no_match(narrow, "Disclosure measures", fixed = TRUE)
  expect_match(narrow, "DiSDiO", fixed = TRUE)

  # a reading line names only measures that are among the rows
  first <- shown(got[1:2, ])
  expect_match(first, "UiS: 33.33% (3 of 9 synthetic records)", fixed = TRUE)
  expect_no_match(first, "repU", fixed = TRUE)
  expect_no_match(first, "DiSCO", fixed = TRUE)
  expect_match(shown(got[c(1, 4, 9), ]), "Read repU against UiO.",
               fixed = TRUE)
  expect_no_match(shown(got[c(1, 4, 9), ]), "Dorig", fixed = TRUE)
})

test_that("privacy_risk() points to disclosure_risk() for a category", {
  withr::local_seed(42)
  real <- data.frame(age = rnorm(60, 65, 10), sbp = rnorm(60, 130, 20),
                     sex = sample(c("F", "M"), 60, replace = TRUE))
  syn <- synthesize(real, seed = 1)
  pr <- privacy_risk(syn, sensitive_cols = "sex", seed = 1)
  row <- pr[pr$metric == "attribute_disclosure_sex", ]
  expect_equal(row$status, "not_estimable")
  expect_match(row$reason, "disclosure_risk()", fixed = TRUE)
})
