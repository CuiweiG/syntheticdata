test_that("parametric synthesis works", {
  set.seed(42)
  real <- data.frame(age = rnorm(100, 65, 10), sbp = rnorm(100, 130, 20),
                     sex = sample(c("M","F"), 100, replace = TRUE))
  syn <- synthesize(real, method = "parametric", seed = 1)
  expect_s3_class(syn, "synthetic_data")
  expect_equal(nrow(syn$synthetic), 100)
  expect_equal(names(syn$synthetic), names(real))
  expect_no_error(print(syn))
})

test_that("bootstrap synthesis works", {
  real <- data.frame(x = rnorm(50), y = rnorm(50))
  syn <- synthesize(real, method = "bootstrap", seed = 1)
  expect_equal(nrow(syn$synthetic), 50)
})

test_that("noise synthesis works", {
  real <- data.frame(x = rnorm(50), cat = sample(letters[1:3], 50, replace = TRUE))
  syn <- synthesize(real, method = "noise", seed = 1)
  expect_equal(nrow(syn$synthetic), 50)
})

test_that("custom n works", {
  real <- data.frame(x = 1:10)
  syn <- synthesize(real, n = 50, seed = 1)
  expect_equal(nrow(syn$synthetic), 50)
})

test_that("seed gives reproducibility", {
  real <- data.frame(x = rnorm(50))
  s1 <- synthesize(real, seed = 42)
  s2 <- synthesize(real, seed = 42)
  expect_equal(s1$synthetic$x, s2$synthetic$x)
})

test_that("a seeded call leaves the caller's RNG state alone", {
  real <- data.frame(x = rnorm(50), y = rnorm(50))
  set.seed(7)
  before <- .Random.seed
  synthesize(real, seed = 42)
  expect_identical(.Random.seed, before)

  local_mocked_bindings(.synth_parametric = function(...) stop("no fit"))
  expect_error(synthesize(real, seed = 42), "no fit")
  expect_identical(.Random.seed, before)
})

test_that("seed must be a single whole number", {
  real <- data.frame(x = rnorm(20))
  expect_error(synthesize(real, seed = 1.5), "seed")
  expect_error(synthesize(real, seed = c(1, 2)), "seed")
  expect_error(synthesize(real, seed = "a"), "seed")
  expect_no_error(synthesize(real, seed = -3))
})

# A table whose row names and attributes carry a unique string, to find
# out where the real records end up.
marked_table <- function(marker) {
  real <- data.frame(age = seq(30, 79), sbp = seq(100, 198, by = 2) + 0.5)
  rownames(real) <- paste0(marker, "-", seq_len(nrow(real)))
  attr(real, "source") <- marker
  attr(real$age, "label") <- marker
  real
}

holds_marker <- function(object, marker) {
  length(grepRaw(marker, serialize(object, NULL, xdr = FALSE),
                 fixed = TRUE)) > 0
}

test_that("the real table is kept by default and reported as kept", {
  real <- marked_table("KEPT-7c1f")
  syn <- synthesize(real, seed = 1)
  expect_true(syn$retains_real)
  # `$synthetic` and `$real` stay the first two elements, as in 0.1.1; the
  # parametric method adds the roles of the columns at the end
  expect_named(syn, c("synthetic", "real", "method", "n_original",
                      "n_synthetic", "variables", "retains_real", "roles"))
  expect_identical(syn$roles, c(age = "continuous", sbp = "continuous"))
  expect_equal(as.data.frame(syn$real), real, ignore_attr = TRUE)
  expect_true(holds_marker(syn, "KEPT-7c1f"))
  expect_message(print(syn), "Real data retained in")
})

test_that("retain_real = FALSE gives an object without the real records", {
  marker <- "GONE-52ab"
  real <- marked_table(marker)
  for (m in c("parametric", "bootstrap", "noise")) {
    syn <- synthesize(real, method = m, seed = 1, retain_real = FALSE)
    expect_false(syn$retains_real)
    expect_null(syn$real)
    expect_false("real" %in% names(syn))
    expect_false(holds_marker(syn, marker))

    path <- tempfile(fileext = ".rds")
    saveRDS(syn, path)
    back <- readRDS(path)
    unlink(path)
    expect_identical(back, syn)
    expect_false(holds_marker(back, marker))
    expect_false(holds_marker(back$synthetic, marker))
  }
  expect_message(print(syn), "Real data retained: no")
  expect_error(synthesize(real, retain_real = NA), "retain_real")
})

test_that("names on the elements of a column are not copied", {
  marker <- "NAME-3e7a"
  ids <- paste0(marker, "-", seq_len(30))
  real <- tibble::tibble(
    x = stats::setNames(seq(1, 30) + 0.5, ids),
    g = stats::setNames(rep(c("a", "b", "c"), 10), ids)
  )
  for (m in c("bootstrap", "noise")) {
    syn <- synthesize(real, method = m, seed = 1, retain_real = FALSE)
    expect_null(names(syn$synthetic$x))
    expect_null(names(syn$synthetic$g))
    expect_false(holds_marker(syn, marker))
  }
})

test_that("column attributes such as labels are not copied", {
  marker <- "ATTR-5d0c"
  plain <- data.frame(
    age = seq(30, 79) + 0.5,
    sbp = seq(100, 198, by = 2) + 0.5,
    site = rep(c("A", "B"), 25),
    grp = factor(rep(c("x", "y"), 25), levels = c("x", "y", "z")),
    day = as.Date("2020-01-01") + seq_len(50),
    when = as.POSIXct("2020-01-01 08:00", tz = "UTC") + 60 * seq_len(50)
  )
  for (real in list(plain, tibble::as_tibble(plain))) {
    attr(real$age, "label") <- paste(marker, "age in years")
    attr(real$site, "labels") <- stats::setNames(c("A", "B"),
                                                 paste(marker, c("a", "b")))
    attr(real$sbp, "note") <- marker
    attr(real$sbp, "units") <- marker
    attr(real$site, "levels") <- marker
    attr(real$grp, "note") <- marker
    attr(real$day, "note") <- marker
    attr(real$day, "tzone") <- marker
    attr(real, "source") <- marker
    for (m in c("parametric", "bootstrap", "noise")) {
      syn <- synthesize(real, method = m, seed = 1, retain_real = FALSE)
      expect_false(holds_marker(syn, marker))

      path <- tempfile(fileext = ".rds")
      saveRDS(syn, path)
      back <- readRDS(path)
      unlink(path)
      expect_false(holds_marker(back, marker))
      if (m != "parametric") {
        expect_identical(levels(back$synthetic$grp), c("x", "y", "z"))
        expect_s3_class(back$synthetic$day, "Date")
        expect_identical(attr(back$synthetic$when, "tzone"), "UTC")
      }
    }
  }
})

test_that("time units and S4 slots are kept", {
  wait <- as.difftime(c(5, 10, 20), units = "mins")
  out <- .plain_tibble(list(wait = wait))
  expect_identical(units(out$wait), "mins")

  # an S4 class that extends numeric stores its slot as an attribute
  env <- environment()
  setClass("sd_test_tagged", contains = "numeric",
           slots = c(tag = "character"), where = env)
  on.exit(removeClass("sd_test_tagged", where = env), add = TRUE)
  x <- new("sd_test_tagged", c(1, 2, 3), tag = "kept")
  out <- .plain_tibble(list(x = x))
  expect_true(isS4(out$x))
  expect_identical(out$x@tag, "kept")
})

test_that("resampling methods keep every factor level of the input", {
  real <- data.frame(x = c(1.5, 2.5, 4, 8), g = factor(c("a", "b", "b", "c")))
  syn <- synthesize(real, method = "bootstrap", n = 1, seed = 3,
                    retain_real = FALSE)
  expect_identical(levels(syn$synthetic$g), levels(real$g))
})

test_that("resampling methods keep the contrasts set on a factor", {
  real <- data.frame(x = c(1.5, 2.5, 4, 8, 9.5, 11),
                     g = factor(c("a", "b", "c", "a", "b", "c")))
  contrasts(real$g) <- stats::contr.sum(3)
  for (m in c("bootstrap", "noise")) {
    syn <- synthesize(real, method = m, seed = 3, retain_real = FALSE)
    expect_identical(attr(syn$synthetic$g, "contrasts"),
                     attr(real$g, "contrasts"))
  }
})

test_that("a seeded call leaves no RNG state behind where there was none", {
  real <- data.frame(x = seq(1, 30) + 0.5, y = rev(seq(1, 30))^2)
  old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (!is.null(old)) rm(".Random.seed", envir = globalenv())
  left_behind <- tryCatch({
    synthesize(real, seed = 42)
    exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  }, finally = {
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  })
  expect_false(left_behind)
})

test_that("resampling methods can return real rows unchanged", {
  real <- data.frame(x = c(1.5, 2.5, 4, 8), g = c("a", "b", "b", "c"))
  syn <- synthesize(real, method = "bootstrap", n = 40, noise_level = 0,
                    seed = 3, retain_real = FALSE)
  key <- function(d) paste(d$x, d$g)
  expect_true(all(key(syn$synthetic) %in% key(real)))
})

test_that("a missing value stays in the cells drawn from its row", {
  real <- data.frame(key = paste0("r", 1:30), x = c(NA, seq(2, 30) + 0.5),
                     y = c(seq(1, 29)^2, NA))
  for (m in c("bootstrap", "noise")) {
    syn <- synthesize(real, method = m, n = 200, seed = 4,
                      retain_real = FALSE)$synthetic
    expect_true(any(syn$key == "r1") && any(syn$key == "r30"))
    expect_identical(is.na(syn$x), syn$key == "r1")
    expect_identical(is.na(syn$y), syn$key == "r30")
  }
})

test_that("the parametric method keeps missing values in numeric columns", {
  real <- data.frame(age = c(NA, seq(31, 59)), sbp = seq(100, 158, by = 2),
                     wt = c(seq(50, 77), NA, NA))
  expect_no_error(syn <- synthesize(real, n = 600, seed = 1))
  out <- syn$synthetic
  # 1 and 2 of the 30 real rows have a missing value; over 600 draws the
  # rates have standard errors of 0.007 and 0.010
  expect_lt(abs(mean(is.na(out$age)) - 1 / 30), 0.03)
  expect_lt(abs(mean(is.na(out$wt)) - 2 / 30), 0.04)
  expect_false(anyNA(out$sbp))
  # no real row has both values missing
  expect_false(any(is.na(out$age) & is.na(out$wt)))
  expect_type(out$age, "integer")
  expect_no_error(synthesize(real, method = "bootstrap", seed = 1))
})

test_that("the parametric method names columns that are all NA", {
  real <- data.frame(x = seq(1, 30) + 0.5, kept = rep(c("a", "b"), 15),
                     chr_na = NA_character_,
                     fct_na = factor(NA, levels = c("a", "b")),
                     lgl_na = NA)
  err <- expect_error(synthesize(real, seed = 1), "observed value")
  for (col in c("chr_na", "fct_na", "lgl_na")) {
    expect_match(conditionMessage(err), col)
  }
  expect_no_match(conditionMessage(err), "kept")
  expect_error(synthesize(real["chr_na"], n = 0, seed = 1), "observed value")
  expect_no_error(synthesize(real, method = "bootstrap", seed = 1))
  # a numeric column without observed values is named in the same way
  real$num_na <- NA_real_
  err <- expect_error(synthesize(real, seed = 1), "observed value")
  expect_match(conditionMessage(err), "num_na")
})

test_that("parametric synthesis returns categorical columns in their type", {
  real <- data.frame(x = rnorm(30),
                     g = factor(rep(c("lo", "hi", "mid"), 10)),
                     flag = rep(c(TRUE, FALSE), 15))
  expect_message(syn <- synthesize(real, seed = 1)$synthetic, "\"g\"")
  expect_s3_class(syn$g, "factor")
  expect_identical(levels(syn$g), levels(real$g))
  expect_type(syn$flag, "logical")
  expect_setequal(unique(as.character(syn$g)), levels(real$g))
})

test_that("n and noise_level are checked", {
  real <- data.frame(x = seq(1, 30) + 0.5, y = rev(seq(1, 30))^2)
  for (bad in list(-1, 2.5, c(1, 2), NA, "a", Inf)) {
    expect_error(synthesize(real, n = bad, seed = 1), "`n`", fixed = TRUE)
  }
  for (bad in list(-0.1, NA, Inf, c(0.1, 0.2), "a")) {
    expect_error(
      synthesize(real, method = "noise", noise_level = bad, seed = 1),
      "`noise_level`", fixed = TRUE
    )
  }
  expect_no_error(synthesize(real, method = "bootstrap", n = 1L,
                             noise_level = 0, seed = 1))
})

test_that("a table without rows gives no records and no false count", {
  real <- data.frame(x = numeric(0), y = numeric(0), g = character(0))
  for (m in c("parametric", "bootstrap", "noise")) {
    expect_error(synthesize(real, method = m, n = 5, seed = 1), "no rows")
  }
  for (m in c("bootstrap", "noise")) {
    syn <- synthesize(real, method = m, seed = 1)
    expect_equal(dim(syn$synthetic), c(0L, 3L))
    expect_equal(syn$n_synthetic, 0)
  }
  expect_equal(dim(synthesize(real["g"], seed = 1)$synthetic), c(0L, 1L))
  # the copula needs two rows; categorical columns alone need one
  one <- data.frame(x = 1.5, g = "a")
  expect_error(synthesize(one, n = 5, seed = 1), "at least two rows")
  expect_equal(nrow(synthesize(one["g"], n = 5, seed = 1)$synthetic), 5L)
  # two rows are enough to draw from, but not to estimate a correlation
  two <- data.frame(x = c(1.5, 2.5), y = c(3, 1))
  expect_warning(drawn <- synthesize(two, n = 5, seed = 1),
                 "could not be estimated")
  expect_equal(dim(drawn$synthetic), c(5L, 2L))
})

test_that("the parametric method works for n = 0", {
  real <- data.frame(x = seq(1, 30) + 0.5, y = rev(seq(1, 30))^2,
                     g = rep(c("a", "b", "c"), 10))
  syn <- synthesize(real, n = 0, seed = 1)
  expect_equal(dim(syn$synthetic), c(0L, 3L))
  expect_named(syn$synthetic, names(real))
})

test_that("degenerate inputs are handled", {
  one <- synthesize(data.frame(x = rnorm(30)), seed = 1)
  expect_equal(dim(one$synthetic), c(30L, 1L))

  flat <- synthesize(data.frame(x = rnorm(30), k = 5), seed = 1)
  expect_true(all(flat$synthetic$k == 5))

  # identical columns make the correlation matrix of the scores singular
  x <- rnorm(30)
  twin <- synthesize(data.frame(a = x, b = x, c = rnorm(30)), seed = 1)
  expect_false(anyNA(twin$synthetic))

  # with fewer than 10 rows the columns are drawn as uncorrelated
  expect_warning(
    small <- synthesize(data.frame(x = c(1, 2, 4), y = c(3, 1, 2)), seed = 1),
    "x ~ y"
  )
  expect_equal(nrow(small$synthetic), 3)
})

test_that("bootstrap and noise warn when noise blurs few whole numbers", {
  withr::local_seed(91)
  real <- data.frame(years = round(rnorm(100, 60, 12)),
                     sbp = rnorm(100, 130, 15),
                     smoker = rbinom(100, 1, 0.3),
                     score = sample(0:4, 100, TRUE),
                     sex = sample(c("F", "M"), 100, TRUE))
  for (m in c("bootstrap", "noise")) {
    shown <- capture_warnings(syn <- synthesize(real, method = m, seed = 1))
    expect_length(shown, 1L)
    # the 0/1 column and the five-point score are named; `years` holds
    # whole numbers too, but too many distinct ones
    expect_match(shown, "2 numeric columns")
    expect_match(shown, "smoker")
    expect_match(shown, "score")
    expect_no_match(shown, "years|sbp|sex")
    expect_match(shown,
                 "below\\s+the\\s+smallest\\s+or\\s+above\\s+the\\s+largest")
    # the columns come back as before: double, as non-integer values, some
    # of them outside the observed range, as the warning says
    expect_type(syn$synthetic$smoker, "double")
    expect_false(all(syn$synthetic$smoker %in% c(0, 1)))
    expect_true(any(syn$synthetic$smoker < 0 | syn$synthetic$smoker > 1))
    expect_true(any(syn$synthetic$score < 0 | syn$synthetic$score > 4))
    expect_type(syn$synthetic$sex, "character")
    # without noise there is nothing to warn about, and a logical or factor
    # column is copied
    expect_no_warning(synthesize(real, method = m, noise_level = 0,
                                 seed = 1))
    coded <- real
    coded$smoker <- real$smoker == 1
    coded$score <- factor(real$score)
    expect_no_warning(synthesize(coded, method = m, seed = 1))
  }
  # the parametric method keeps such columns discrete
  expect_no_warning(synthesize(real, seed = 1))
})

test_that("few values that are not whole numbers give no warning", {
  # two distinct values make the column ordinal, but 0.5 and 1.5 are not
  # whole numbers, so the noise does not turn counts into fractions
  withr::local_seed(92)
  real <- data.frame(x = rnorm(60), half = sample(c(0.5, 1.5), 60, TRUE))
  for (m in c("bootstrap", "noise")) {
    expect_no_warning(synthesize(real, method = m, seed = 1))
  }
  # shifted to 1 and 2, the same column is named
  real$half <- real$half + 0.5
  expect_warning(synthesize(real, method = "bootstrap", seed = 1),
                 "few distinct whole numbers")
})
