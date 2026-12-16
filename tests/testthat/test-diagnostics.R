# The helpers behind the structural, general-utility and copying rows of
# validate_synthetic(). Every value is checked against a second route: a
# loop over the categories, a closed form, synthpop, or a simulation.

# ---- comparable values ---------------------------------------------------

test_that("values are made comparable without losing a distinction", {
  # a factor and a character column with the same labels agree
  expect_identical(.comparable(factor(c("b", "a"))), c("b", "a"))
  expect_identical(.comparable(c("b", "a")), c("b", "a"))
  expect_identical(.comparable(ordered(c("b", "a"), levels = c("b", "a"))),
                   c("b", "a"))
  # numbers keep every binary digit
  x <- c(0.1 + 0.2, 0.3)
  expect_identical(.comparable(x), x)
  expect_false(.comparable(x)[1] == .comparable(x)[2])
  # integers and doubles of the same value agree
  expect_identical(.comparable(1:3), c(1, 2, 3))
  # times become the numbers behind them
  expect_identical(.comparable(as.Date("2020-01-02")), 18263)
  expect_identical(.comparable(as.difftime(3, units = "mins")), 3)
  # logical columns keep their two values apart
  expect_identical(.comparable(c(TRUE, FALSE, NA)), c("TRUE", "FALSE", NA))
})

test_that("codes of two columns run over the values of both", {
  code <- .category_codes(c("a", "b", "b"), c("b", "c"))
  expect_equal(code$n, 3L)
  expect_identical(code$x, c(1L, 2L, 2L))
  expect_identical(code$y, c(2L, 3L))
  # a missing value is a value of its own and matches itself
  code <- .category_codes(c(1, NA, 2), c(NA, NA))
  expect_equal(code$n, 3L)
  expect_identical(code$y, c(2L, 2L))
})

# ---- one-way total variation distance ------------------------------------

tvd_by_hand <- function(x, y) {
  values <- unique(c(as.character(x), as.character(y)))
  share <- function(v, value) {
    if (is.na(value)) sum(is.na(v)) / length(v)
    else sum(!is.na(v) & as.character(v) == value) / length(v)
  }
  total <- 0
  for (value in values) total <- total + abs(share(x, value) - share(y, value))
  total / 2
}

test_that("the total variation distance agrees with a loop over the values", {
  withr::local_seed(11)
  cases <- list(
    list(sample(c("a", "b", "c"), 200, TRUE), sample(c("a", "b"), 150, TRUE)),
    list(sample(0:3, 90, TRUE), sample(0:5, 400, TRUE)),
    list(c(TRUE, TRUE, FALSE, NA), c(FALSE, NA, NA, TRUE)),
    list(factor(c("x", "y", "y")), c("y", "z", "z")),
    list(rep("one", 30), rep("one", 7))
  )
  for (case in cases) {
    expect_equal(.tvd(case[[1]], case[[2]]),
                 tvd_by_hand(case[[1]], case[[2]]))
  }
})

test_that("the total variation distance has its closed-form values", {
  # the same marginal gives zero, disjoint values give one
  expect_equal(.tvd(c("a", "b", "b"), c("b", "a", "b")), 0)
  expect_equal(.tvd(c("a", "a"), c("b", "b", "b")), 1)
  # one value moved from the first to the second of two categories
  expect_equal(.tvd(c(1, 1, 1, 2), c(1, 1, 2, 2)), 0.25)
  # a rate of missing values that differs by a fifth
  expect_equal(.tvd(c(1, 1, 1, 1, NA), c(1, 1, 1, NA, NA)), 0.2)
  # bounded by one and never negative
  expect_equal(.tvd(1:4, 5:8), 1)
})

# ---- two-way total variation distance ------------------------------------

pair_tvd_by_hand <- function(r1, s1, r2, s2) {
  key <- function(a, b) paste(as.character(a), as.character(b), sep = "\r")
  kr <- key(r1, r2)
  ks <- key(s1, s2)
  cells <- unique(c(kr, ks))
  total <- 0
  for (cell in cells) {
    total <- total + abs(sum(kr == cell) / length(kr) -
                           sum(ks == cell) / length(ks))
  }
  total / 2
}

test_that("the two-way distance agrees with a loop over the cells", {
  withr::local_seed(12)
  r1 <- sample(c("a", "b"), 300, TRUE)
  r2 <- sample(0:2, 300, TRUE)
  s1 <- sample(c("a", "b", "c"), 200, TRUE)
  s2 <- sample(0:2, 200, TRUE)
  expect_equal(.pair_tvd(r1, s1, r2, s2), pair_tvd_by_hand(r1, s1, r2, s2))
  # a pair that is reproduced exactly
  expect_equal(.pair_tvd(r1, r1, r2, r2), 0)
  # a joint table worked out by hand: the real table puts a quarter of its
  # rows in each of the four cells, the synthetic table puts a half in
  # (x, 1) and a half in (y, 2), so the four absolute differences are each
  # a quarter and the distance is a half
  a <- c("x", "x", "y", "y")
  b <- c(1, 2, 1, 2)
  c2 <- c("x", "x", "y", "y")
  d <- c(1, 1, 2, 2)
  expect_equal(.pair_tvd(a, c2, b, d), 0.5)
  expect_equal(.pair_tvd(a, c2, b, d), pair_tvd_by_hand(a, c2, b, d))
  # the marginals are untouched, so both one-way distances are zero
  expect_equal(.tvd(a, c2), 0)
  expect_equal(.tvd(b, d), 0)
})

test_that("the two-way distance is at least the distance of a marginal", {
  # a joint distribution cannot be closer than one of its margins
  withr::local_seed(13)
  for (i in 1:20) {
    r1 <- sample(c("a", "b", "c"), 120, TRUE)
    r2 <- sample(0:3, 120, TRUE)
    s1 <- sample(c("a", "b", "c"), 120, TRUE, prob = c(0.6, 0.3, 0.1))
    s2 <- sample(0:3, 120, TRUE)
    expect_gte(.pair_tvd(r1, s1, r2, s2),
               max(.tvd(r1, s1), .tvd(r2, s2)) - 1e-12)
  }
})

test_that("the two-way distance holds many categories apart", {
  # cell numbers pass the largest integer when both columns have 50,000
  # values; doubles still hold them exactly
  x <- as.character(1:50000)
  y <- as.character(50000:1)
  expect_equal(.pair_tvd(x, x, y, y), 0)
  expect_equal(.pair_tvd(x, rev(x), y, y), 1)
})

# ---- identical rows ------------------------------------------------------

test_that("the share of copied rows agrees with a row-by-row search", {
  by_hand <- function(real, syn) {
    hits <- vapply(seq_len(nrow(syn)), function(i) {
      any(vapply(seq_len(nrow(real)), function(j) {
        isTRUE(all.equal(as.list(real[j, ]), as.list(syn[i, ]),
                         tolerance = 0))
      }, logical(1)))
    }, logical(1))
    mean(hits)
  }
  real <- data.frame(a = c(1, 2, 3, 2), b = c("x", "y", "x", "y"),
                     stringsAsFactors = FALSE)
  syn <- data.frame(a = c(2, 3, 9, 1), b = c("y", "y", "x", "x"),
                    stringsAsFactors = FALSE)
  expect_equal(.identical_row_share(real, syn), by_hand(real, syn))
  expect_equal(.identical_row_share(real, syn), 0.5)
  expect_equal(.identical_row_share(real, real), 1)
  expect_equal(.identical_row_share(real, real[0, ]), NaN)
})

test_that("rows are compared exactly, down to the last binary digit", {
  real <- data.frame(a = 0.3)
  near <- data.frame(a = 0.1 + 0.2)
  expect_equal(.identical_row_share(real, near), 0)
  expect_equal(.identical_row_share(real, real), 1)
  # a factor and a character value with the same label are the same row
  expect_equal(.identical_row_share(data.frame(g = factor("a")),
                                    data.frame(g = "a")), 1)
  # a missing value matches a missing value
  expect_equal(.identical_row_share(data.frame(a = NA_real_),
                                    data.frame(a = NA_real_)), 1)
  expect_equal(.identical_row_share(data.frame(a = NA_real_),
                                    data.frame(a = 1)), 0)
})

test_that("row keys do not run the codes of two columns together", {
  # with twelve values a column has two-digit codes, so without a separator
  # the codes 1 and 12 of one row and 11 and 2 of another give one key
  real <- data.frame(a = c(1:12, 1), b = c(1:12, 12))
  other <- data.frame(a = 11, b = 2)
  expect_equal(.identical_row_share(real, other), 0)
  expect_equal(.duplicate_row_share(rbind(real, other)), 0)
})

test_that("matrix and data-frame columns are compared on each column", {
  real <- data.frame(id = 1:4)
  real$m <- matrix(c(1, 2, 3, 4, 5, 6, 7, 8), 4, 2)
  real$d <- data.frame(a = c("x", "y", "x", "y"), b = c(1, 1, 2, 2))
  # the real rows in another order are all copies
  syn <- real[c(4, 1, 3, 2), ]
  expect_equal(.identical_row_share(real, syn), 1)
  # one value changed in the matrix column and one in the data-frame column
  syn$m[1, 2] <- 0
  syn$d$a[2] <- "z"
  expect_equal(.identical_row_share(real, syn), 0.5)
  expect_equal(.duplicate_row_share(real), 0)
  expect_equal(.duplicate_row_share(real[c(1, 2, 2, 3), ]), 0.5)
  # two rows that differ only in the second column of the matrix
  twin <- real[c(1, 1), ]
  twin$m[2, 2] <- 9
  expect_equal(.duplicate_row_share(twin), 0)
  # complex values are compared on both parts, down to the last binary digit
  expect_equal(.identical_row_share(data.frame(z = complex(real = 0.3)),
                                    data.frame(z = complex(real = 0.1 + 0.2))),
               0)
  z <- data.frame(z = complex(real = 0.3, imaginary = -1))
  expect_equal(.identical_row_share(z, z), 1)
  # rows that agree on the real part and differ on the imaginary one
  expect_equal(
    .identical_row_share(data.frame(z = complex(real = 1, imaginary = 2)),
                         data.frame(z = complex(real = 1, imaginary = -2))),
    0)
})

test_that("rows whose values cannot be compared exactly get no share", {
  real <- data.frame(id = 1:3)
  real$l <- I(list(1, "a", 2:3))
  expect_identical(.identical_row_share(real, real), NA_real_)
  expect_identical(.duplicate_row_share(real), NA_real_)
  expect_equal(.row_problem(real, real),
               "the values of column \"l\" cannot be compared exactly")
  # a matrix column with a different number of columns in the two tables
  a <- data.frame(id = 1:2)
  a$m <- matrix(1:4, 2)
  b <- a
  b$m <- matrix(1:6, 2)
  expect_identical(.identical_row_share(a, b), NA_real_)
  expect_equal(.row_problem(a, b),
               "column \"m\" has a different shape in the two tables")
  expect_null(.row_problem(a, a))
  # a list column inside a data-frame column rules the outer column out
  nested <- data.frame(id = 1:3)
  nested$d <- data.frame(a = c("x", "y", "x"))
  nested$d$l <- I(list(1, "a", 2:3))
  expect_identical(.identical_row_share(nested, nested), NA_real_)
  expect_identical(.duplicate_row_share(nested), NA_real_)
  expect_equal(.row_problem(nested, nested),
               "the values of column \"d\" cannot be compared exactly")
})

# ---- propensity mean squared error ---------------------------------------

test_that("pMSE agrees with synthpop", {
  skip_if_not_installed("synthpop")
  skip_on_cran()
  withr::local_seed(21)
  cases <- list(
    numeric_equal = list(
      real = data.frame(a = rnorm(200), b = rnorm(200), c = runif(200)),
      syn = data.frame(a = rnorm(200, 0.2), b = rnorm(200), c = runif(200))
    ),
    numeric_unequal = list(
      real = data.frame(a = rnorm(200), b = rnorm(200)),
      syn = data.frame(a = rnorm(350, 0.2), b = rnorm(350))
    ),
    with_factor = list(
      real = data.frame(a = rnorm(300),
                        g = factor(sample(c("x", "y", "z"), 300, TRUE))),
      syn = data.frame(a = rnorm(300, 0.1),
                       g = factor(sample(c("x", "y", "z"), 300, TRUE)))
    ),
    level_absent = list(
      real = data.frame(g = factor(sample(c("x", "y", "z"), 200, TRUE)),
                        a = rnorm(200)),
      syn = data.frame(g = factor(sample(c("x", "y"), 200, TRUE),
                                  levels = c("x", "y", "z")),
                       a = rnorm(200))
    ),
    constant_column = list(
      real = data.frame(a = rnorm(150), k = 3, b = rnorm(150)),
      syn = data.frame(a = rnorm(150), k = 3, b = rnorm(150))
    ),
    logical_column = list(
      real = data.frame(a = rnorm(250), f = sample(c(TRUE, FALSE), 250, TRUE)),
      syn = data.frame(a = rnorm(250), f = sample(c(TRUE, FALSE), 250, TRUE))
    )
  )
  for (nm in names(cases)) {
    case <- cases[[nm]]
    mine <- .pmse(case$real, case$syn)
    # utility.gen() reports on the tables it was given whatever print.flag
    # says, so its output is caught here
    capture.output(
      theirs <- synthpop::utility.gen(case$syn, case$real, method = "logit",
                                      maxorder = 0, print.flag = FALSE,
                                      print.stats = c("pMSE", "S_pMSE"))
    )
    expect_equal(mine$pmse, theirs$pMSE, tolerance = 1e-8, info = nm)
    expect_equal(mine$ratio, theirs$S_pMSE, tolerance = 1e-8, info = nm)
  }
  # the constant column is left out, so it does not count toward k
  expect_equal(.pmse(cases$constant_column$real,
                     cases$constant_column$syn)$k, 3L)
})

test_that("pMSE agrees with synthpop when a category has one value", {
  skip_if_not_installed("synthpop")
  skip_on_cran()
  withr::local_seed(27)
  real <- data.frame(a = rnorm(200), site = factor("A"), b = rnorm(200))
  syn <- data.frame(a = rnorm(200, 0.2), site = factor("A"), b = rnorm(200))
  mine <- .pmse(real, syn)
  expect_equal(mine$status, "ok")
  # utility.gen() of synthpop 1.9.2 leaves such a column out only when
  # print.flag is TRUE; with FALSE its fit stops at the one-level factor.
  # It finds the column by as.numeric(), which warns on a character column,
  # so the column is a factor here
  capture.output(
    theirs <- synthpop::utility.gen(syn, real, method = "logit",
                                    maxorder = 0, print.flag = TRUE,
                                    print.stats = c("pMSE", "S_pMSE"))
  )
  expect_equal(mine$pmse, theirs$pMSE, tolerance = 1e-8)
  expect_equal(mine$ratio, theirs$S_pMSE, tolerance = 1e-8)
})

test_that("a column with one value in both tables is left out of the model", {
  withr::local_seed(28)
  real <- data.frame(a = rnorm(120), b = rnorm(120))
  syn <- data.frame(a = rnorm(150, 0.2), b = rnorm(150))
  without <- .pmse(real, syn)
  for (one in list("A", factor("A"), TRUE, 3)) {
    with_one <- .pmse(cbind(real, k = one), cbind(syn, k = one))
    expect_equal(with_one$status, "ok")
    expect_equal(with_one$pmse, without$pmse)
    expect_equal(with_one$k, without$k)
  }
  # one value in each table, but not the same one: the column separates the
  # two tables, so every fitted probability is 0 or 1 and pMSE is c (1 - c)
  share <- 150 / 270
  apart <- .pmse(cbind(real, k = "A"), cbind(syn, k = "B"))
  expect_equal(apart$pmse, share * (1 - share), tolerance = 1e-6)

  # one value in the real table only: the stacked rows hold more than one,
  # so the column stays in the model, where it separates the two tables in
  # part; utility.gen() leaves it out, as the synthetic column is text none
  # of whose values reads as a number
  split <- rep(c("A", "B"), length.out = 150)
  one_side <- .pmse(cbind(real, k = "A"), cbind(syn, k = split))
  expect_equal(one_side$status, "ok")
  expect_equal(one_side$k, without$k + 1L)
  expect_gt(one_side$pmse, without$pmse)

  # the single value is looked for in the records the fit keeps, so a
  # column of one value and some missing values is left out as well
  gaps_real <- cbind(real, k = "A")
  gaps_syn <- cbind(syn, k = "A")
  gaps_real$k[1:20] <- NA
  gaps_syn$k[1:10] <- NA
  gaps <- .pmse(gaps_real, gaps_syn)
  expect_equal(gaps$status, "ok")
  expect_equal(gaps$n, 100 + 140)
  expect_equal(gaps$k, without$k)
})

test_that("pMSE has its closed form when the model is saturated", {
  # one categorical column: the logistic model fits the share of synthetic
  # rows in each category exactly, so pMSE is the weighted mean of the
  # squared distances of those shares from the overall share
  withr::local_seed(22)
  real <- data.frame(g = factor(sample(c("a", "b", "c", "d"), 400, TRUE)))
  syn <- data.frame(g = factor(sample(c("a", "b", "c", "d"), 500, TRUE,
                                      prob = c(0.4, 0.3, 0.2, 0.1))))
  total <- nrow(real) + nrow(syn)
  share <- nrow(syn) / total
  tab <- table(g = c(as.character(syn$g), as.character(real$g)),
               t = c(rep(1L, nrow(syn)), rep(0L, nrow(real))))
  per_cell <- rowSums(tab)
  closed <- sum(per_cell * (tab[, "1"] / per_cell - share)^2) / total
  mine <- .pmse(real, syn)
  expect_equal(mine$pmse, closed, tolerance = 1e-10)
  expect_equal(mine$k, 4L)
  expect_equal(mine$n, 900L)
  # the ratio divides by the closed-form expectation
  expect_equal(mine$ratio, closed / (3 * (1 - share)^2 * share / total))
})

test_that("pMSE is zero when the two tables cannot be told apart at all", {
  # a single constant column leaves the model with its intercept, whose
  # fitted probability is the share of synthetic rows in every row
  real <- data.frame(k = rep(2, 50))
  syn <- data.frame(k = rep(2, 70))
  mine <- .pmse(real, syn)
  expect_equal(mine$pmse, 0, tolerance = 1e-12)
  expect_equal(mine$k, 1L)
  expect_equal(mine$status, "ok")
  expect_equal(mine$ratio_status, "not_estimable")
  expect_true(is.na(mine$ratio))
})

test_that("the null expectation of pMSE matches a simulation", {
  skip_on_cran()
  # the synthetic table is a resample of the real one, which is what a
  # synthesizer that carries no information beyond the real records does
  withr::local_seed(23)
  n <- 200L
  reps <- 400L
  real <- data.frame(a = rnorm(n), b = runif(n), c = rpois(n, 3),
                     g = factor(sample(c("x", "y", "z"), n, TRUE)))
  values <- vapply(seq_len(reps), function(i) {
    syn <- real[sample.int(n, n, replace = TRUE), ]
    out <- .pmse(real, syn)
    c(out$pmse, out$ratio, out$k, out$expected)
  }, numeric(4))
  k <- unique(values[3, ])
  # an intercept, three numeric columns and two dummies of the factor
  expect_equal(k, 6)
  expected <- unique(values[4, ])
  expect_equal(expected, (k - 1) * 0.5^2 * 0.5 / (2 * n))
  # the mean of 400 draws has a standard error of about 3 percent of the
  # expectation, so 10 percent is about three standard errors
  expect_equal(mean(values[1, ]), expected, tolerance = 0.1)
  expect_equal(mean(values[2, ]), 1, tolerance = 0.1)
})

test_that("two independent tables give a pMSE ratio of about 1 / (1 - c)", {
  skip_on_cran()
  # the expectation in the denominator is that of a synthetic table drawn
  # from the real one; two tables drawn independently from one
  # distribution also carry the sampling noise of the real table, which
  # raises the ratio to 1 / (1 - c) on average
  withr::local_seed(25)
  draw <- function(n) data.frame(a = rnorm(n), b = rnorm(n), d = rnorm(n))
  mean_ratio <- function(n_real, n_syn) {
    mean(vapply(seq_len(300), function(i) {
      .pmse(draw(n_real), draw(n_syn))$ratio
    }, numeric(1)))
  }
  # the standard error of each mean is about 5 percent of its value, so
  # the tolerance is about three standard errors
  expect_equal(mean_ratio(200, 200), 2, tolerance = 0.15)
  expect_equal(mean_ratio(200, 400), 3, tolerance = 0.15)
})

test_that("pMSE reports why it could not be computed", {
  withr::local_seed(24)
  real <- data.frame(a = rnorm(30), b = rnorm(30))
  # a column type the model frame cannot take
  odd <- real
  odd$b <- I(lapply(seq_len(30), function(i) i))
  out <- .pmse(odd, real)
  expect_true(is.na(out$pmse))
  expect_equal(out$status, "not_estimable")
  expect_match(out$reason, "cannot take column \"b\"")
  # a table without complete records
  holes <- real
  holes$a <- NA_real_
  out <- .pmse(holes, real)
  expect_equal(out$status, "not_estimable")
  expect_match(out$reason, "no complete records")
  expect_equal(out$n, 30L)
  # a fit that raises an error
  local_mocked_bindings(glm = function(...) stop("fit did not run"))
  out <- .pmse(real, real)
  expect_equal(out$status, "failed")
  expect_match(out$reason, "fit did not run")
})

test_that("the share of duplicated real rows counts every copy", {
  real <- data.frame(a = c(1, 1, 2, 3), b = c("x", "x", "y", "z"))
  # the two identical rows are both counted
  expect_equal(.duplicate_row_share(real), 0.5)
  expect_equal(.duplicate_row_share(data.frame(a = 1:4)), 0)
  expect_equal(.duplicate_row_share(data.frame(a = rep(1, 5))), 1)
  expect_equal(.duplicate_row_share(data.frame(a = numeric(0))), NaN)
  # agrees with a count of the rows that appear more than once
  withr::local_seed(14)
  d <- data.frame(a = sample(1:5, 60, TRUE), b = sample(c("p", "q"), 60, TRUE))
  key <- paste(d$a, d$b)
  expect_equal(.duplicate_row_share(d),
               mean(table(key)[key] > 1))
})
