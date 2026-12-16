test_that("model_fidelity works for binary outcome", {
  set.seed(42)
  real <- data.frame(x1 = rnorm(150), x2 = rnorm(150),
                     y = rbinom(150, 1, 0.3))
  syn <- synthesize(real, seed = 1)
  mf <- model_fidelity(syn, outcome = "y")
  expect_true(all(c("real", "synthetic") %in% mf$train_data))
  expect_true(all(mf$metric == "auc"))
  expect_true(all(!is.na(mf$value)))
})

test_that("model_fidelity works for continuous outcome", {
  set.seed(42)
  real <- data.frame(x = rnorm(100), y = rnorm(100))
  syn <- synthesize(real, seed = 1)
  mf <- model_fidelity(syn, outcome = "y")
  expect_true(all(mf$metric == "r2"))
})

test_that("model_fidelity errors on missing outcome", {
  real <- data.frame(x = 1:10)
  syn <- synthesize(real, seed = 1)
  expect_error(model_fidelity(syn, outcome = "missing"))
})

test_that("model_fidelity takes the real data as an argument", {
  set.seed(42)
  real <- data.frame(x1 = rnorm(150), x2 = rnorm(150),
                     y = rbinom(150, 1, 0.3))
  kept <- synthesize(real, seed = 1)
  bare <- synthesize(real, seed = 1, retain_real = FALSE)
  expect_error(model_fidelity(bare, outcome = "y"), "real")
  # the copula keeps the 0/1 outcome, so the logistic fits give no warning
  expect_identical(model_fidelity(bare, outcome = "y", real = real),
                   model_fidelity(kept, outcome = "y"))
})

test_that("rows with a missing predictor are left out of the evaluation", {
  set.seed(5)
  real <- data.frame(x1 = rnorm(300), x2 = rnorm(300))
  real$y <- rbinom(300, 1, plogis(1.5 * real$x1))
  syn <- synthesize(real, seed = 1, retain_real = FALSE)
  holes <- real
  holes$x1[which(real$y == 0)[1:60]] <- NA
  complete <- holes[stats::complete.cases(holes), ]
  # the copula keeps the 0/1 outcome, so the logistic fits give no warning
  auc_holes <- model_fidelity(syn, outcome = "y", real = holes)
  auc_complete <- model_fidelity(syn, outcome = "y", real = complete)
  expect_true(all(is.finite(auc_holes$value)))
  expect_equal(auc_holes, auc_complete)

  real <- data.frame(a = rnorm(100), b = rnorm(100))
  real$y <- real$a + rnorm(100)
  syn <- synthesize(real, seed = 1, retain_real = FALSE)
  holes <- real
  holes$a[4] <- NA
  r2_holes <- model_fidelity(syn, outcome = "y", real = holes)
  expect_true(all(is.finite(r2_holes$value)))
  expect_equal(r2_holes, model_fidelity(syn, outcome = "y", real = holes[-4, ]))
})

test_that("a 0/1 outcome with missing values is scored by AUC", {
  set.seed(5)
  real <- data.frame(x1 = rnorm(300), x2 = rnorm(300))
  real$y <- rbinom(300, 1, plogis(1.5 * real$x1))
  syn <- synthesize(real, seed = 1, retain_real = FALSE)
  holes <- real
  holes$y[c(3, 50, 120)] <- NA
  suppressWarnings({
    mf_holes <- model_fidelity(syn, outcome = "y", real = holes)
    mf_complete <- model_fidelity(syn, outcome = "y",
                                  real = holes[-c(3, 50, 120), ])
  })
  expect_true(all(mf_holes$metric == "auc"))
  expect_equal(mf_holes, mf_complete)

  # NaN counts as missing too
  nans <- real
  nans$y[c(3, 50, 120)] <- NaN
  suppressWarnings(mf_nans <- model_fidelity(syn, outcome = "y", real = nans))
  expect_equal(mf_nans, mf_holes)

  # with no observed outcome there is nothing to score
  empty <- real
  empty$y <- NA_real_
  mf_empty <- model_fidelity(syn, outcome = "y", real = empty)
  expect_identical(mf_empty$metric, c("r2", "r2"))
  expect_true(all(is.na(mf_empty$value)))
})

test_that("missing values are left out whatever the na.action option", {
  set.seed(5)
  real <- data.frame(x1 = rnorm(300), x2 = rnorm(300))
  real$y <- rbinom(300, 1, plogis(1.5 * real$x1))
  syn <- synthesize(real, seed = 1, retain_real = FALSE)
  holes <- real
  holes$x1[1:20] <- NA
  suppressWarnings(expected <- model_fidelity(syn, outcome = "y", real = holes))
  old <- options(na.action = "na.fail")
  on.exit(options(old), add = TRUE)
  suppressWarnings(got <- model_fidelity(syn, outcome = "y", real = holes))
  expect_true(all(is.finite(got$value)))
  expect_equal(got, expected)
})

test_that("columns with non-syntactic names can be used", {
  set.seed(1)
  real <- data.frame(`systolic bp` = rnorm(60, 130, 15), `1x` = rnorm(60),
                     age = rnorm(60, 60, 8), check.names = FALSE)
  syn <- synthesize(real, seed = 1)
  mf <- model_fidelity(syn, outcome = "age")
  expect_true(all(is.finite(mf$value)))
  plain <- stats::setNames(real, c("sbp", "x1", "age"))
  expect_equal(mf$value,
               model_fidelity(synthesize(plain, seed = 1), "age")$value)
  mf <- model_fidelity(syn, outcome = "systolic bp")
  expect_true(all(is.finite(mf$value)))

  # a backtick inside a name
  names(real)[2] <- "a`b"
  mf <- model_fidelity(synthesize(real, seed = 1), outcome = "age")
  expect_true(all(is.finite(mf$value)))

  # backslashes, also at the end of a name
  names(real)[1:2] <- c("a\\b", "b\\")
  mf <- model_fidelity(synthesize(real, seed = 1), outcome = "age")
  expect_equal(mf$value,
               model_fidelity(synthesize(plain, seed = 1), "age")$value)
})

test_that("held-out data are used for both models", {
  withr::local_seed(31)
  pool <- data.frame(x1 = rnorm(400), x2 = rnorm(400))
  pool$y <- rbinom(400, 1, plogis(1.2 * pool$x1 - 0.6 * pool$x2))
  train <- pool[1:200, ]
  held <- pool[201:400, ]
  syn <- synthesize(train, seed = 1)

  mf <- model_fidelity(syn, outcome = "y", holdout = held)
  expect_named(mf, c("train_data", "metric", "value", "status", "reason"))
  expect_equal(mf$train_data, c("real", "synthetic"))
  expect_true(all(mf$status == "ok"))

  # worked out directly: fit on each table, predict on the held-out rows,
  # and count concordant pairs by hand
  auc_by_hand <- function(train_tbl) {
    fit <- glm(y ~ x1 + x2, data = train_tbl, family = binomial())
    p <- predict(fit, newdata = held, type = "response")
    pos <- p[held$y == 1]
    neg <- p[held$y == 0]
    total <- 0
    for (a in pos) total <- total + sum(a > neg) + 0.5 * sum(a == neg)
    total / (length(pos) * length(neg))
  }
  expect_equal(mf$value[1], auc_by_hand(train))
  expect_equal(mf$value[2], auc_by_hand(syn$synthetic))
  # the real-trained row is now out of sample, so it differs from the
  # in-sample baseline
  inside <- model_fidelity(syn, outcome = "y")
  expect_false(isTRUE(all.equal(mf$value[1], inside$value[1])))
  # handing back the real table itself is the same as not giving one
  expect_equal(model_fidelity(syn, outcome = "y", holdout = train), inside)
})

test_that("held-out data are used for a continuous outcome too", {
  withr::local_seed(32)
  pool <- data.frame(a = rnorm(300), b = rnorm(300))
  pool$y <- 0.8 * pool$a + rnorm(300)
  train <- pool[1:150, ]
  held <- pool[151:300, ]
  syn <- synthesize(train, seed = 2)
  mf <- model_fidelity(syn, outcome = "y", holdout = held)
  expect_true(all(mf$metric == "r2"))
  r2_by_hand <- function(train_tbl) {
    fit <- lm(y ~ a + b, data = train_tbl)
    cor(predict(fit, newdata = held), held$y)^2
  }
  expect_equal(mf$value[1], r2_by_hand(train))
  expect_equal(mf$value[2], r2_by_hand(syn$synthetic))
  expect_equal(model_fidelity(syn, outcome = "y", holdout = train),
               model_fidelity(syn, outcome = "y"))
})

test_that("held-out data are checked", {
  withr::local_seed(33)
  real <- data.frame(x = rnorm(60), y = rnorm(60))
  syn <- synthesize(real, seed = 1)
  expect_error(model_fidelity(syn, outcome = "y", holdout = 1:10),
               "data frame")
  expect_error(model_fidelity(syn, outcome = "y", holdout = real["x"]), "y")
  expect_error(
    model_fidelity(syn, outcome = "y", predictors = "nowhere"), "nowhere")
})

test_that("factor predictors are accepted", {
  withr::local_seed(34)
  real <- data.frame(
    age = rnorm(300, 60, 10),
    arm = factor(sample(c("control", "treated"), 300, TRUE))
  )
  real$y <- rbinom(300, 1, plogis(0.05 * (real$age - 60) -
                                   1.2 * (real$arm == "treated")))
  syn <- synthesize(real, seed = 1)
  mf <- model_fidelity(syn, outcome = "y", predictors = c("age", "arm"))
  expect_true(all(mf$status == "ok"))
  expect_true(all(is.finite(mf$value)))
  by_hand <- glm(y ~ age + arm, data = as.data.frame(real),
                 family = binomial())
  expect_equal(mf$value[1],
               .compute_auc(predict(by_hand, type = "response"), real$y))
  # a character column works in the same way
  chr <- real
  chr$arm <- as.character(chr$arm)
  expect_equal(
    model_fidelity(synthesize(chr, seed = 1), outcome = "y",
                   predictors = c("age", "arm"))$value,
    mf$value
  )
})

test_that("a level the model never saw is reported, not raised", {
  withr::local_seed(35)
  real <- data.frame(g = factor(sample(c("a", "b", "c"), 120, TRUE)),
                     y = rnorm(120))
  syn <- synthesize(real, seed = 1, retain_real = FALSE)
  # the synthetic table holds two of the three levels, so the model fitted
  # to it cannot score the real rows that carry the third
  syn$synthetic$g <- factor(ifelse(syn$synthetic$g == "c", "a",
                                   as.character(syn$synthetic$g)),
                            levels = c("a", "b", "c"))
  mf <- expect_no_error(
    model_fidelity(syn, outcome = "y", predictors = "g", real = real)
  )
  expect_equal(mf$status, c("ok", "failed"))
  expect_true(is.na(mf$value[2]))
  expect_match(mf$reason[2], "new level")
  expect_true(is.na(mf$reason[1]))
})

test_that("a model that cannot be fitted gets a status and a reason", {
  withr::local_seed(36)
  real <- data.frame(x = rnorm(80), y = rnorm(80))
  syn <- synthesize(real, seed = 1)
  local_mocked_bindings(lm = function(...) stop("singular design"))
  mf <- model_fidelity(syn, outcome = "y")
  expect_equal(mf$status, c("failed", "failed"))
  expect_true(all(is.na(mf$value)))
  expect_match(mf$reason, "singular design")
})

test_that("held-out data that cannot score a model are reported", {
  withr::local_seed(38)
  pool <- data.frame(x1 = rnorm(300), x2 = rnorm(300))
  pool$y <- rbinom(300, 1, plogis(pool$x1))
  train <- pool[1:200, ]
  held <- pool[201:300, ]
  syn <- synthesize(train, seed = 1)
  # held-out records of one class only: the AUC is undefined for both
  mf <- model_fidelity(syn, outcome = "y", holdout = held[held$y == 0, ])
  expect_equal(mf$metric, c("auc", "auc"))
  expect_equal(mf$status, rep("not_estimable", 2))
  expect_true(all(is.na(mf$value)))
  expect_match(mf$reason, "single class in the evaluation data")
  # a single held-out record cannot be scored either
  mf <- model_fidelity(syn, outcome = "y", holdout = held[1, ])
  expect_equal(mf$status, rep("not_estimable", 2))
  expect_match(mf$reason, "fewer than two records")
})

test_that("the outcome is read as binary from the held-out values too", {
  withr::local_seed(39)
  pool <- data.frame(x = rnorm(240))
  pool$y <- rbinom(240, 1, plogis(pool$x))
  train <- pool[1:160, ]
  held <- pool[161:240, ]
  syn <- synthesize(train, seed = 1)
  mf <- model_fidelity(syn, outcome = "y", holdout = held)
  expect_equal(mf$metric, c("auc", "auc"))
  # one held-out value outside 0 and 1 makes the outcome a number, although
  # every training value is 0 or 1
  held$y[1] <- 2
  mf <- model_fidelity(syn, outcome = "y", holdout = held)
  expect_equal(mf$metric, c("r2", "r2"))
  expect_equal(mf$status, c("ok", "ok"))
  fit <- lm(y ~ x, data = train)
  expect_equal(mf$value[1], cor(predict(fit, newdata = held), held$y)^2)
})

test_that("a constant prediction is reported as not estimable", {
  withr::local_seed(37)
  real <- data.frame(x = rnorm(70), y = rnorm(70))
  syn <- synthesize(real, seed = 1, retain_real = FALSE)
  syn$synthetic$x <- 0            # the fit has no slope to work with
  # the row says why it was not scored, so the rank-deficiency warning of
  # predict.lm() is not passed on
  expect_no_warning(mf <- model_fidelity(syn, outcome = "y", real = real))
  expect_equal(mf$status, c("ok", "not_estimable"))
  expect_true(is.na(mf$value[2]))
  expect_match(mf$reason[2], "constant")

  # a row that is scored keeps the warning: with one of two predictors
  # constant the predictions still vary
  real$z <- rnorm(70)
  two <- synthesize(real, seed = 1, retain_real = FALSE)
  two$synthetic$x <- 0
  expect_warning(mf <- model_fidelity(two, outcome = "y", real = real),
                 "rank-deficient")
  expect_equal(mf$status, c("ok", "ok"))
})

test_that("a training outcome with a single value is not estimable", {
  # a rare outcome: 8 events in 300 records and none among 40 synthetic
  # records, so the synthetic model has seen one class only
  withr::local_seed(46)
  rare <- data.frame(x1 = rnorm(300), x2 = rnorm(300))
  rare$y <- 0
  rare$y[sample.int(300, 8)] <- 1
  syn <- synthesize(rare, n = 40, seed = 2)
  expect_equal(sum(syn$synthetic$y), 0)
  expect_no_warning(mf <- model_fidelity(syn, outcome = "y"))
  expect_equal(mf$metric, c("auc", "auc"))
  expect_equal(mf$status, c("ok", "not_estimable"))
  expect_true(is.na(mf$value[2]))
  expect_equal(mf$reason[2],
               "the outcome has a single value in the training data")

  # one class in the real table and two among the held-out records: the
  # real row is not scored, the synthetic row is
  real <- data.frame(x = rnorm(100), y = 0)
  held <- data.frame(x = rnorm(60))
  held$y <- rbinom(60, 1, plogis(2 * held$x))
  one <- synthesize(real, seed = 1, retain_real = FALSE)
  one$synthetic$y <- rbinom(100, 1, plogis(2 * one$synthetic$x))
  mf <- model_fidelity(one, outcome = "y", real = real, holdout = held)
  expect_equal(mf$metric, c("auc", "auc"))
  expect_equal(mf$status, c("not_estimable", "ok"))
  expect_match(mf$reason[1], "single value in the training data")

  # a constant numeric outcome: with predictors on a clinical scale the
  # predictions of its fit vary by rounding error, which gave an r2
  cont <- withr::with_seed(46, data.frame(
    age = rnorm(80, 65, 10), sbp = rnorm(80, 130, 20), y = rnorm(80)
  ))
  flat <- synthesize(cont, seed = 1)
  for (value in c(5.123456789, 5)) {
    flat$synthetic$y <- value
    mf <- model_fidelity(flat, outcome = "y")
    expect_equal(mf$metric, c("r2", "r2"))
    expect_equal(mf$status, c("ok", "not_estimable"),
                 info = format(value, digits = 10))
    expect_match(mf$reason[2], "single value in the training data")
  }
})

test_that("a two-class factor, character or logical outcome is binary", {
  withr::local_seed(41)
  real <- data.frame(x1 = rnorm(240), x2 = rnorm(240))
  real$y <- rbinom(240, 1, plogis(1.2 * real$x1))
  syn <- synthesize(real, seed = 1)
  coded <- model_fidelity(syn, outcome = "y")
  expect_equal(coded$metric, c("auc", "auc"))
  expect_equal(coded$status, c("ok", "ok"))
  relabel <- list(
    factor = function(v) factor(ifelse(v == 1, "yes", "no")),
    character = function(v) ifelse(v == 1, "yes", "no"),
    logical = function(v) v == 1
  )
  for (kind in names(relabel)) {
    as_kind <- relabel[[kind]]
    other <- syn
    other$real$y <- as_kind(syn$real$y)
    other$synthetic$y <- as_kind(syn$synthetic$y)
    expect_equal(model_fidelity(other, outcome = "y"), coded, info = kind)
    held <- real[1:80, ]
    held$y <- as_kind(held$y)
    expect_equal(model_fidelity(other, outcome = "y", holdout = held),
                 model_fidelity(syn, outcome = "y", holdout = real[1:80, ]),
                 info = kind)
  }
  # the later level and the later value in sorted order are coded 1
  expect_equal(.outcome_classes(list(factor(c("yes", "no"), c("yes", "no"))),
                                "y"), c("yes", "no"))
  expect_equal(.outcome_classes(list(c("M", "F", NA)), "y"), c("F", "M"))
  # the classes are completed only from the first column, the real one: if
  # it is a factor with exactly two levels and at most one value is seen
  # across all the columns, its two levels are the classes
  expect_equal(.outcome_classes(list(factor("no", c("no", "yes"))), "y"),
               c("no", "yes"))
  # a logical real column is read as its text, like the other columns
  expect_equal(.outcome_classes(list(c(TRUE, TRUE), "TRUE"), "y"), "TRUE")
  # logical and numeric columns are coded 0 and 1 without this step
  expect_null(.outcome_classes(list(c(TRUE, TRUE)), "y"))
  expect_null(.outcome_classes(list(c(0, 1), c(1, 0)), "y"))

  # more than two classes cannot be scored by an AUC
  three <- syn
  to_three <- function(tbl) c("a", "b", "c")[tbl$y + 1L + (tbl$x2 > 1)]
  three$real$y <- to_three(syn$real)
  three$synthetic$y <- to_three(syn$synthetic)
  expect_error(model_fidelity(three, outcome = "y"), "3 classes")
})

test_that("a logical outcome mixes with a numeric 0/1 outcome", {
  withr::local_seed(41)
  real <- data.frame(x1 = rnorm(240), x2 = rnorm(240))
  real$y <- rbinom(240, 1, plogis(1.2 * real$x1))
  syn <- synthesize(real[1:160, ], seed = 1)
  held <- real[161:240, ]
  coded <- model_fidelity(syn, outcome = "y")
  on_holdout <- model_fidelity(syn, outcome = "y", holdout = held)
  # the calls below are compared with these, which must be AUCs: rows of
  # r2 would agree with one another as well
  expect_equal(coded$metric, c("auc", "auc"))
  expect_equal(on_holdout$metric, c("auc", "auc"))
  as_logical <- function(tbl) {
    tbl$y <- as.logical(tbl$y)
    tbl
  }
  # FALSE and TRUE are read as 0 and 1, so one table may hold the outcome
  # as a logical column and another as a 0/1 column
  logical_syn <- syn
  logical_syn$synthetic <- as_logical(syn$synthetic)
  expect_equal(model_fidelity(logical_syn, outcome = "y"), coded)
  logical_real <- syn
  logical_real$real <- as_logical(syn$real)
  expect_equal(model_fidelity(logical_real, outcome = "y"), coded)
  expect_equal(model_fidelity(syn, outcome = "y", holdout = as_logical(held)),
               on_holdout)
  expect_equal(model_fidelity(logical_real, outcome = "y",
                              holdout = as_logical(held)), on_holdout)

  # next to a factor or character column the logical values join the
  # classes as the text "FALSE" and "TRUE"
  spelled <- logical_real
  spelled$synthetic$y <- factor(as.character(as.logical(syn$synthetic$y)))
  expect_equal(model_fidelity(spelled, outcome = "y"), coded)
  spelled$synthetic$y <- as.character(as.logical(syn$synthetic$y))
  expect_equal(model_fidelity(spelled, outcome = "y"), coded)
  # spelled otherwise, they are two classes more, and the error says where
  # they come from
  spelled$synthetic$y <- ifelse(syn$synthetic$y == 1, "yes", "no")
  expect_error(model_fidelity(spelled, outcome = "y"), "4 classes")
  expect_error(model_fidelity(spelled, outcome = "y"),
               "logical\\s+or\\s+numeric\\s+column\\s+beside\\s+it\\s+adds",
               perl = TRUE)
  # a 0/1 column beside a character one adds "0" and "1" the same way
  digits <- syn
  digits$synthetic$y <- ifelse(syn$synthetic$y == 1, "yes", "no")
  expect_error(model_fidelity(digits, outcome = "y"), "4 classes")
})

test_that("a logical outcome beside a continuous one is an error", {
  withr::local_seed(44)
  real <- data.frame(x = rnorm(120))
  real$y <- rbinom(120, 1, plogis(real$x))
  syn <- synthesize(real[1:80, ], seed = 1)
  held <- real[81:120, ]
  held$y[1] <- 2
  logical_real <- syn
  logical_real$real$y <- syn$real$y == 1
  # the held-out outcome has a value other than 0 and 1, so it is
  # continuous, while the real one is logical
  expect_error(model_fidelity(logical_real, outcome = "y", holdout = held),
               "logical in one table and continuous in another")
  expect_error(model_fidelity(logical_real, outcome = "y", holdout = held),
               "Logical in the real table")
  expect_error(model_fidelity(logical_real, outcome = "y", holdout = held),
               "in\\s+the\\s+holdout\\s+table", perl = TRUE)
  # a continuous real outcome beside a logical synthetic one
  continuous <- syn
  continuous$real$y <- syn$real$y + rnorm(80)
  continuous$synthetic$y <- syn$synthetic$y == 1
  expect_error(model_fidelity(continuous, outcome = "y"),
               "Logical in the synthetic table")
  # beside a 0/1 column a logical one is binary, as before
  expect_equal(model_fidelity(logical_real, outcome = "y")$metric,
               c("auc", "auc"))
})

test_that("a logical real outcome is scored as its text would be", {
  # with a factor or character outcome in another table, a logical real
  # outcome is coded as the text "FALSE" and "TRUE" would be
  withr::local_seed(45)
  base <- data.frame(x1 = rnorm(200), x2 = rnorm(200))
  base$y <- rbinom(200, 1, plogis(1.2 * base$x1)) == 1
  held <- base[141:200, ]
  syn <- synthesize(base[1:140, ], seed = 1)
  as_text <- function(obj) {
    obj$real$y <- as.character(obj$real$y)
    obj
  }
  same <- function(obj, ...) {
    expect_equal(
      suppressWarnings(model_fidelity(obj, outcome = "y", ...)),
      suppressWarnings(model_fidelity(as_text(obj), outcome = "y", ...))
    )
  }
  # both values observed, the synthetic outcome a factor
  both <- syn
  both$synthetic$y <- factor(syn$synthetic$y)
  same(both)
  same(both, holdout = held)
  # one value observed in all the tables
  one <- syn
  one$real$y <- TRUE
  one$synthetic$y <- "TRUE"
  same(one)
  same(one, holdout = held[held$y, ])
  # no real value, and text that sorts before "TRUE" in the other tables
  text_held <- held
  text_held$y <- ifelse(held$y, "TRUE", "A")
  unseen <- syn
  unseen$real$y <- NA
  unseen$synthetic$y <- ifelse(syn$synthetic$y, "TRUE", "A")
  same(unseen, holdout = text_held)
  # one real value, the same text in the other tables: the real model is
  # fitted to a single value, so its row is not scored
  single <- unseen
  single$real$y <- TRUE
  same(single, holdout = text_held)
  mf <- suppressWarnings(model_fidelity(single, outcome = "y",
                                        holdout = text_held))
  expect_equal(mf$status, c("not_estimable", "ok"))
  expect_match(mf$reason[1], "single value in the training data")
})

test_that("AUC is NA, not 0.5, when the real outcome has one class", {
  set.seed(42)
  real <- data.frame(x = rnorm(60), y = rbinom(60, 1, 0.4))
  expect_warning(syn <- synthesize(real, method = "bootstrap", seed = 1),
                 "few distinct whole numbers")
  syn$real$y <- 1L
  mf <- suppressWarnings(model_fidelity(syn, outcome = "y"))
  expect_true(all(mf$metric == "auc"))
  expect_true(all(is.na(mf$value)))
})
