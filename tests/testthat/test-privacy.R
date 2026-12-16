test_that("privacy_risk returns expected metrics", {
  set.seed(42)
  real <- data.frame(age = rnorm(100, 65, 10), sbp = rnorm(100, 130, 20))
  syn <- synthesize(real, seed = 1)
  pr <- privacy_risk(syn)
  expect_s3_class(pr, "privacy_assessment")
  expect_true("nn_distance_ratio" %in% pr$metric)
  expect_true("membership_inference_acc" %in% pr$metric)
  expect_true(all(c("metric", "value", "risk_level") %in% names(pr)))
  expect_no_error(print(pr))
})

test_that("attribute disclosure works with sensitive_cols", {
  set.seed(42)
  real <- data.frame(age = rnorm(80, 65, 10), sbp = rnorm(80, 130, 20))
  syn <- synthesize(real, seed = 1)
  pr <- privacy_risk(syn, sensitive_cols = "age")
  expect_true(any(grepl("attribute_disclosure", pr$metric)))
})

test_that("estimated metrics are marked ok and carry their sample size", {
  set.seed(42)
  real <- data.frame(age = rnorm(120, 65, 10), sbp = rnorm(120, 130, 20))
  syn <- synthesize(real, seed = 1)
  pr <- privacy_risk(syn, sensitive_cols = "age", seed = 1)
  expect_named(pr, c("metric", "value", "risk_level", "status", "reason",
                     "n"))
  expect_true(all(pr$status == "ok"))
  expect_true(all(is.finite(pr$value)))
  expect_true(all(is.na(pr$reason)))
  expect_equal(pr$n[pr$metric == "nn_distance_ratio"], 120L)
  expect_equal(pr$n[pr$metric == "membership_inference_acc"], 240L)
  expect_equal(pr$n[pr$metric == "attribute_disclosure_age"], 120L)
})

test_that("membership accuracy is balanced between the two tables", {
  # with tables of equal size it is exactly the plain accuracy, so values
  # on a threshold keep their risk level; here the mean of the accuracies
  # on the two tables is 0.6 plus one bit, which would read "High"
  set.seed(7)
  real <- data.frame(age = rnorm(20, 65, 10), sbp = rnorm(20, 130, 20))
  syn <- synthesize(real, seed = 1)
  pr <- privacy_risk(syn, seed = 1)
  combined <- rbind(data.frame(real, .label = 1L),
                    data.frame(syn$synthetic, .label = 0L))
  fit <- glm(.label ~ ., data = combined, family = binomial())
  plain <- mean((fitted(fit) > 0.5) == combined$.label)
  mi <- pr[pr$metric == "membership_inference_acc", ]
  expect_identical(mi$value, plain)
  expect_identical(mi$risk_level, "Medium")

  # three times as many synthetic rows: no signal still scores about 0.5,
  # not the share of the larger table
  set.seed(42)
  real <- data.frame(age = rnorm(200, 65, 10), sbp = rnorm(200, 130, 20))
  big <- synthesize(real, n = 3 * nrow(real), seed = 1)
  pr <- privacy_risk(big, seed = 1)
  acc <- pr$value[pr$metric == "membership_inference_acc"]
  expect_lt(abs(acc - 0.5), 0.1)

  # and a real difference still shows with tables of different size
  set.seed(3)
  real <- data.frame(a = rnorm(200), b = rnorm(200))
  shifted <- synthesize(real + 1, n = 2000, seed = 1, retain_real = FALSE)
  pr <- privacy_risk(shifted, real = real, seed = 1)
  mi <- pr[pr$metric == "membership_inference_acc", ]
  expect_gt(mi$value, 0.65)
  expect_identical(mi$risk_level, "High")
  # the mean of the two accuracies at that cut-off, which here differs from
  # the plain accuracy at the same cut-off
  combined <- rbind(data.frame(real, .label = 1L),
                    data.frame(shifted$synthetic, .label = 0L))
  p <- fitted(glm(.label ~ ., data = combined, family = binomial()))
  is_real <- combined$.label == 1L
  cut <- mean(is_real)
  expect_equal(mi$value,
               (mean(p[is_real] > cut) + mean(p[!is_real] <= cut)) / 2)
})

test_that("a failed classifier fit is not reported as low risk", {
  set.seed(42)
  real <- data.frame(age = rnorm(100, 65, 10), sbp = rnorm(100, 130, 20))
  syn <- synthesize(real, seed = 1)
  local_mocked_bindings(glm = function(...) stop("fit did not run"))
  pr <- privacy_risk(syn, seed = 1)
  mi <- pr[pr$metric == "membership_inference_acc", ]
  expect_true(is.na(mi$value))
  expect_equal(mi$risk_level, "Not estimated")
  expect_equal(mi$status, "failed")
  expect_match(mi$reason, "fit did not run")
  expect_equal(mi$n, 200L)
  expect_message(print(pr), "not estimated \\(fit did not run\\)")
  shown <- capture_messages(print(pr))
  expect_match(shown[grepl("membership_inference_acc", shown)], "^\\[\\?\\] ")
  not_estimated <- shown[grepl("not estimated", shown)]
  expect_false(any(grepl("[OK]", not_estimated, fixed = TRUE)))
  # the other metric is unaffected
  expect_equal(pr$status[pr$metric == "nn_distance_ratio"], "ok")
})

test_that("a failed attribute model is not reported as low risk", {
  set.seed(42)
  real <- data.frame(age = rnorm(80, 65, 10), sbp = rnorm(80, 130, 20))
  syn <- synthesize(real, seed = 1)
  local_mocked_bindings(lm = function(...) stop("singular design"))
  pr <- privacy_risk(syn, sensitive_cols = "age", seed = 1)
  ad <- pr[pr$metric == "attribute_disclosure_age", ]
  expect_true(is.na(ad$value))
  expect_equal(ad$risk_level, "Not estimated")
  expect_equal(ad$status, "failed")
})

test_that("attribute disclosure n counts the real records scored", {
  set.seed(42)
  real <- data.frame(age = rnorm(120, 65, 10), sbp = rnorm(120, 130, 20))
  syn <- synthesize(real, n = 50, seed = 1, retain_real = FALSE)
  real$sbp[1:10] <- NA
  pr <- privacy_risk(syn, real = real, sensitive_cols = "age", seed = 1)
  expect_equal(pr$n[pr$metric == "attribute_disclosure_age"], 110L)

  local_mocked_bindings(lm = function(...) stop("singular design"))
  pr <- privacy_risk(syn, real = real, sensitive_cols = "age", seed = 1)
  ad <- pr[pr$metric == "attribute_disclosure_age", ]
  expect_equal(ad$status, "failed")
  expect_equal(ad$n, 110L)
})

test_that("missing synthetic values are left out under any na.action", {
  set.seed(42)
  real <- data.frame(age = rnorm(120, 65, 10), sbp = rnorm(120, 130, 20))
  syn <- synthesize(real, seed = 1, retain_real = FALSE)
  syn$synthetic$sbp[1:5] <- NA
  expected <- privacy_risk(syn, real = real, sensitive_cols = "age", seed = 1)
  old <- options(na.action = "na.fail")
  on.exit(options(old), add = TRUE)
  got <- privacy_risk(syn, real = real, sensitive_cols = "age", seed = 1)
  expect_equal(got$status[got$metric == "attribute_disclosure_age"], "ok")
  expect_equal(got$status[got$metric == "membership_inference_acc"], "ok")
  expect_equal(got, expected)
})

test_that("sensitive columns that cannot be assessed are listed", {
  set.seed(42)
  real <- data.frame(age = rnorm(60, 65, 10),
                     sex = sample(c("F", "M"), 60, replace = TRUE))
  syn <- synthesize(real, seed = 1)
  pr <- privacy_risk(syn, sensitive_cols = c("sex", "bmi", "age"), seed = 1)
  ad <- pr[grepl("^attribute_disclosure_", pr$metric), ]
  expect_equal(nrow(ad), 3L)
  expect_true(all(ad$status == "not_estimable"))
  expect_true(all(is.na(ad$value)))
  expect_equal(ad$reason, c(paste("column is not numeric;",
                                  "disclosure_risk() takes a categorical",
                                  "target"),
                            "column not found in the data",
                            "no other numeric column to predict from"))
})

test_that("without numeric columns the metrics are listed as not estimable", {
  set.seed(1)
  none <- data.frame(sex = sample(c("F", "M"), 50, TRUE),
                     stage = sample(c("I", "II", "III"), 50, TRUE))
  pr <- privacy_risk(synthesize(none, seed = 1), sensitive_cols = "sex",
                     seed = 1)
  expect_equal(pr$metric, c("nn_distance_ratio", "membership_inference_acc",
                            "attribute_disclosure_sex"))
  expect_true(all(pr$status == "not_estimable"))
  expect_true(all(pr$risk_level == "Not estimated"))
  expect_equal(pr$reason[1:2], rep("no numeric columns", 2))
})

test_that("a sensitive column with too few real values is not estimable", {
  set.seed(1)
  real <- data.frame(a = rnorm(40), b = rnorm(40), c = rnorm(40))
  syn <- synthesize(real, seed = 2, retain_real = FALSE)
  for (n_obs in c(0L, 1L)) {
    holes <- real
    holes$a[seq_len(40 - n_obs)] <- NA
    pr <- privacy_risk(syn, real = holes, sensitive_cols = "a", seed = 1)
    ad <- pr[pr$metric == "attribute_disclosure_a", ]
    expect_equal(ad$status, "not_estimable")
    expect_equal(ad$reason, "fewer than two real records with observed values")
    expect_equal(ad$n, n_obs)
  }
})

test_that("a sensitive column with a non-syntactic name can be assessed", {
  set.seed(1)
  real <- data.frame(`systolic bp` = rnorm(60, 130, 15), `1x` = rnorm(60),
                     age = rnorm(60, 60, 8), check.names = FALSE)
  syn <- synthesize(real, seed = 1)
  pr <- privacy_risk(syn, sensitive_cols = "systolic bp", seed = 1)
  ad <- pr[pr$metric == "attribute_disclosure_systolic bp", ]
  expect_equal(ad$status, "ok")
  expect_true(is.finite(ad$value))
})

test_that("duplicated real records give NA, not an infinite ratio", {
  real <- data.frame(x = rep(c(1, 2, 3, 4), each = 10),
                     y = rep(c(2, 1, 4, 3), each = 10))
  expect_warning(syn <- synthesize(real, method = "noise", seed = 1),
                 "few distinct whole numbers")
  pr <- privacy_risk(syn, seed = 1)
  nn <- pr[pr$metric == "nn_distance_ratio", ]
  expect_true(is.na(nn$value))
  expect_equal(nn$risk_level, "Not estimated")
  expect_equal(nn$status, "not_estimable")
})

test_that("missing values make the distance ratio not estimable", {
  set.seed(42)
  real <- data.frame(x = rnorm(60), y = rnorm(60))
  syn <- synthesize(real, method = "bootstrap", seed = 1)
  syn$real$x[5] <- NA
  pr <- privacy_risk(syn, seed = 1)
  nn <- pr[pr$metric == "nn_distance_ratio", ]
  expect_equal(nn$status, "not_estimable")
  expect_match(nn$reason, "missing values")
  # the classifier drops the incomplete row and says so in n
  expect_equal(pr$n[pr$metric == "membership_inference_acc"], 119L)
  expect_equal(pr$status[pr$metric == "membership_inference_acc"], "ok")
})

test_that("infinite values make the distance ratio not estimable", {
  set.seed(42)
  real <- data.frame(x = rnorm(60), y = rnorm(60))
  syn <- synthesize(real, method = "bootstrap", seed = 1)
  syn$real$x[5] <- Inf
  pr <- privacy_risk(syn, seed = 1)
  nn <- pr[pr$metric == "nn_distance_ratio", ]
  expect_equal(nn$status, "not_estimable")
  expect_match(nn$reason, "infinite values")
  expect_true(all(is.na(pr$value)))
  expect_true(all(pr$risk_level == "Not estimated"))
})

test_that("an empty synthetic table gives no estimate and no error", {
  set.seed(42)
  real <- data.frame(x = rnorm(40), y = rnorm(40))
  syn <- synthesize(real, method = "bootstrap", n = 0, seed = 1)
  expect_equal(nrow(syn$synthetic), 0L)
  pr <- privacy_risk(syn, sensitive_cols = "x", seed = 1)
  expect_equal(nrow(pr), 3L)
  expect_true(all(is.na(pr$value)))
  expect_true(all(pr$risk_level == "Not estimated"))
  expect_false(any(pr$status == "ok"))
})

test_that("without a seed 200 real records are sampled first", {
  set.seed(42)
  real <- data.frame(x = rnorm(230), y = rnorm(230))
  syn <- synthesize(real, method = "noise", seed = 3)
  set.seed(7)
  pr <- privacy_risk(syn)
  set.seed(7)
  ri <- sample.int(230, 200)
  si <- sample.int(230, 200)
  expect_equal(pr$n[pr$metric == "nn_distance_ratio"], 200L)
  expect_equal(pr$value[pr$metric == "nn_distance_ratio"],
               distance_ratio_by_hand(real, syn$synthetic, si, ri))
})

test_that("a low risk level is printed with the neutral mark", {
  pr <- structure(
    tibble::tibble(
      metric = c("membership_inference_acc", "attribute_disclosure_a",
                 "attribute_disclosure_b", "attribute_disclosure_c"),
      value = c(0.52, 0.1, 0.4, 0.8),
      risk_level = c("Low", "Low", "Medium", "High"),
      status = "ok", reason = NA_character_, n = 100L
    ),
    class = c("privacy_assessment", class(tibble::tibble()))
  )
  shown <- capture_messages(print(pr))
  shown <- shown[grepl("^\\[", shown)]
  expect_equal(substr(shown, 1, 3), c("[-]", "[-]", "[!]", "[X]"))
  # the level is still printed next to the value
  expect_match(shown[1], "membership_inference_acc: 0.52 (Low)",
               fixed = TRUE)
})

test_that("seed fixes the sampled records and restores the RNG state", {
  set.seed(42)
  real <- data.frame(x = rnorm(220), y = rnorm(220))
  syn <- synthesize(real, method = "bootstrap", seed = 44)
  set.seed(10)
  before <- .Random.seed
  a <- privacy_risk(syn, seed = 19)
  expect_identical(.Random.seed, before)
  set.seed(11)
  b <- privacy_risk(syn, seed = 19)
  expect_identical(a, b)
})

test_that("a seeded call keeps the caller's RNG state in every case", {
  set.seed(42)
  real <- data.frame(x = rnorm(60), y = rnorm(60))
  syn <- synthesize(real, method = "bootstrap", seed = 44)

  # after an error raised inside the seeded stage
  set.seed(10)
  before <- .Random.seed
  expect_error(
    with_mocked_bindings(
      privacy_risk(syn, seed = 19),
      .nn_distance_ratio = function(...) {
        runif(5)
        stop("sampling failed")
      }
    ),
    "sampling failed"
  )
  expect_identical(.Random.seed, before)

  # when there was no RNG state to begin with
  expect_false(seed_left_behind(privacy_risk(syn, seed = 19)))

  # under another generator
  res <- with_rng_kind("L'Ecuyer-CMRG", {
    set.seed(10)
    a <- privacy_risk(syn, seed = 19)
    kind <- RNGkind()[1]
    set.seed(11)
    list(a = a, b = privacy_risk(syn, seed = 19), kind = kind)
  })
  expect_identical(res$kind, "L'Ecuyer-CMRG")
  expect_identical(res$a, res$b)
})

test_that("real data can be supplied when the object does not hold them", {
  set.seed(42)
  real <- data.frame(x = rnorm(80), y = rnorm(80))
  kept <- synthesize(real, seed = 1)
  bare <- synthesize(real, seed = 1, retain_real = FALSE)
  expect_error(privacy_risk(bare), "real")
  expect_identical(privacy_risk(bare, real = real, seed = 2),
                   privacy_risk(kept, seed = 2))
  # columns are matched by name
  expect_identical(privacy_risk(bare, real = real[, c("y", "x")], seed = 2),
                   privacy_risk(kept, seed = 2))
  expect_error(privacy_risk(bare, real = real["x"]), "y")
})
