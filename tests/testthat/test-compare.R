test_that("compare_methods returns all methods and metrics", {
  set.seed(42)
  real <- data.frame(x = rnorm(80), y = rnorm(80))
  comp <- compare_methods(real, seed = 1)
  expect_s3_class(comp, "method_comparison")
  expect_true(all(c("parametric", "bootstrap", "noise") %in% comp$method))
  expect_true(all(c("method", "metric", "value", "interpretation") %in% names(comp)))
  expect_no_error(print(comp))
})

test_that("a fixed seed gives the same table whatever the RNG state", {
  set.seed(1729)
  toy <- data.frame(a = seq_len(220), b = rnorm(220))
  set.seed(10)
  before <- .Random.seed
  res_a <- compare_methods(toy, seed = 19)
  expect_identical(.Random.seed, before)
  set.seed(11)
  res_b <- compare_methods(toy, seed = 19)
  expect_identical(res_a, res_b)
  # the table has no categorical or discrete column, so the two rows that
  # need one are listed as not estimable
  structural <- res_a$metric %in% c("tvd_mean", "pair_tvd_max")
  expect_true(all(res_a$status[!structural] == "ok"))
  expect_true(all(res_a$status[structural] == "not_estimable"))

  expect_equal(attr(res_a, "seeds"),
               list(synthesis = 19L, validation = .derive_seed(19L, 1L)))
  expect_false(identical(res_a$value, compare_methods(toy, seed = 20)$value))
})

test_that("a seeded call keeps the caller's RNG state in every case", {
  toy <- data.frame(a = seq(1, 60) + 0.5, b = rev(seq(1, 60))^2)

  # after an error raised inside a seeded stage
  set.seed(10)
  before <- .Random.seed
  expect_error(
    with_mocked_bindings(
      compare_methods(toy, seed = 19),
      .nn_distance_ratio = function(...) {
        runif(5)
        stop("sampling failed")
      }
    ),
    "sampling failed"
  )
  expect_identical(.Random.seed, before)

  # when there was no RNG state to begin with
  expect_false(seed_left_behind(compare_methods(toy, seed = 19)))

  # under another generator
  res <- with_rng_kind("L'Ecuyer-CMRG", {
    set.seed(10)
    a <- compare_methods(toy, seed = 19)
    kind <- RNGkind()[1]
    set.seed(11)
    list(a = a, b = compare_methods(toy, seed = 19), kind = kind)
  })
  expect_identical(res$kind, "L'Ecuyer-CMRG")
  expect_identical(res$a, res$b)
})

test_that("without a seed the result follows the ambient RNG stream", {
  toy <- data.frame(a = rnorm(60), b = rnorm(60))
  set.seed(5)
  res_a <- compare_methods(toy)
  set.seed(5)
  res_b <- compare_methods(toy)
  expect_identical(res_a, res_b)
  expect_null(attr(res_a, "seeds")$synthesis)
})

test_that("tables with fewer than two numeric columns get the full table", {
  set.seed(1)
  none <- data.frame(sex = sample(c("F", "M"), 50, TRUE),
                     stage = sample(c("I", "II", "III"), 50, TRUE))
  comp <- compare_methods(none, seed = 1)
  expect_equal(nrow(comp), 33L)
  expect_equal(unique(comp$method), c("parametric", "bootstrap", "noise"))
  # the metrics that need numeric columns have nothing to work on; the
  # rows that read the categorical structure are estimated for all three
  # methods
  numeric_only <- c("ks_statistic_mean", "correlation_diff",
                    "discriminative_auc", "nn_distance_ratio")
  expect_true(all(comp$status[comp$metric %in% numeric_only] ==
                    "not_estimable"))
  categorical <- c("tvd_mean", "pair_tvd_max", "pmse", "pmse_ratio",
                   "identical_row_share", "real_duplicate_share")
  expect_true(all(comp$status[comp$metric %in% categorical] == "ok"))

  one <- data.frame(x = rnorm(50), g = sample(c("a", "b"), 50, TRUE))
  comp <- compare_methods(one, seed = 1)
  expect_equal(nrow(comp), 33L)
  ruled_out <- comp$metric %in% c("correlation_diff", "pair_tvd_max")
  expect_true(all(comp$status[ruled_out] == "not_estimable"))
  expect_true(all(comp$status[!ruled_out] == "ok"))
})

test_that("metrics that fail stay in the comparison table", {
  set.seed(42)
  real <- data.frame(x = rnorm(80), y = rnorm(80))
  local_mocked_bindings(glm = function(...) stop("fit did not run"))
  comp <- compare_methods(real, seed = 1)
  auc <- comp[comp$metric == "discriminative_auc", ]
  expect_equal(auc$method, c("parametric", "bootstrap", "noise"))
  expect_true(all(is.na(auc$value)))
  expect_true(all(auc$status == "failed"))
  expect_true(all(auc$interpretation == "Not estimated"))
  # the propensity model of pmse is fitted with glm() too, so it fails here
  # in the same way
  pm <- comp[comp$metric %in% c("pmse", "pmse_ratio"), ]
  expect_true(all(pm$status == "failed"))
  expect_true(all(is.na(pm$value)))
  # two numeric columns: six rows per method are left, and the two rows
  # that need a categorical column are not estimable
  expect_equal(sum(comp$status == "ok"), 18L)
  expect_equal(sum(comp$status == "failed"), 9L)
  expect_equal(sum(comp$status == "not_estimable"), 6L)
})

test_that("strata are passed to the parametric method only", {
  withr::local_seed(81)
  real <- data.frame(site = sample(c("A", "B", "C"), 150, TRUE),
                     x = rnorm(150))
  real$x <- real$x + 2 * (real$site == "C")
  comp <- compare_methods(real, seed = 3, strata = "site")
  by_site <- synthesize(real, seed = 3, strata = "site", retain_real = FALSE)
  expected <- validate_synthetic(by_site, real = real,
                                 seed = attr(comp, "seeds")$validation)
  parametric <- comp$method == "parametric"
  expect_equal(comp$metric[parametric], expected$metric)
  expect_equal(comp$value[parametric], expected$value)
  # the bootstrap and noise methods resample whole rows and run as without
  # strata; without strata the parametric method draws the site column on
  # its own and says so
  expect_message(plain <- compare_methods(real, seed = 3), "Nominal column")
  expect_equal(comp$value[!parametric],
               plain$value[plain$method != "parametric"])
  # a stratum column that the data do not have is an error
  expect_error(compare_methods(real, seed = 3, strata = "ward"), "ward")
})
