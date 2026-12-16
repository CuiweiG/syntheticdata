test_that("validate_synthetic returns all metrics", {
  set.seed(42)
  real <- data.frame(age = rnorm(100, 65, 10), sbp = rnorm(100, 130, 20))
  syn <- synthesize(real, seed = 1)
  val <- validate_synthetic(syn)
  expect_s3_class(val, "synthetic_validation")
  expect_true(all(c("metric", "value", "interpretation") %in% names(val)))
  expect_true(nrow(val) >= 3)
  expect_no_error(print(val))
})

test_that("good synthetic data has low KS and AUC near 0.5", {
  set.seed(42)
  real <- data.frame(x = rnorm(500), y = rnorm(500))
  syn <- synthesize(real, seed = 1)
  val <- validate_synthetic(syn)
  ks <- val$value[val$metric == "ks_statistic_mean"]
  auc <- val$value[val$metric == "discriminative_auc"]
  expect_lt(ks, 0.3)           # reasonable fidelity
  expect_lt(abs(auc - 0.5), 0.2)  # not too distinguishable
})

test_that("estimated metrics are marked ok and carry their sample size", {
  set.seed(42)
  real <- data.frame(age = rnorm(250, 65, 10), sbp = rnorm(250, 130, 20))
  syn <- synthesize(real, seed = 1)
  val <- validate_synthetic(syn, seed = 1)
  expect_named(val, c("metric", "value", "interpretation", "status",
                      "reason", "n"))
  expect_equal(val$metric,
               c("ks_statistic_mean", "tvd_mean", "correlation_diff",
                 "correlation_max_diff", "pair_tvd_max",
                 "discriminative_auc", "pmse", "pmse_ratio",
                 "nn_distance_ratio", "identical_row_share",
                 "real_duplicate_share"))
  # the table has no categorical or discrete column, so the two rows that
  # need one are listed as not estimable
  structural <- val$metric %in% c("tvd_mean", "pair_tvd_max")
  expect_true(all(val$status[!structural] == "ok"))
  expect_true(all(val$status[structural] == "not_estimable"))
  expect_true(all(is.finite(val$value[!structural])))
  expect_equal(val$n, c(250L, 0L, 250L, 250L, 0L, 500L, 500L, 500L, 200L,
                        250L, 250L))
})

test_that("a failed classifier fit is not reported as indistinguishable", {
  set.seed(42)
  real <- data.frame(age = rnorm(100, 65, 10), sbp = rnorm(100, 130, 20))
  syn <- synthesize(real, seed = 1)
  local_mocked_bindings(glm = function(...) stop("fit did not run"))
  val <- validate_synthetic(syn, metrics = "discriminative")
  expect_true(is.na(val$value))
  expect_equal(val$interpretation, "Not estimated")
  expect_equal(val$status, "failed")
  expect_match(val$reason, "fit did not run")
  expect_equal(val$n, 200L)
  expect_message(print(val), "not estimated \\(fit did not run\\)")
})

test_that("unrelated real and synthetic tables give an estimate", {
  # control for the failure case: the classifier runs and separates them
  set.seed(42)
  real <- data.frame(x = rnorm(150), y = rnorm(150))
  syn <- synthesize(real, seed = 1)
  syn$synthetic$x <- syn$synthetic$x + 10
  val <- validate_synthetic(syn, metrics = "discriminative")
  expect_equal(val$status, "ok")
  expect_gt(val$value, 0.95)
  expect_equal(val$interpretation, "Distinguishable")
})

mixed_table <- function(n = 400) {
  age <- rnorm(n, 65, 12)
  data.frame(
    age = age,
    sbp = 135 + 0.8 * (age - 65) + rnorm(n, sd = 18),
    arm = sample(c("control", "treated"), n, replace = TRUE),
    score = findInterval(0.06 * (age - 65) + rnorm(n), c(-0.5, 0.7, 1.8)),
    stage = sample(c("I", "II", "III"), n, replace = TRUE)
  )
}

test_that("the summary rows are the summaries of the detail rows", {
  withr::local_seed(51)
  real <- mixed_table()
  syn <- suppressMessages(synthesize(real, seed = 1))
  val <- validate_synthetic(syn, seed = 1)
  d <- attr(val, "details")
  expect_named(d, c("variables", "pairs"))
  expect_named(d$variables, c("column", "role", "measure", "value"))
  expect_named(d$pairs, c("column_1", "column_2", "measure", "real",
                          "synthetic", "difference"))
  value_of <- function(metric) val$value[val$metric == metric]

  ks <- d$variables[d$variables$measure == "KS", ]
  expect_equal(ks$column, c("age", "sbp", "score"))
  expect_equal(value_of("ks_statistic_mean"), mean(ks$value))
  tv <- d$variables[d$variables$measure == "total variation", ]
  expect_equal(tv$column, c("arm", "score", "stage"))
  expect_equal(value_of("tvd_mean"), mean(tv$value))
  # a numeric column with few distinct values is read both ways
  expect_equal(d$variables$measure[d$variables$column == "score"],
               c("KS", "total variation"))

  assoc <- d$pairs[d$pairs$measure != "two-way TVD", ]
  expect_equal(value_of("correlation_max_diff"), max(abs(assoc$difference)))
  # the difference runs from the real table to the synthetic one
  expect_equal(assoc$difference, assoc$synthetic - assoc$real)
  two_way <- d$pairs[d$pairs$measure == "two-way TVD", ]
  expect_equal(value_of("pair_tvd_max"), max(two_way$difference))
  # the pairs are all pairs of the columns each row covers
  expect_equal(nrow(assoc), 6L)         # age, sbp, arm, score
  expect_equal(nrow(two_way), 3L)       # arm, score, stage
  expect_true(all(is.na(two_way$real)) && all(is.na(two_way$synthetic)))
})

test_that("each per-variable detail is the distance of that column", {
  withr::local_seed(52)
  real <- mixed_table(300)
  syn <- suppressMessages(synthesize(real, seed = 2))
  d <- attr(validate_synthetic(syn, seed = 1), "details")$variables
  for (col in c("age", "sbp", "score")) {
    direct <- suppressWarnings(
      ks.test(real[[col]], syn$synthetic[[col]])$statistic
    )
    expect_equal(d$value[d$column == col & d$measure == "KS"],
                 unname(direct))
  }
  for (col in c("arm", "score", "stage")) {
    values <- unique(c(as.character(real[[col]]),
                       as.character(syn$synthetic[[col]])))
    by_hand <- sum(vapply(values, function(v) {
      abs(mean(as.character(real[[col]]) == v) -
            mean(as.character(syn$synthetic[[col]]) == v))
    }, numeric(1))) / 2
    expect_equal(d$value[d$column == col & d$measure == "total variation"],
                 by_hand)
  }
  expect_equal(d$role[match(c("age", "arm", "score", "stage"), d$column)],
               c("continuous", "ordinal", "ordinal", "nominal"))
})

test_that("the measure of a pair follows the types of its two columns", {
  withr::local_seed(53)
  real <- mixed_table(300)
  syn <- suppressMessages(synthesize(real, seed = 3))
  d <- attr(validate_synthetic(syn, seed = 1), "details")$pairs
  measure_of <- function(a, b) {
    d$measure[d$column_1 == a & d$column_2 == b]
  }
  expect_equal(measure_of("age", "sbp"), "normal scores")
  expect_equal(measure_of("age", "arm"), "polyserial")
  expect_equal(measure_of("age", "score"), "polyserial")
  # a pair of two ordinal columns gets both a correlation and a two-way
  # distance, one row for each
  expect_equal(measure_of("arm", "score"), c("polychoric", "two-way TVD"))
  expect_equal(measure_of("arm", "stage"), "two-way TVD")
  # the nominal column has no correlation with anything
  expect_false(any(d$column_1 == "stage" & d$measure != "two-way TVD"))

  # the values are the estimates of the parametric method itself
  scores <- function(x) qnorm(rank(x) / (length(x) + 1))
  expect_equal(d$real[d$column_1 == "age" & d$column_2 == "sbp"],
               cor(scores(real$age), scores(real$sbp)))
  expect_equal(
    d$real[d$column_1 == "age" & d$column_2 == "score"],
    .polyserial(scores(real$age), match(real$score, sort(unique(real$score))),
                length(unique(real$score)))
  )
  polychoric_row <- d$column_1 == "arm" & d$column_2 == "score" &
    d$measure == "polychoric"
  expect_equal(d$real[polychoric_row],
               .polychoric(unclass(table(real$arm, real$score))))
})

test_that("the categories of a factor are taken in the order of its levels", {
  # the labels do not sort in the order of the levels: sorted, "high" would
  # come before "low" and "10" before "2"
  withr::local_seed(62)
  z <- matrix(rnorm(4000), 2000, 2) %*% chol(matrix(c(1, 0.7, 0.7, 1), 2))
  band <- findInterval(z[, 2], c(-0.5, 0.5)) + 1L
  scores <- function(x) qnorm(rank(x) / (length(x) + 1))
  pairs_of <- function(x) {
    attr(validate_synthetic(x, metrics = "correlation", seed = 1),
         "details")$pairs
  }
  for (labels in list(c("low", "medium", "high"), c("1", "2", "10"))) {
    real <- data.frame(x = z[, 1],
                       grade = factor(labels[band], levels = labels,
                                      ordered = TRUE))
    syn <- synthesize(real, seed = 1)
    pair <- pairs_of(syn)
    expect_equal(pair$measure, "polyserial", info = labels[3])
    expect_equal(pair$real, .polyserial(scores(real$x), band, 3L),
                 info = labels[3])
    expect_gt(pair$real, 0.6)
    expect_gt(pair$synthetic, 0.6)
    # the synthetic side is coded by the levels of the real column, so the
    # same values held as text, or as a factor whose levels run the other
    # way, give the same estimate
    as_text <- syn
    as_text$synthetic$grade <- as.character(syn$synthetic$grade)
    expect_equal(pairs_of(as_text)$synthetic, pair$synthetic,
                 tolerance = 1e-8, info = labels[3])
    reversed <- syn
    reversed$synthetic$grade <- factor(as.character(syn$synthetic$grade),
                                       levels = rev(labels), ordered = TRUE)
    expect_equal(pairs_of(reversed)$synthetic, pair$synthetic,
                 tolerance = 1e-8, info = labels[3])
    # with the association destroyed, the difference is the whole of it
    syn$synthetic$grade <- sample(syn$synthetic$grade)
    broken <- validate_synthetic(syn, metrics = "correlation", seed = 1)
    expect_gt(broken$value[broken$metric == "correlation_max_diff"], 0.6)
  }
})

test_that("a joint distribution changed under unchanged margins is reported", {
  # the synthetic table keeps the margins of both columns but pairs their
  # categories anew, which only the two-way distance can see
  real <- data.frame(g = rep(c("a", "b"), each = 100),
                     h = rep(c("x", "y", "x", "y"), c(80, 20, 20, 80)))
  syn <- synthesize(real, method = "bootstrap", seed = 1)
  syn$synthetic <- tibble::tibble(g = real$g,
                                  h = rep(c("x", "y"), each = 50, times = 2))
  val <- validate_synthetic(syn, metrics = c("distributional", "correlation"),
                            seed = 1)
  one_way <- attr(val, "details")$variables
  expect_equal(one_way$value, c(0, 0))
  expect_equal(val$value[val$metric == "tvd_mean"], 0)
  # cells of 0.4, 0.1, 0.1 and 0.4 against four cells of 0.25
  expect_equal(val$value[val$metric == "pair_tvd_max"], 0.3)
})

test_that("one badly reproduced pair cannot hide in the average", {
  withr::local_seed(54)
  real <- mixed_table(600)
  syn <- suppressMessages(synthesize(real, seed = 4))
  # the association of one pair is destroyed, the marginals left alone
  broken <- syn
  broken$synthetic$score <- sample(broken$synthetic$score)
  before <- validate_synthetic(syn, metrics = "correlation", seed = 1)
  after <- validate_synthetic(broken, metrics = "correlation", seed = 1)
  value_of <- function(v, metric) v$value[v$metric == metric]
  expect_gt(value_of(after, "correlation_max_diff"), 0.3)
  # the Frobenius summary is divided by p^2, so the broken pair leaves it
  # below its own threshold for "Poor" and it keeps the label "Good"
  expect_lt(value_of(after, "correlation_diff"), 0.1)
  expect_equal(after$interpretation[after$metric == "correlation_diff"],
               "Good")
  expect_gt(value_of(after, "correlation_max_diff"),
            5 * value_of(after, "correlation_diff"))
  # the details name the pair responsible
  d <- attr(after, "details")$pairs
  worst <- d[which.max(abs(d$difference)), ]
  expect_true("score" %in% c(worst$column_1, worst$column_2))
})

test_that("the details hold only the rows of the groups asked for", {
  withr::local_seed(59)
  real <- mixed_table(200)
  syn <- suppressMessages(synthesize(real, seed = 5))
  details <- function(metrics) {
    attr(validate_synthetic(syn, metrics = metrics, seed = 1), "details")
  }
  d <- details("privacy")
  expect_named(d$variables, c("column", "role", "measure", "value"))
  expect_named(d$pairs, c("column_1", "column_2", "measure", "real",
                          "synthetic", "difference"))
  expect_equal(nrow(d$variables), 0L)
  expect_equal(nrow(d$pairs), 0L)

  d <- details("distributional")
  expect_setequal(d$variables$measure, c("KS", "total variation"))
  expect_equal(nrow(d$pairs), 0L)

  d <- details("correlation")
  expect_equal(nrow(d$variables), 0L)
  expect_setequal(d$pairs$measure, c("normal scores", "polyserial",
                                     "polychoric", "two-way TVD"))
})

test_that("a column that the synthesis made continuous is read as such", {
  # the noise method adds continuous noise to the four-class score, so in
  # the synthetic table its pairs are estimated with normal scores, while
  # the measure column names the estimator of the real table
  withr::local_seed(60)
  real <- mixed_table(300)
  expect_warning(syn <- synthesize(real, method = "noise", seed = 6),
                 "few distinct whole numbers")
  d <- attr(validate_synthetic(syn, metrics = "correlation", seed = 1),
            "details")$pairs
  pair <- d[d$column_1 == "age" & d$column_2 == "score" &
              d$measure != "two-way TVD", ]
  expect_equal(pair$measure, "polyserial")
  scores <- function(x) qnorm(rank(x) / (length(x) + 1))
  expect_equal(pair$synthetic, cor(scores(syn$synthetic$age),
                                   scores(syn$synthetic$score)))
})

test_that("rows without a verdict word print four significant digits", {
  # a pmse is often below 0.0001, which four decimal places would print
  # as 0
  expect_equal(.format_metric(0.0000412345, "-", NA_character_),
               "4.123e-05")
  expect_equal(.format_metric(0.000204607, "-", NA_character_),
               "0.0002046")
  expect_equal(.format_metric(0.327372, "-", NA_character_), "0.3274")
  expect_equal(.format_metric(0, "-", NA_character_), "0")
  # rows with a verdict word keep four decimal places
  expect_equal(.format_metric(0.0000412345, "Good", NA_character_),
               "0 (Good)")

  withr::local_seed(61)
  real <- data.frame(a = rnorm(400), b = rnorm(400))
  syn <- synthesize(real, seed = 7)
  val <- validate_synthetic(syn, metrics = "utility")
  shown <- capture_messages(print(val))
  line <- shown[grepl("pmse:", shown, fixed = TRUE)]
  expect_match(line, paste0("pmse: ", signif(val$value[1], 4)),
               fixed = TRUE)
})

test_that("the distance ratio is labeled by one rule in both functions", {
  edge <- c(2, 1, 0.801, 0.8, 0.799, 0.5, 0.499, 0.1)
  expect_equal(
    .distance_ratio_label(edge),
    c(rep("typical of independent synthesis", 4),
      rep("closer than independent synthesis", 2),
      rep("very close to the real records", 2))
  )
  # no band says that the data are private
  expect_false(any(grepl("privacy|private|low|good",
                         .distance_ratio_label(edge), ignore.case = TRUE)))

  withr::local_seed(56)
  real <- data.frame(x = rnorm(300), y = rnorm(300))
  syn <- synthesize(real, seed = 1)
  val <- validate_synthetic(syn, metrics = "privacy", seed = 1)
  pr <- privacy_risk(syn, seed = 1)
  nn_val <- val[val$metric == "nn_distance_ratio", ]
  nn_pr <- pr[pr$metric == "nn_distance_ratio", ]
  expect_equal(nn_val$interpretation, .distance_ratio_label(nn_val$value))
  expect_equal(nn_pr$risk_level, .distance_ratio_label(nn_pr$value))
  # both sample 200 records per side, the real ones first, so with the same
  # seed they report the same ratio and band for a table of 300 records
  expect_equal(nn_pr$n, 200L)
  expect_identical(nn_pr$value, nn_val$value)
  expect_identical(nn_pr$risk_level, nn_val$interpretation)
  # with 80 records both functions use every record, whatever their seeds,
  # so they report the same ratio, and that ratio gets one label whichever
  # function reports it
  small <- synthesize(real[1:80, ], seed = 2)
  v80 <- validate_synthetic(small, metrics = "privacy", seed = 3)
  p80 <- privacy_risk(small, seed = 4)
  expect_equal(v80$value[v80$metric == "nn_distance_ratio"],
               p80$value[p80$metric == "nn_distance_ratio"])
  expect_equal(v80$interpretation[v80$metric == "nn_distance_ratio"],
               p80$risk_level[p80$metric == "nn_distance_ratio"])

  # the top band prints with the neutral mark, as a "Low" risk level does,
  # because neither establishes a low risk
  shown <- capture_messages(print(pr))
  line <- shown[grepl("nn_distance_ratio", shown, fixed = TRUE)]
  expect_equal(nn_pr$risk_level, "typical of independent synthesis")
  expect_match(line, "^\\[-\\] ")
  expect_equal(pr$risk_level[pr$metric == "membership_inference_acc"], "Low")
  expect_match(shown[grepl("membership_inference_acc", shown, fixed = TRUE)],
               "^\\[-\\] ")
  expect_false(any(grepl("[OK]", shown, fixed = TRUE)))
})

test_that("the top band is where independent synthesis puts the ratio", {
  skip_on_cran()
  # the calibration behind the band edges, in small: a synthetic table drawn
  # independently of the real one, from the same distribution
  withr::local_seed(57)
  values <- vapply(seq_len(120), function(i) {
    draw <- function() {
      data.frame(x = rnorm(200), y = rnorm(200), z = exp(rnorm(200)))
    }
    .nn_distance_ratio(draw(), draw(), n_max = 200L)$value
  }, numeric(1))
  expect_equal(median(values), 1, tolerance = 0.1)
  expect_gte(mean(.distance_ratio_label(values) ==
                    "typical of independent synthesis"), 0.95)
  expect_equal(mean(values < 0.5), 0)
})

test_that("records copied from the real table are reported", {
  # a table of categorical columns only: the bootstrap method copies whole
  # rows, the parametric method draws each column on its own
  withr::local_seed(58)
  base <- data.frame(sex = sample(c("F", "M"), 30, TRUE),
                     stage = sample(c("I", "II", "III"), 30, TRUE),
                     site = sample(c("a", "b", "c", "d"), 30, TRUE))
  real <- base[sample.int(30, 300, replace = TRUE), ]
  copied <- validate_synthetic(synthesize(real, method = "bootstrap",
                                          seed = 1),
                               metrics = "privacy", seed = 1)
  value_of <- function(v, metric) v$value[v$metric == metric]
  expect_equal(value_of(copied, "identical_row_share"), 1)

  # every real record is one of 30 combinations, so almost every record is
  # repeated; counted by hand here
  key <- do.call(paste, c(real, sep = "\r"))
  expect_equal(value_of(copied, "real_duplicate_share"),
               mean(table(key)[key] > 1))

  # the parametric method draws the three columns independently, so the
  # rows it returns are combinations the real table may never hold
  drawn <- suppressMessages(synthesize(real, seed = 1))
  share <- value_of(validate_synthetic(drawn, metrics = "privacy", seed = 1),
                    "identical_row_share")
  expect_lt(share, 1)
  by_hand <- mean(do.call(paste, c(drawn$synthetic, sep = "\r")) %in% key)
  expect_equal(share, by_hand)
})

test_that("records copied with matrix or data-frame columns are counted", {
  # the bootstrap method passes such columns through, and without noise
  # every synthetic record is a real one
  withr::local_seed(63)
  with_matrix <- data.frame(id = 1:40)
  with_matrix$m <- matrix(rnorm(80), 40, 2)
  with_frame <- data.frame(id = 1:40)
  with_frame$d <- data.frame(a = sample(c("x", "y"), 40, TRUE), b = rnorm(40))
  value_of <- function(v, metric) v$value[v$metric == metric]
  for (real in list(with_matrix, with_frame)) {
    syn <- synthesize(real, method = "bootstrap", noise_level = 0, seed = 1)
    val <- validate_synthetic(syn, metrics = "privacy", seed = 1)
    expect_equal(value_of(val, "identical_row_share"), 1)
    expect_equal(value_of(val, "real_duplicate_share"), 0)
  }
  # one value changed in the second column of the matrix
  syn <- synthesize(with_matrix, method = "bootstrap", noise_level = 0,
                    seed = 1)
  syn$synthetic$m[1, 2] <- 99
  val <- validate_synthetic(syn, metrics = "privacy", seed = 1)
  expect_equal(value_of(val, "identical_row_share"), 39 / 40)
})

test_that("values that cannot be compared exactly rule the share rows out", {
  syn <- synthesize(data.frame(id = 1:30), method = "bootstrap", seed = 1)
  syn$real$l <- as.list(1:30)
  syn$synthetic$l <- as.list(1:30)
  val <- validate_synthetic(syn, metrics = "privacy", seed = 1)
  shares <- val[val$metric %in% c("identical_row_share",
                                  "real_duplicate_share"), ]
  expect_equal(shares$status, c("not_estimable", "not_estimable"))
  expect_true(all(is.na(shares$value)))
  expect_equal(shares$n, c(0L, 0L))
  expect_match(shares$reason, "column \"l\" cannot be compared exactly")
})

test_that("a constant column counts toward the mean total variation", {
  withr::local_seed(64)
  real <- data.frame(x = rnorm(60), g = sample(c("a", "b", "c"), 60, TRUE),
                     site = "A")
  syn <- synthesize(real, method = "bootstrap", seed = 1)
  syn$synthetic$site[1:30] <- "B"
  val <- validate_synthetic(syn, metrics = "distributional", seed = 1)
  d <- attr(val, "details")$variables
  site <- d[d$column == "site", ]
  expect_equal(site$role, "constant")
  expect_equal(site$measure, "total variation")
  expect_equal(site$value, 0.5)
  tv <- d[d$measure == "total variation", ]
  expect_equal(tv$column, c("g", "site"))
  expect_equal(val$value[val$metric == "tvd_mean"], mean(tv$value))
})

test_that("a category with one value leaves the propensity model working", {
  # a single-site extract: the site column holds one value in both tables
  withr::local_seed(66)
  real <- data.frame(x = rnorm(100), y = rbinom(100, 1, 0.4), site = "A")
  syn <- synthesize(real, seed = 1)
  val <- validate_synthetic(syn, metrics = "utility")
  expect_equal(val$metric, c("pmse", "pmse_ratio"))
  expect_equal(val$status, c("ok", "ok"))
  without <- .pmse(real[c("x", "y")], syn$synthetic[c("x", "y")])
  expect_equal(val$value, c(without$pmse, without$ratio))
})

test_that("pMSE counts the records left after missing values are dropped", {
  withr::local_seed(65)
  real <- data.frame(a = rnorm(100), b = rnorm(100))
  syn <- synthesize(real, method = "bootstrap", seed = 1, retain_real = FALSE)
  holes <- real
  holes$a[1:15] <- NA
  val <- validate_synthetic(syn, real = holes, metrics = "utility")
  # 100 synthetic and 85 complete real records
  expect_equal(val$n, c(185L, 185L))
  expect_equal(val$status, c("ok", "ok"))
})

test_that("duplicated real records give NA, not a reassuring label", {
  real <- data.frame(x = rep(c(1, 2, 3, 4), each = 10),
                     y = rep(c(2, 1, 4, 3), each = 10))
  expect_warning(syn <- synthesize(real, method = "noise", seed = 1),
                 "few distinct whole numbers")
  val <- validate_synthetic(syn, metrics = "privacy", seed = 1)
  nn <- val[val$metric == "nn_distance_ratio", ]
  expect_true(is.na(nn$value))
  expect_equal(nn$interpretation, "Not estimated")
  expect_equal(nn$status, "not_estimable")
  expect_match(nn$reason, "duplicated real records")
  # the share of repeated real records is what the distance ratio cannot
  # say anything about: every real record here has nine copies
  expect_equal(val$value[val$metric == "real_duplicate_share"], 1)
})

test_that("a constant column makes the correlation metric not estimable", {
  set.seed(42)
  real <- data.frame(x = rnorm(50), k = 3)
  syn <- synthesize(real, seed = 1)
  val <- expect_no_warning(validate_synthetic(syn, metrics = "correlation"))
  frob <- val[val$metric == "correlation_diff", ]
  expect_equal(frob$status, "not_estimable")
  expect_true(is.na(frob$value))
  # one continuous and one constant column leave no pair for either of the
  # two new rows
  expect_equal(val$status, rep("not_estimable", 3))
  expect_equal(val$reason[val$metric == "correlation_max_diff"],
               "fewer than two continuous or ordinal columns")
})

test_that("seed fixes the sampled records and restores the RNG state", {
  set.seed(42)
  real <- data.frame(x = rnorm(220), y = rnorm(220))
  syn <- synthesize(real, method = "bootstrap", seed = 44)
  set.seed(10)
  before <- .Random.seed
  a <- validate_synthetic(syn, seed = 19)
  expect_identical(.Random.seed, before)
  set.seed(11)
  b <- validate_synthetic(syn, seed = 19)
  expect_identical(a, b)

  # without a seed the ambient stream is used, as before
  set.seed(10)
  c1 <- validate_synthetic(syn, metrics = "privacy")
  set.seed(10)
  c2 <- validate_synthetic(syn, metrics = "privacy")
  expect_identical(c1, c2)
  expect_false(identical(.Random.seed, before))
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
      validate_synthetic(syn, seed = 19),
      .nn_distance_ratio = function(...) {
        runif(5)
        stop("sampling failed")
      }
    ),
    "sampling failed"
  )
  expect_identical(.Random.seed, before)

  # when there was no RNG state to begin with
  expect_false(seed_left_behind(validate_synthetic(syn, seed = 19)))

  # under another generator
  res <- with_rng_kind("L'Ecuyer-CMRG", {
    set.seed(10)
    a <- validate_synthetic(syn, seed = 19)
    kind <- RNGkind()[1]
    set.seed(11)
    list(a = a, b = validate_synthetic(syn, seed = 19), kind = kind)
  })
  expect_identical(res$kind, "L'Ecuyer-CMRG")
  expect_identical(res$a, res$b)
})

test_that("real data can be supplied when the object does not hold them", {
  set.seed(42)
  real <- data.frame(x = rnorm(80), y = rnorm(80))
  kept <- synthesize(real, seed = 1)
  bare <- synthesize(real, seed = 1, retain_real = FALSE)
  expect_error(validate_synthetic(bare), "real")
  expect_identical(validate_synthetic(bare, real = real, seed = 2),
                   validate_synthetic(kept, seed = 2))
})

test_that("AUC is undefined for one class and 0.5 for tied scores", {
  expect_true(is.na(.compute_auc(c(0.2, 0.7, 0.9), c(1, 1, 1))))
  expect_equal(.compute_auc(rep(0.5, 4), c(0, 1, 0, 1)), 0.5)
  expect_equal(.compute_auc(c(0.1, 0.4, 0.35, 0.8), c(0, 0, 1, 1)), 0.75)
  # pairs with a missing prediction or label are left out
  expect_equal(.compute_auc(c(0.1, NA, 0.35, 0.8), c(0, 0, 1, 1)), 1)
  expect_equal(.compute_auc(c(0.1, 0.4, 0.35, 0.8), c(0, NA, 1, 1)), 1)
})

test_that("AUC does not overflow when both classes are large", {
  # 50,000 records per class: n1 * n0 is above .Machine$integer.max
  lab <- rep(c(1, 0), each = 50000)
  expect_equal(.compute_auc(rev(seq_along(lab)), lab), 1)
  expect_equal(.compute_auc(rep(0.5, length(lab)), lab), 0.5)
})

test_that("a table without complete records gets no classifier score", {
  set.seed(1)
  real <- data.frame(a = rnorm(40), b = rnorm(40))
  syn <- synthesize(real, seed = 2, retain_real = FALSE)
  holes <- real
  holes$b <- NA_real_

  val <- validate_synthetic(syn, real = holes, metrics = "discriminative")
  expect_equal(val$status, "not_estimable")
  expect_true(is.na(val$value))
  expect_equal(val$interpretation, "Not estimated")
  expect_equal(val$n, 40L)

  risk <- privacy_risk(syn, real = holes)
  acc <- risk[risk$metric == "membership_inference_acc", ]
  expect_equal(acc$status, "not_estimable")
  expect_equal(acc$risk_level, "Not estimated")
})

test_that("the classifier metrics do not depend on the na.action option", {
  set.seed(3)
  real <- data.frame(x = rnorm(100), y = rnorm(100))
  syn <- synthesize(real, method = "bootstrap", seed = 1, retain_real = FALSE)
  syn$synthetic$x <- syn$synthetic$x + 3
  real$x[1:30] <- NA
  auc_default <- validate_synthetic(syn, real = real,
                                    metrics = "discriminative")$value

  old <- options(na.action = "na.exclude")
  on.exit(options(old), add = TRUE)
  val <- validate_synthetic(syn, real = real, metrics = "discriminative")
  expect_equal(val$status, "ok")
  expect_gte(val$value, 0)
  expect_lte(val$value, 1)
  expect_equal(val$value, auc_default)

  risk <- privacy_risk(syn, real = real, seed = 1)
  acc <- risk[risk$metric == "membership_inference_acc", ]
  expect_false(is.na(acc$value))
  expect_equal(acc$status, "ok")
})

test_that("an empty synthetic table has no distance ratio", {
  real <- data.frame(a = c(1, 2, 4, 8), b = c(3, 1, 4, 1))
  out <- .nn_distance_ratio(real, real[0, ], n_max = 10L)
  expect_equal(out$status, "not_estimable")
  expect_true(is.na(out$value))

  set.seed(1)
  real <- data.frame(a = rnorm(30), b = rnorm(30))
  syn <- synthesize(real, method = "bootstrap", n = 0, seed = 2)
  val <- validate_synthetic(syn, seed = 1)
  # every row rests on the synthetic table except the share of repeated
  # real records, which is a property of the real table alone
  reference <- val$metric == "real_duplicate_share"
  expect_equal(val$status[!reference], rep("not_estimable", 10))
  expect_true(all(is.na(val$value[!reference])))
  expect_equal(val$value[reference], 0)
})

test_that("a synthetic column without values is reported, not an error", {
  set.seed(1)
  real <- data.frame(a = rnorm(40), b = rnorm(40))
  syn <- synthesize(real, method = "bootstrap", seed = 2)
  syn$synthetic$b <- NA_real_

  val <- validate_synthetic(syn, seed = 1)
  expect_equal(val$metric,
               c("ks_statistic_mean", "tvd_mean", "correlation_diff",
                 "correlation_max_diff", "pair_tvd_max",
                 "discriminative_auc", "pmse", "pmse_ratio",
                 "nn_distance_ratio", "identical_row_share",
                 "real_duplicate_share"))
  estimated <- val$metric %in% c("identical_row_share",
                                 "real_duplicate_share")
  expect_equal(val$status[!estimated], rep("not_estimable", 9))
  expect_true(all(val$interpretation[!estimated] == "Not estimated"))
  expect_match(val$reason[val$metric == "ks_statistic_mean"],
               "no observed values")
  expect_match(val$reason[val$metric == "correlation_diff"],
               "fewer than two complete records")
  expect_match(val$reason[val$metric == "correlation_max_diff"],
               "no pair of columns could be estimated")
  # no synthetic record can hold the values of a real record any more
  expect_equal(val$value[val$metric == "identical_row_share"], 0)
  expect_no_error(print(val))
})

test_that("infinite values make the distance ratio not estimable", {
  set.seed(1)
  real <- data.frame(a = rnorm(40), b = rnorm(40))
  syn <- synthesize(real, method = "bootstrap", seed = 2)
  syn$real$a[7] <- Inf
  val <- validate_synthetic(syn, metrics = "privacy", seed = 1)
  nn <- val[val$metric == "nn_distance_ratio", ]
  expect_equal(nn$status, "not_estimable")
  expect_match(nn$reason, "infinite values")
})

test_that("metrics that the column layout rules out are listed", {
  set.seed(1)
  one <- data.frame(x = rnorm(50), g = sample(c("a", "b"), 50, TRUE))
  val <- validate_synthetic(synthesize(one, seed = 1), seed = 1)
  expect_equal(val$metric,
               c("ks_statistic_mean", "tvd_mean", "correlation_diff",
                 "correlation_max_diff", "pair_tvd_max",
                 "discriminative_auc", "pmse", "pmse_ratio",
                 "nn_distance_ratio", "identical_row_share",
                 "real_duplicate_share"))
  cor_row <- val[val$metric == "correlation_diff", ]
  expect_equal(cor_row$status, "not_estimable")
  expect_equal(cor_row$interpretation, "Not estimated")
  expect_equal(cor_row$reason, "fewer than two numeric columns")
  # one continuous and one two-valued column: the pair has a correlation,
  # but only one column is categorical, so there is no pair of those
  expect_equal(val$reason[val$metric == "pair_tvd_max"],
               "fewer than two categorical or discrete columns")
  ruled_out <- val$metric %in% c("correlation_diff", "pair_tvd_max")
  expect_true(all(val$status[!ruled_out] == "ok"))

  none <- data.frame(sex = sample(c("F", "M"), 50, TRUE),
                     stage = sample(c("I", "II", "III"), 50, TRUE))
  val <- validate_synthetic(synthesize(none, seed = 1), seed = 1)
  # the four metrics that need numeric columns stay unavailable, while the
  # rows that read the categorical structure are estimated
  numeric_only <- c("ks_statistic_mean", "correlation_diff",
                    "discriminative_auc", "nn_distance_ratio")
  needs_numbers <- val$metric %in% numeric_only
  expect_true(all(val$status[needs_numbers] == "not_estimable"))
  expect_true(all(is.na(val$value[needs_numbers])))
  expect_true(all(val$interpretation[needs_numbers] == "Not estimated"))
  expect_equal(val$n[needs_numbers], rep(0L, 4))
  # one of the two columns is nominal, so no pair has a correlation
  expect_equal(val$status[val$metric == "correlation_max_diff"],
               "not_estimable")
  estimated <- c("tvd_mean", "pair_tvd_max", "pmse", "pmse_ratio",
                 "identical_row_share", "real_duplicate_share")
  expect_true(all(val$status[val$metric %in% estimated] == "ok"))
  expect_true(all(is.finite(val$value[val$metric %in% estimated])))
})

test_that("infinite values make the correlation difference not estimable", {
  set.seed(1)
  real <- data.frame(a = rnorm(40), b = rnorm(40))
  syn <- synthesize(real, method = "bootstrap", seed = 2)
  syn$real$a[7] <- Inf
  val <- validate_synthetic(syn, metrics = "correlation")
  frob <- val[val$metric == "correlation_diff", ]
  expect_equal(frob$status, "not_estimable")
  expect_true(is.na(frob$value))
  expect_equal(frob$reason, "infinite values in the numeric columns")
})

test_that("distances that overflow make the ratio not estimable", {
  set.seed(6)
  real <- data.frame(x = c(1.7e308, -1.7e308 * runif(9, 0.9, 1)),
                     y = rnorm(10))
  syn <- synthesize(real, seed = 1)
  val <- expect_no_error(
    validate_synthetic(syn, metrics = "privacy", seed = 1)
  )
  nn <- val[val$metric == "nn_distance_ratio", ]
  expect_true(is.na(nn$value))
  expect_equal(nn$interpretation, "Not estimated")
  expect_equal(nn$status, "not_estimable")
  expect_match(nn$reason, "not finite")

  pr <- expect_no_error(privacy_risk(syn, seed = 1))
  nn <- pr[pr$metric == "nn_distance_ratio", ]
  expect_true(is.na(nn$value))
  expect_equal(nn$risk_level, "Not estimated")
  expect_match(nn$reason, "not finite")
})

test_that("without a seed the real records are sampled first", {
  set.seed(42)
  real <- data.frame(x = rnorm(230), y = rnorm(230))
  syn <- synthesize(real, method = "noise", seed = 3)
  set.seed(7)
  val <- validate_synthetic(syn, metrics = "privacy")
  set.seed(7)
  ri <- sample.int(230, 200)
  si <- sample.int(230, 200)
  expect_equal(val$value[val$metric == "nn_distance_ratio"],
               distance_ratio_by_hand(real, syn$synthetic, si, ri))
})
