# Latent Gaussian copula of the parametric method: the numerical helpers
# against closed forms, brute-force computations and reference
# implementations, then synthesize() on data with a known latent model.

# ---- references that need no other package --------------------------------

# P(X <= h, Y <= k) as a one-dimensional integral over the density of X
phi2_by_integration <- function(h, k, rho) {
  stats::integrate(
    function(x) dnorm(x) * pnorm((k - rho * x) / sqrt(1 - rho^2)),
    -Inf, h, rel.tol = 1e-12, abs.tol = 1e-14
  )$value
}

# two-step polychoric estimate with cell probabilities from integrate()
polychoric_by_integration <- function(tab) {
  n <- sum(tab)
  a <- c(-Inf, qnorm(cumsum(rowSums(tab)) / n)[-nrow(tab)], Inf)
  b <- c(-Inf, qnorm(cumsum(colSums(tab)) / n)[-ncol(tab)], Inf)
  nll <- function(rho) {
    s <- sqrt(1 - rho^2)
    total <- 0
    for (i in seq_len(nrow(tab))) {
      for (j in seq_len(ncol(tab))) {
        if (tab[i, j] == 0) next
        cell <- stats::integrate(function(x) {
          dnorm(x) * (pnorm((b[j + 1] - rho * x) / s) -
                        pnorm((b[j] - rho * x) / s))
        }, a[i], a[i + 1], rel.tol = 1e-11, abs.tol = 1e-13)$value
        total <- total + tab[i, j] * log(cell)
      }
    }
    -total
  }
  stats::optimize(nll, c(-0.999, 0.999), tol = 1e-9)$minimum
}

# two-step polyserial estimate, written out with plain differences: the
# scores are standardized with their mean and standard deviation (divisor
# n), the thresholds come from the cumulative proportions of the codes
polyserial_direct <- function(z, code) {
  z <- (z - mean(z)) / sqrt(mean((z - mean(z))^2))
  k <- max(code)
  tau <- c(-Inf, qnorm(cumsum(tabulate(code, k)) / length(code))[-k], Inf)
  nll <- function(rho) {
    s <- sqrt(1 - rho^2)
    -sum(log(pnorm((tau[code + 1] - rho * z) / s) -
               pnorm((tau[code] - rho * z) / s)))
  }
  stats::optimize(nll, c(-0.999, 0.999), tol = 1e-9)$minimum
}

# n draws from a normal distribution with correlation matrix `sigma`
latent_normal <- function(n, sigma) {
  matrix(rnorm(n * ncol(sigma)), n) %*% chol(sigma)
}

bivariate <- function(n, rho) {
  latent_normal(n, matrix(c(1, rho, rho, 1), 2))
}

# ---- quadrature and bivariate normal distribution -------------------------

test_that("the Gauss-Legendre rule integrates polynomials exactly", {
  rule <- .gauss_legendre(48L)
  expect_length(rule$nodes, 48L)
  expect_equal(sum(rule$weights), 2, tolerance = 1e-13)
  # exact for degree up to 2 * 48 - 1; odd powers integrate to zero
  for (d in c(2, 10, 40, 94)) {
    expect_equal(sum(rule$weights * rule$nodes^d), 2 / (d + 1),
                 tolerance = 1e-11)
  }
  expect_lt(abs(sum(rule$weights * rule$nodes^7)), 1e-13)
})

test_that("Phi2 satisfies its closed-form identities", {
  rhos <- c(-0.999, -0.99, -0.9, -0.5, -0.1, 0.2, 0.6, 0.95, 0.99, 0.999)
  h <- c(-3.2, -1, -0.3, 0, 0.4, 1.7, 2.5, 4)
  k <- c(1.1, -2, 0.3, 0.9, -0.4, 1.7, -3, 0.2)
  for (rho in rhos) {
    # orthant probability
    expect_lt(abs(.pbinorm(0, 0, rho) - (0.25 + asin(rho) / (2 * pi))), 1e-12)
    # reflection of the second coordinate
    expect_lt(max(abs(.pbinorm(h, k, rho) + .pbinorm(h, -k, -rho) -
                        pnorm(h))), 1e-12)
    # exchange of the coordinates
    expect_lt(max(abs(.pbinorm(h, k, rho) - .pbinorm(k, h, rho))), 1e-14)
    # infinite limits are exact
    expect_identical(.pbinorm(h, rep(Inf, 8), rho), pnorm(h))
    expect_identical(.pbinorm(rep(Inf, 8), k, rho), pnorm(k))
    expect_identical(.pbinorm(h, rep(-Inf, 8), rho), rep(0, 8))
    expect_identical(.pbinorm(Inf, Inf, rho), 1)
  }
  expect_identical(.pbinorm(h, k, 0), pnorm(h) * pnorm(k))
})

test_that("Phi2 agrees with a one-dimensional integral", {
  grid <- expand.grid(h = c(-2.5, -0.7, 0, 1.3, 3), k = c(-3, -0.2, 0.8, 2.2),
                      rho = c(-0.97, -0.6, 0.3, 0.8, 0.99))
  direct <- mapply(phi2_by_integration, grid$h, grid$k, grid$rho)
  ours <- vapply(seq_len(nrow(grid)), function(i) {
    .pbinorm(grid$h[i], grid$k[i], grid$rho[i])
  }, numeric(1))
  # integrate() was asked for 1e-12 and reaches about 1e-10 here
  expect_lt(max(abs(ours - direct)), 1e-8)
})

test_that("Phi2 agrees with mvtnorm on a grid", {
  skip_if_not_installed("mvtnorm")
  reference <- function(h, k, rho) {
    mapply(function(a, b) {
      as.numeric(mvtnorm::pmvnorm(
        upper = c(a, b), corr = matrix(c(1, rho, rho, 1), 2),
        algorithm = mvtnorm::TVPACK(abseps = 1e-14)
      ))
    }, h, k)
  }
  g <- seq(-4, 4, by = 1)
  pts <- expand.grid(h = g, k = g)
  # points close to the lines k = h and k = -h, where the integrand is
  # steepest for rho near 1 and -1
  pts <- rbind(pts, data.frame(h = c(-3.3, -1.2, 0.4, 2.1, 3.9),
                               k = c(-3.2, 1.25, 0.5, -2.2, 3.7)))
  worst <- 0
  for (rho in c(-0.99, -0.95, -0.7, -0.3, 0.1, 0.5, 0.9, 0.98, 0.99)) {
    worst <- max(worst, abs(.pbinorm(pts$h, pts$k, rho) -
                              reference(pts$h, pts$k, rho)))
  }
  # required: 1e-7; the 48-point rule is at rounding error on this range
  expect_lt(worst, 1e-12)
  # the search for rho goes up to 0.999
  edge <- max(abs(.pbinorm(pts$h, pts$k, 0.999) -
                    reference(pts$h, pts$k, 0.999)),
              abs(.pbinorm(pts$h, pts$k, -0.999) -
                    reference(pts$h, pts$k, -0.999)))
  expect_lt(edge, 1e-10)
})

# ---- polychoric and tetrachoric -------------------------------------------

test_that("the tetrachoric estimate has its closed form for even margins", {
  # with both thresholds at 0, Phi2(0, 0; rho) = 1/4 + asin(rho) / (2 pi)
  # must equal the share of the first cell, so rho = -cos(2 pi p11)
  for (p11 in c(0.05, 0.2, 0.25, 0.31, 0.45)) {
    tab <- matrix(c(p11, 0.5 - p11, 0.5 - p11, p11) * 2000, 2)
    expect_lt(abs(.polychoric(tab) - (-cos(2 * pi * p11))), 1e-6)
  }
})

test_that("the tetrachoric estimate reproduces the first cell of the table", {
  # two margins leave one free cell, which the estimate has to match
  tabs <- list(matrix(c(120, 30, 45, 205), 2), matrix(c(15, 300, 80, 105), 2),
               matrix(c(700, 20, 240, 40), 2))
  for (tab in tabs) {
    n <- sum(tab)
    rho <- .polychoric(tab)
    fitted <- phi2_by_integration(qnorm(sum(tab[1, ]) / n),
                                  qnorm(sum(tab[, 1]) / n), rho)
    expect_lt(abs(fitted - tab[1, 1] / n), 1e-7)
  }
})

test_that("the polychoric estimate maximizes the likelihood of the table", {
  withr::local_seed(101)
  z <- bivariate(600, 0.55)
  a <- findInterval(z[, 1], c(-0.8, 0.3)) + 1L
  b <- findInterval(z[, 2], c(-1, 0, 0.9)) + 1L
  tab <- unclass(table(a, b))
  expect_lt(abs(.polychoric(tab) - polychoric_by_integration(tab)), 1e-6)
  # the transposed table gives the same estimate
  expect_lt(abs(.polychoric(t(tab)) - .polychoric(tab)), 1e-6)
  # reversing the order of one margin changes the sign
  expect_lt(abs(.polychoric(tab[3:1, ]) + .polychoric(tab)), 1e-6)
  # a table with an empty cell
  tab[1, 4] <- 0
  expect_lt(abs(.polychoric(tab) - polychoric_by_integration(tab)), 1e-6)
})

test_that("tetrachoric and polychoric estimates agree with psych", {
  skip_if_not_installed("psych")
  # psych 2.6.3 fits the same two-step likelihood; it stops optimize() at
  # the default tolerance of about 1.2e-4 and takes the cell probabilities
  # from mnormt::sadmvn(). Over 38 and 20 simulated tables the largest
  # difference was 2e-5; 5e-4 allows for its stopping rule.
  withr::local_seed(102)
  for (rho in c(-0.5, 0.3, 0.7)) {
    z <- bivariate(3000, rho)
    a <- as.integer(z[, 1] > 0.4)
    b <- as.integer(z[, 2] > -0.7)
    tab <- unclass(table(a, b))
    expect_true(all(tab > 0))
    theirs <- suppressMessages(psych::tetrachoric(tab, correct = 0))$rho
    expect_lt(abs(.polychoric(tab) - theirs), 5e-4)

    a <- findInterval(z[, 1], c(-0.6, 0.1, 0.8)) + 1L
    b <- findInterval(z[, 2], c(-0.4, 0.5)) + 1L
    tab <- unclass(table(a, b))
    expect_true(all(tab > 0))
    theirs <- suppressMessages(suppressWarnings(
      psych::polychoric(cbind(a, b), correct = 0)
    ))$rho[1, 2]
    expect_lt(abs(.polychoric(tab) - theirs), 5e-4)
  }
})

# ---- polyserial ------------------------------------------------------------

test_that("the polyserial estimate maximizes its likelihood", {
  withr::local_seed(103)
  for (rho in c(-0.7, 0.2, 0.85)) {
    z <- bivariate(800, rho)
    code <- findInterval(z[, 2], c(-0.6, 0.2, 1.1)) + 1L
    scores <- .normal_scores(exp(z[, 1]))
    expect_lt(abs(.polyserial(scores, code, 4L) -
                    polyserial_direct(scores, code)), 1e-6)
  }
})

test_that("the polyserial estimate standardizes the scores first", {
  # normal scores of 60 rows have a standard deviation of about 0.94; taken
  # as they are, they inflate the estimate by about 0.02 at this size. The
  # two-step estimator standardizes the continuous variable, so the
  # location and scale of the scores do not change the estimate.
  withr::local_seed(107)
  z <- bivariate(60, 0.6)
  code <- findInterval(z[, 2], c(-0.5, 0.4)) + 1L
  scores <- .normal_scores(exp(z[, 1]))
  est <- .polyserial(scores, code, 3L)
  expect_lt(abs(est - polyserial_direct(scores, code)), 1e-6)
  expect_lt(abs(.polyserial(3 + 2 * scores, code, 3L) - est), 1e-6)
  centered <- scores - mean(scores)
  standardized <- centered / sqrt(mean(centered^2))
  expect_lt(abs(.polyserial(standardized, code, 3L) - est), 1e-6)
})

test_that("the polyserial estimate recovers a known correlation", {
  skip_on_cran()
  # n = 4000 per case. Over 200 replications of each case at this n the
  # estimate had a mean within 0.002 of the truth and a standard deviation
  # between 0.011 and 0.022 (two levels, prevalence 0.1, rho = -0.4); the
  # largest error was 0.062. Tolerance 0.1, 4.5 of the largest standard
  # deviation.
  withr::local_seed(104)
  n <- 4000
  cases <- list(
    list(rho = 0.7, cuts = qnorm(0.5)),
    list(rho = 0.7, cuts = qnorm(0.9)),
    list(rho = -0.4, cuts = qnorm(0.9)),
    list(rho = 0.3, cuts = qnorm(c(0.2, 0.7))),
    list(rho = -0.6, cuts = qnorm(c(0.1, 0.35, 0.65, 0.9))),
    list(rho = 0.5, cuts = qnorm(seq(0.1, 0.9, by = 0.1)))
  )
  for (case in cases) {
    z <- bivariate(n, case$rho)
    code <- findInterval(z[, 2], case$cuts) + 1L
    # a skewed margin: only the ranks of the continuous column are used
    est <- .polyserial(.normal_scores(exp(z[, 1])), code,
                       length(case$cuts) + 1L)
    expect_lt(abs(est - case$rho), 0.1)
  }
})

test_that("polyserial agrees with polychoric on a finely cut column", {
  skip_on_cran()
  # Both estimate the same latent correlation from the same 8000 rows; the
  # polychoric one only sees 30 classes of the continuous column. Over 40
  # replications of each case their difference stayed below 0.003, a
  # fraction of the sampling error of either estimate (about 0.01).
  withr::local_seed(105)
  for (rho in c(-0.6, 0.4, 0.8)) {
    z <- bivariate(8000, rho)
    code <- findInterval(z[, 2], qnorm(c(0.15, 0.5, 0.9))) + 1L
    x <- exp(z[, 1])
    classes <- cut(x, quantile(x, seq(0, 1, length.out = 31)),
                   include.lowest = TRUE, labels = FALSE)
    serial <- .polyserial(.normal_scores(x), code, 4L)
    choric <- .polychoric(unclass(table(classes, code)))
    expect_lt(abs(serial - choric), 0.01)
  }
})

test_that("polyserial stays finite for separated data and far tails", {
  # the ordinal column is a function of the continuous one
  z <- qnorm(seq_len(400) / 401)
  code <- as.integer(z > 0.3) + 1L
  expect_no_warning(est <- .polyserial(z, code, 2L))
  expect_gt(est, 0.99)
  expect_no_warning(est <- .polyserial(-z, code, 2L))
  expect_lt(est, -0.99)
})

# ---- latent correlation matrix --------------------------------------------

test_that("the latent correlation matrix is recovered for each pair type", {
  skip_on_cran()
  # n = 6000. Over 100 replications the six estimates had standard
  # deviations between 0.006 and 0.015 (binary with four-level column) and
  # a largest error of 0.052; tolerance 0.08.
  withr::local_seed(106)
  sigma <- matrix(0.5, 4, 4)
  sigma[1, 2] <- sigma[2, 1] <- 0.7
  sigma[3, 4] <- sigma[4, 3] <- -0.3
  diag(sigma) <- 1
  z <- latent_normal(6000, sigma)
  cols <- list(
    exp(z[, 1]),
    z[, 2]^3,
    as.integer(z[, 3] > 0.5) + 1L,
    findInterval(z[, 4], c(-1, 0, 1)) + 1L
  )
  roles <- c("continuous", "continuous", "ordinal", "ordinal")
  fit <- .latent_correlation(cols, roles)
  expect_equal(nrow(fit$skipped), 0L)
  expect_identical(fit$r, t(fit$r))
  expect_identical(diag(fit$r), rep(1, 4))
  expect_lt(max(abs(fit$r - sigma)), 0.08)
})

test_that("the estimation step uses no random numbers", {
  withr::local_seed(107)
  z <- bivariate(300, 0.6)
  # ties in the continuous column: ranks are averaged, not broken at random
  cols <- list(round(z[, 1], 1), as.integer(z[, 2] > 0) + 1L,
               findInterval(z[, 1] + z[, 2], c(-1, 1)) + 1L)
  roles <- c("continuous", "ordinal", "ordinal")
  withr::local_seed(1)
  before <- .Random.seed
  first <- .latent_correlation(cols, roles)$r
  expect_identical(.Random.seed, before)
  withr::local_seed(2)
  second <- .latent_correlation(cols, roles)$r
  expect_identical(first, second)
})

test_that("pairs that cannot be estimated get 0 and are listed", {
  withr::local_seed(108)
  z <- bivariate(200, 0.8)
  x <- z[, 1]
  y <- as.integer(z[, 2] > 0) + 1L
  # w is observed in 9 rows only; v is constant where x is observed
  w <- rep(NA_real_, 200)
  w[1:9] <- z[1:9, 2]
  v <- rep(1L, 200)
  v[1:20] <- 2L
  x_part <- x
  x_part[1:20] <- NA
  fit <- .latent_correlation(list(x_part, y, w, v),
                             c("continuous", "ordinal", "continuous",
                               "ordinal"))
  expect_gt(fit$r[1, 2], 0.5)
  expect_gt(abs(fit$r[2, 4]), 0)
  pairs <- paste(fit$skipped[, 1], fit$skipped[, 2])
  expect_setequal(pairs, c("1 3", "2 3", "3 4", "1 4"))
  expect_identical(fit$r[1, 3], 0)
  expect_identical(fit$r[1, 4], 0)

  # 9 rows are too few, 10 are enough
  short <- .latent_correlation(list(x[1:9], z[1:9, 2]),
                               c("continuous", "continuous"))
  expect_equal(nrow(short$skipped), 1L)
  enough <- .latent_correlation(list(x[1:10], z[1:10, 2]),
                                c("continuous", "continuous"))
  expect_equal(nrow(enough$skipped), 0L)
  expect_equal(enough$r[1, 2],
               cor(qnorm(rank(x[1:10]) / 11), qnorm(rank(z[1:10, 2]) / 11)))
})

test_that("pairwise estimates use the rows observed together", {
  withr::local_seed(109)
  z <- bivariate(500, 0.6)
  x <- exp(z[, 1])
  y <- findInterval(z[, 2], c(-0.5, 0.7)) + 1L
  holes <- x
  holes[seq(1, 500, by = 3)] <- NA
  kept <- !is.na(holes)
  with_holes <- .latent_correlation(list(holes, y),
                                    c("continuous", "ordinal"))$r[1, 2]
  complete <- .latent_correlation(list(x[kept], y[kept]),
                                  c("continuous", "ordinal"))$r[1, 2]
  expect_identical(with_holes, complete)
})

test_that("a matrix that is not positive definite is repaired", {
  good <- matrix(c(1, 0.5, 0.2, 0.5, 1, 0.3, 0.2, 0.3, 1), 3)
  kept <- .correlation_factor(good)
  expect_identical(kept$change, 0)
  expect_equal(crossprod(kept$chol), good)

  # Eigenvalues 1.9, 1.9 and -0.8, the last with eigenvector (1, -1, 1).
  # Raising it to zero leaves 1.9 (I - v v' / 3): diagonal 1.9 * 2 / 3,
  # off-diagonal entries of size 1.9 / 3, so 0.5 after rescaling. A
  # matrix of this pattern is positive semidefinite up to 0.5 only, so
  # no correlation matrix of the pattern is closer.
  bad <- matrix(c(1, 0.9, -0.9, 0.9, 1, 0.9, -0.9, 0.9, 1), 3)
  expect_lt(min(eigen(bad, symmetric = TRUE)$values), 0)
  fixed <- .correlation_factor(bad)
  repaired <- crossprod(fixed$chol)
  expect_equal(repaired, matrix(c(1, 0.5, -0.5, 0.5, 1, 0.5, -0.5, 0.5, 1), 3),
               tolerance = 1e-5)
  # a correlation matrix: unit diagonal, positive definite
  expect_equal(diag(repaired), rep(1, 3), tolerance = 1e-12)
  expect_gt(min(eigen(repaired, symmetric = TRUE)$values), 0)
  expect_equal(fixed$change, max(abs(repaired - bad)), tolerance = 1e-10)
  expect_equal(fixed$change, 0.4, tolerance = 1e-5)

  # two identical columns: singular, repaired with a negligible change
  twin <- matrix(c(1, 1, 0.3, 1, 1, 0.3, 0.3, 0.3, 1), 3)
  fixed <- .correlation_factor(twin)
  expect_lt(fixed$change, 1e-5)
  expect_equal(diag(crossprod(fixed$chol)), rep(1, 3), tolerance = 1e-12)
})

# ---- column roles ----------------------------------------------------------

test_that("column roles follow the observed values", {
  role <- function(x) .column_role(x, .column_kind(x))
  expect_identical(role(c(TRUE, FALSE, NA, TRUE)), "ordinal")
  expect_identical(role(c(TRUE, TRUE, NA)), "constant")
  expect_identical(role(factor(c("a", "b", "c"), ordered = TRUE)), "ordinal")
  expect_identical(role(factor(c("a", "b", "a"), levels = c("a", "b", "z"))),
                   "ordinal")
  expect_identical(role(factor(c("a", "b", "c"))), "nominal")
  expect_identical(role(c("no", "yes", "no", NA)), "ordinal")
  expect_identical(role(c("x", "y", "z")), "nominal")
  expect_identical(role(c("x", "x")), "constant")
  expect_identical(role(c(0, 1, 1, 0)), "ordinal")
  expect_identical(role(c(3.5, 7.25)), "ordinal")
  expect_identical(role(c(5L, 5L, NA)), "constant")
  # at most 20 distinct values and at least 5 observations per value
  expect_identical(role(rep(1:20, 5)), "ordinal")
  expect_identical(role(c(rep(1:20, 5), 21L)), "continuous")
  expect_identical(role(rep(1:20, 5)[-1]), "continuous")
  expect_identical(role(rep(c(1.5, 2.5, 4), 5)), "ordinal")
  expect_identical(role(rep(c(1.5, 2.5, 4), 4)), "continuous")
  expect_identical(role(as.numeric(1:40)), "continuous")
  # dates and times follow the rule for numbers
  day <- as.Date("2024-03-01")
  expect_identical(role(day + 0:39), "continuous")
  expect_identical(role(day + rep(c(0, 30), 6)), "ordinal")
  expect_identical(role(rep(day, 4)), "constant")
  expect_identical(role(as.difftime(rep(c(0, 4, 8, 12), 10),
                                    units = "weeks")), "ordinal")
  expect_identical(role(as.POSIXct("2024-03-01 10:00", tz = "UTC") +
                          3600 * 1:40), "continuous")
  expect_true(is.na(role(c(NA_real_, NA_real_))))
  expect_true(is.na(role(character(0))))
})

test_that("columns of other types have no kind", {
  expect_true(is.na(.column_kind(list(1, 2))))
  expect_true(is.na(.column_kind(data.frame(a = 1:2))))
  expect_true(is.na(.column_kind(matrix(1:4, 2))))
  expect_true(is.na(.column_kind(complex(real = 1:2, imaginary = 1))))
  expect_true(is.na(.column_kind(as.raw(1:2))))
  expect_true(is.na(.column_kind(as.POSIXlt("2024-03-01", tz = "UTC"))))
  expect_identical(.column_kind(1:2), "numeric")
  expect_identical(.column_kind(Sys.Date()), "time")
  expect_identical(.column_kind(factor("a")), "factor")
})

# ---- synthesize() on data with a known latent model ------------------------

# Six columns driven by one factor, so that every pair is correlated:
# latent correlations between 0.45 and 0.64.
mixed_latent_data <- function(n) {
  loadings <- c(0.8, 0.7, 0.8, 0.75, 0.7, 0.65)
  f <- rnorm(n)
  z <- vapply(loadings, function(l) l * f + sqrt(1 - l^2) * rnorm(n),
              numeric(n))
  data.frame(
    x = 50 + 10 * z[, 1],
    w = exp(z[, 2] / 2),
    b50 = as.numeric(z[, 3] > 0),
    b10 = as.integer(z[, 4] > qnorm(0.9)),
    o5 = findInterval(z[, 5], qnorm(c(0.1, 0.35, 0.65, 0.9))) + 1L,
    c2 = ifelse(z[, 6] > qnorm(0.4), "treated", "control"),
    stringsAsFactors = FALSE
  )
}

as_numbers <- function(d) {
  d$c2 <- as.numeric(d$c2 == "treated")
  as.matrix(d)
}

test_that("pairwise correlations of mixed columns are reproduced", {
  skip_on_cran()
  # 20000 real and 20000 synthetic rows. Over 40 replications with other
  # seeds the ratio of a synthetic to a real Pearson correlation had, for
  # each of the 15 pairs, a mean between 0.997 and 1.004 and a standard
  # deviation between 0.008 and 0.028 (pair b10, c2); the largest
  # deviation from 1 was 0.068. Tolerance 0.12. A copula on normal scores
  # of the numeric columns alone gave mean ratios of 0.64 (x, b50), 0.35
  # (x, b10), 0.23 (b50, b10), 0.92 (x, o5) and 0 for every pair with c2.
  withr::local_seed(110)
  real <- mixed_latent_data(20000)
  syn <- synthesize(real, seed = 5, retain_real = FALSE)
  expect_identical(unname(syn$roles),
                   c("continuous", "continuous", "ordinal", "ordinal",
                     "ordinal", "ordinal"))
  cor_real <- cor(as_numbers(real))
  cor_syn <- cor(as_numbers(as.data.frame(syn$synthetic)))
  ratio <- (cor_syn / cor_real)[upper.tri(cor_real)]
  expect_gt(min(cor_real[upper.tri(cor_real)]), 0.15)
  expect_lt(max(abs(ratio - 1)), 0.12)

  # Logistic slope of a binary column on a continuous one. In the same
  # replications the ratio of the synthetic to the real slope had a mean of
  # 1.002 and 0.998 and a standard deviation of 0.015 and 0.022 for b50 and
  # b10 (largest deviation 0.067); tolerance 0.1. The copula on normal
  # scores gave slopes of 0.52 and 0.29 times the real ones.
  slope <- function(d) {
    coef(glm(b50 ~ x, family = binomial(), data = d))[["x"]]
  }
  expect_lt(abs(slope(syn$synthetic) / slope(real) - 1), 0.1)
  slope10 <- function(d) {
    coef(glm(b10 ~ x, family = binomial(), data = d))[["x"]]
  }
  expect_lt(abs(slope10(syn$synthetic) / slope10(real) - 1), 0.1)
})

test_that("a two-by-two table of treatment and outcome is reproduced", {
  skip_on_cran()
  # 20000 rows. Over 40 replications the difference between a synthetic
  # and a real proportion had a standard deviation of 0.0045 and never
  # exceeded 0.01; tolerance 0.03. Drawing the character column on its own
  # gave the same proportion, 0.43, in both arms.
  withr::local_seed(111)
  n <- 20000
  treated <- rbinom(n, 1, 0.57)
  real <- data.frame(
    arm = ifelse(treated == 1, "treated", "control"),
    y = rbinom(n, 1, ifelse(treated == 1, 0.61, 0.19)),
    stringsAsFactors = FALSE
  )
  syn <- synthesize(real, seed = 6, retain_real = FALSE)$synthetic
  expect_type(syn$arm, "character")
  expect_type(syn$y, "integer")
  expect_setequal(unique(syn$y), c(0L, 1L))
  by_arm_real <- tapply(real$y, real$arm, mean)
  by_arm_syn <- tapply(syn$y, syn$arm, mean)
  expect_gt(by_arm_real[["treated"]] - by_arm_real[["control"]], 0.35)
  expect_lt(max(abs(by_arm_syn - by_arm_real)), 0.03)
  expect_lt(abs(mean(syn$arm == "treated") - mean(real$arm == "treated")),
            0.03)
})

# ---- types -----------------------------------------------------------------

typed_table <- function(n = 400) {
  z <- rnorm(n)
  data.frame(
    dbl = z * 3 + rnorm(n),
    whole = round(60 + 10 * z + rnorm(n, 0, 6)),
    int = as.integer(round(100 + 25 * z + rnorm(n, 0, 20))),
    bin = as.integer(z + rnorm(n) > 0),
    bin_dbl = as.numeric(z + rnorm(n) > 0.5),
    count = pmin(rpois(n, exp(0.3 * z)), 6L),
    lgl = z + rnorm(n) > 0.3,
    chr2 = ifelse(z + rnorm(n) > 0, "yes", "no"),
    chr3 = sample(c("red", "green", "blue"), n, replace = TRUE),
    fct2 = factor(ifelse(z + rnorm(n) > 0, "b", "a"),
                  levels = c("b", "a", "unused")),
    fct3 = factor(sample(c("x", "y", "z"), n, replace = TRUE),
                  levels = c("z", "y", "x", "unused")),
    ord = factor(c("lo", "mid", "hi")[findInterval(z + rnorm(n),
                                                   c(-0.5, 0.8)) + 1L],
                 levels = c("lo", "mid", "hi", "top"), ordered = TRUE),
    day = as.Date("2021-01-01") + round(200 + 60 * z + rnorm(n, 0, 30)),
    when = as.POSIXct("2021-03-01 08:00", tz = "America/New_York") +
      60 * round(5000 + 1000 * z + rnorm(n, 0, 500)),
    wait = as.difftime(round(exp(3 + 0.5 * z + rnorm(n, 0, 0.3))),
                       units = "mins"),
    visit = as.Date("2022-01-10") + 28 * sample(0:3, n, replace = TRUE),
    k = 7L,
    stringsAsFactors = FALSE
  )
}

test_that("type and class of every column are preserved", {
  withr::local_seed(112)
  real <- typed_table()
  expect_message(syn <- synthesize(real, seed = 7, retain_real = FALSE),
                 "chr3")
  out <- syn$synthetic
  expect_named(out, names(real))
  for (col in names(real)) {
    expect_identical(class(out[[col]]), class(real[[col]]), info = col)
    expect_identical(typeof(out[[col]]), typeof(real[[col]]), info = col)
  }
  expect_identical(
    unname(syn$roles),
    c("continuous", "continuous", "continuous", "ordinal", "ordinal",
      "ordinal", "ordinal", "ordinal", "nominal", "ordinal", "nominal",
      "ordinal", "continuous", "continuous", "continuous", "ordinal",
      "constant")
  )
  expect_named(syn$roles, names(real))

  # factors keep their levels, also unused ones, and their order
  for (col in c("fct2", "fct3", "ord")) {
    expect_identical(levels(out[[col]]), levels(real[[col]]), info = col)
    expect_false(any(out[[col]] %in% c("unused", "top")), info = col)
  }
  expect_true(is.ordered(out$ord))
  expect_false(is.ordered(out$fct2))
  expect_identical(attr(out$when, "tzone"), "America/New_York")
  expect_identical(units(out$wait), "mins")

  # whole-number columns stay whole
  for (col in c("whole", "int", "count", "wait", "day")) {
    v <- as.numeric(out[[col]])
    expect_true(all(v == round(v)), info = col)
  }
  expect_true(all(as.numeric(out$when) %% 60 == 0 |
                    as.numeric(out$when) == round(as.numeric(out$when))))
  expect_false(all(out$dbl == round(out$dbl)))

  # ordinal, nominal and constant columns return observed values only
  for (col in c("bin", "bin_dbl", "count", "lgl", "chr2", "chr3", "fct2",
                "fct3", "ord", "visit", "k")) {
    expect_true(all(out[[col]] %in% real[[col]]), info = col)
  }
  # continuous columns stay within the observed range
  for (col in c("dbl", "whole", "int", "day", "when", "wait")) {
    expect_gte(min(out[[col]]), min(real[[col]]))
    expect_lte(max(out[[col]]), max(real[[col]]))
  }
})

test_that("every type survives n = 0 and a table without rows", {
  withr::local_seed(113)
  real <- typed_table(60)
  none <- suppressMessages(synthesize(real, n = 0, seed = 1))$synthetic
  expect_equal(dim(none), c(0L, ncol(real)))
  empty <- real[0, c("chr2", "chr3", "fct3", "ord", "lgl", "day", "when")]
  from_empty <- synthesize(empty, seed = 1)$synthetic
  expect_equal(dim(from_empty), c(0L, ncol(empty)))
  for (col in names(empty)) {
    expect_identical(class(none[[col]]), class(real[[col]]), info = col)
    expect_identical(class(from_empty[[col]]), class(real[[col]]), info = col)
  }
  expect_identical(levels(from_empty$fct3), levels(real$fct3))
})

test_that("a numeric code passed as an ordered factor is ordinal", {
  withr::local_seed(114)
  z <- bivariate(300, 0.7)
  stage <- findInterval(z[, 2], seq(-1.5, 1.5, length.out = 24)) + 1L
  real <- data.frame(x = z[, 1], stage = stage)
  expect_identical(synthesize(real, seed = 1)$roles[["stage"]], "continuous")
  real$stage <- factor(stage, levels = 1:25, ordered = TRUE)
  syn <- synthesize(real, seed = 1)
  expect_identical(syn$roles[["stage"]], "ordinal")
  expect_s3_class(syn$synthetic$stage, "ordered")
})

# ---- missing values ---------------------------------------------------------

test_that("rates of missing values and joint missingness are reproduced", {
  # 3000 rows. Given the real table, a synthetic rate p has a standard
  # error of sqrt(p (1 - p) / 3000), at most 0.008 here; over 60
  # replications no rate was off by more than 0.02. Tolerance 0.04.
  withr::local_seed(115)
  n <- 3000
  z <- latent_normal(n, matrix(c(1, 0.6, 0.5, 0.6, 1, 0.4, 0.5, 0.4, 1), 3))
  real <- data.frame(
    a = exp(z[, 1]),
    b = as.integer(z[, 2] > 0),
    g = c("u", "v", "w")[findInterval(z[, 3], c(-0.4, 0.5)) + 1L],
    s = ifelse(z[, 3] + rnorm(n) > 0, "p", "q"),
    k = "same",
    stringsAsFactors = FALSE
  )
  together <- runif(n) < 0.12
  real$a[together] <- NA
  real$b[together] <- NA
  real$g[runif(n) < 0.25] <- NA
  real$s[runif(n) < 0.05] <- NA
  real$k[runif(n) < 0.3] <- NA

  expect_no_error(
    syn <- suppressMessages(synthesize(real, seed = 8, retain_real = FALSE))
  )
  out <- syn$synthetic
  for (col in names(real)) {
    expect_lt(abs(mean(is.na(out[[col]])) - mean(is.na(real[[col]]))), 0.04)
  }
  # a and b are always missing together in the real table
  expect_identical(is.na(out$a), is.na(out$b))
  # g is missing independently of a
  both_real <- mean(is.na(real$a) & is.na(real$g))
  expect_lt(abs(mean(is.na(out$a) & is.na(out$g)) - both_real), 0.04)
  expect_true(all(out$k %in% c("same", NA)))
  expect_type(out$b, "integer")

  # The correlation of the observed values is still reproduced. Over 60
  # replications the Pearson correlation of log(a) and b differed between
  # the two tables with a standard deviation of 0.017, at most by 0.047;
  # tolerance 0.08.
  seen <- function(d) !is.na(d$a) & !is.na(d$b)
  r_real <- cor(log(real$a[seen(real)]), real$b[seen(real)])
  r_syn <- cor(log(out$a[seen(out)]), out$b[seen(out)])
  expect_gt(r_real, 0.4)
  expect_lt(abs(r_syn - r_real), 0.08)
})

test_that("a table without missing values gets none", {
  withr::local_seed(116)
  real <- typed_table(100)
  out <- suppressMessages(synthesize(real, seed = 2))$synthetic
  expect_false(anyNA(out))
})

# ---- nominal columns and strata ---------------------------------------------

grouped_table <- function(n) {
  site <- sample(c("north", "south", "west"), n, replace = TRUE,
                 prob = c(0.5, 0.3, 0.2))
  shift <- c(north = -1, south = 0, west = 1.5)[site]
  z <- rnorm(n)
  data.frame(
    site = site,
    level = 10 + 3 * shift + z,
    event = as.integer(z * 0.8 + rnorm(n, 0, 0.6) + 0.8 * shift > 0),
    stringsAsFactors = FALSE
  )
}

test_that("nominal columns are announced and keep their frequencies", {
  withr::local_seed(117)
  real <- grouped_table(4000)
  real$site_f <- factor(real$site, levels = c("west", "south", "north"))
  expect_message(syn <- synthesize(real, seed = 9, retain_real = FALSE),
                 "not modeled")
  msg <- tryCatch(synthesize(real, seed = 9), message = conditionMessage)
  expect_match(msg, "site")
  expect_match(msg, "site_f")
  expect_match(msg, "strata")
  expect_match(msg, "ordered factor")
  expect_no_match(msg, "level")
  expect_identical(unname(syn$roles[c("site", "site_f")]),
                   c("nominal", "nominal"))
  out <- syn$synthetic
  # a synthetic share has a standard error below 0.008; over 40
  # replications none was off by more than 0.021. Tolerance 0.04.
  share_real <- prop.table(table(real$site))
  share_syn <- prop.table(table(out$site))[names(share_real)]
  expect_lt(max(abs(share_syn - share_real)), 0.04)
  expect_identical(levels(out$site_f), levels(real$site_f))
  # without strata the association with the other columns is lost: the
  # site means of `level` span 7.5 in the real table and, in the same
  # replications, at most 0.35 in the synthetic one
  means_real <- tapply(real$level, real$site, mean)
  means_syn <- tapply(out$level, out$site, mean)
  expect_gt(diff(range(means_real)), 6)
  expect_lt(diff(range(means_syn)), 1)
  # tables without nominal columns give no message
  expect_no_message(synthesize(real[c("level", "event")], seed = 9))
})

test_that("strata keep the association of a nominal column", {
  skip_on_cran()
  # 6000 rows in three strata of about 3000, 1800 and 1200. Over 40
  # replications the largest difference between the tables was 0.067 for a
  # stratum mean of `level`, 0.031 for an event rate, 0.042 for a
  # correlation within a stratum and 0.018 for a stratum share;
  # tolerances 0.2, 0.06, 0.1 and 0.04.
  withr::local_seed(118)
  real <- grouped_table(6000)
  expect_no_message(
    syn <- synthesize(real, seed = 10, strata = "site", retain_real = FALSE)
  )
  expect_identical(unname(syn$roles), c("stratum", "continuous", "ordinal"))
  out <- syn$synthetic
  expect_equal(nrow(out), 6000L)
  expect_type(out$site, "character")
  expect_type(out$event, "integer")
  sites <- c("north", "south", "west")
  means_real <- tapply(real$level, real$site, mean)[sites]
  means_syn <- tapply(out$level, out$site, mean)[sites]
  expect_lt(max(abs(means_syn - means_real)), 0.2)
  rate_real <- tapply(real$event, real$site, mean)[sites]
  rate_syn <- tapply(out$event, out$site, mean)[sites]
  expect_gt(diff(range(rate_real)), 0.5)
  expect_lt(max(abs(rate_syn - rate_real)), 0.06)
  # the association of level and event within a stratum is kept as well
  within <- function(d) {
    vapply(sites, function(s) {
      cor(d$level[d$site == s], d$event[d$site == s])
    }, numeric(1))
  }
  expect_lt(max(abs(within(out) - within(real))), 0.1)
  # stratum sizes are multinomial with the observed shares
  share_real <- prop.table(table(real$site))[sites]
  share_syn <- prop.table(table(out$site))[sites]
  expect_lt(max(abs(share_syn - share_real)), 0.04)
  expect_false(identical(as.vector(table(out$site)[sites]),
                         as.vector(table(real$site)[sites])))
  # rows are shuffled: the strata do not come in three blocks
  expect_gt(length(rle(out$site)$lengths), 1000)
})

test_that("strata of any type work, a missing value being its own stratum", {
  withr::local_seed(119)
  n <- 900
  real <- data.frame(
    grp = factor(sample(c("a", "b"), n, replace = TRUE),
                 levels = c("b", "a", "unused")),
    wave = sample(c(1L, 2L, NA), n, replace = TRUE),
    x = rnorm(n),
    y = rbinom(n, 1, 0.4)
  )
  real$x <- real$x + ifelse(is.na(real$wave), 5, real$wave)
  syn <- synthesize(real, seed = 11, strata = c("grp", "wave"),
                    retain_real = FALSE)
  out <- syn$synthetic
  expect_identical(unname(syn$roles),
                   c("stratum", "stratum", "continuous", "ordinal"))
  expect_identical(levels(out$grp), levels(real$grp))
  expect_type(out$wave, "integer")
  # six strata, the missing wave among them
  expect_equal(nrow(unique(out[c("grp", "wave")])), 6L)
  expect_lt(abs(mean(is.na(out$wave)) - mean(is.na(real$wave))), 0.06)
  expect_gt(mean(out$x[is.na(out$wave)]), 4.5)
  expect_lt(mean(out$x[out$wave %in% 1L]), 1.5)
  # all columns in strata: the observed combinations are resampled
  only <- synthesize(real[c("grp", "wave")], seed = 3,
                     strata = c("grp", "wave"))$synthetic
  expect_equal(dim(only), c(900L, 2L))
  # a column never observed in one stratum is missing there and only there
  real$y[real$grp == "a"] <- NA
  part <- synthesize(real, seed = 11, strata = "grp")$synthetic
  expect_identical(is.na(part$y), part$grp == "a")
  # n = 0
  none <- synthesize(real, n = 0, seed = 3, strata = "grp")$synthetic
  expect_equal(dim(none), c(0L, 4L))
  expect_s3_class(none$grp, "factor")
})

test_that("small strata give an error or a warning that names them", {
  withr::local_seed(120)
  real <- data.frame(
    site = c(rep("big", 60), rep("minor", 12), "single"),
    x = rnorm(73),
    y = rbinom(73, 1, 0.5),
    stringsAsFactors = FALSE
  )
  err <- expect_error(synthesize(real, seed = 1, strata = "site"),
                      "two rows")
  expect_match(conditionMessage(err), "site = single")
  expect_no_match(conditionMessage(err), "minor")
  expect_no_match(conditionMessage(err), "big")

  real <- real[real$site != "single", ]
  warn <- expect_warning(
    syn <- synthesize(real, seed = 1, strata = "site"),
    "fewer than 30 rows"
  )
  expect_match(conditionMessage(warn), "site = minor")
  expect_no_match(conditionMessage(warn), "big")
  expect_equal(nrow(syn$synthetic), 72L)
  # one warning, not one per stratum
  real$site[1:20] <- "other"
  warnings <- character()
  withCallingHandlers(
    synthesize(real, seed = 1, strata = "site"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1L)
  expect_match(warnings, "site = other")
  expect_match(warnings, "site = minor")
})

test_that("strata is checked and refused by the resampling methods", {
  real <- data.frame(g = rep(c("a", "b"), 40), x = seq(1, 80) + 0.5)
  for (m in c("bootstrap", "noise")) {
    expect_error(synthesize(real, method = m, seed = 1, strata = "g"),
                 "strata")
  }
  expect_error(synthesize(real, seed = 1, strata = "absent"), "absent")
  expect_error(synthesize(real, seed = 1, strata = 1), "strata")
  expect_error(synthesize(real, seed = 1, strata = c("g", "g")), "strata")
  expect_error(synthesize(real, seed = 1, strata = NA_character_), "strata")
  expect_error(synthesize(real, seed = 1, strata = character(0)), "strata")
  expect_no_error(synthesize(real, seed = 1, strata = "g"))
})

# ---- messages about the latent matrix ---------------------------------------

test_that("pairs that cannot be estimated are named in one warning", {
  withr::local_seed(121)
  real <- data.frame(x = rnorm(40), y = rnorm(40), z = rnorm(40))
  real$z[10:40] <- NA
  warnings <- character()
  syn <- withCallingHandlers(
    synthesize(real, seed = 1),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1L)
  expect_match(warnings, "x ~ z")
  expect_match(warnings, "y ~ z")
  expect_no_match(warnings, "x ~ y")
  expect_match(warnings, "set to 0")
  expect_equal(nrow(syn$synthetic), 40L)
})

test_that("a repaired latent matrix is reported when entries move", {
  # x and y are observed together where they agree, x and z where they
  # agree, y and z where they disagree: the three pairwise estimates
  # cannot belong to one correlation matrix
  withr::local_seed(122)
  n <- 300
  base <- rnorm(n)
  real <- data.frame(x = c(base, base, rep(NA, n)),
                     y = c(base, rep(NA, n), base),
                     z = c(rep(NA, n), base, -base))
  real <- real + rnorm(3 * n * 3, 0, 0.05)
  expect_message(syn <- synthesize(real, seed = 1),
                 "not positive definite")
  msg <- tryCatch(synthesize(real, seed = 1), message = conditionMessage)
  expect_match(msg, "Largest change of an entry: [0-9.]+")
  expect_equal(dim(syn$synthetic), c(900L, 3L))
  # no message when the matrix is fine or the change is negligible
  x <- rnorm(60)
  expect_no_message(synthesize(data.frame(a = x, b = x, c = rnorm(60)),
                               seed = 1))
})

# ---- other column types ------------------------------------------------------

test_that("columns of other types stop with an error naming them", {
  base <- data.frame(x = seq(1, 30) + 0.5)
  cases <- list()
  cases$listed <- base
  cases$listed$bad_col <- as.list(seq_len(30))
  cases$nested <- base
  cases$nested$bad_col <- data.frame(a = 1:30, b = 30:1)
  cases$matrix <- base
  cases$matrix$bad_col <- matrix(seq(0.5, 30), 30, 2)
  cases$complex <- base
  cases$complex$bad_col <- complex(real = 1:30, imaginary = 1)
  cases$raw <- base
  cases$raw$bad_col <- as.raw(rep(1:3, 10))
  for (case in names(cases)) {
    err <- expect_error(synthesize(cases[[case]], seed = 1), "another type",
                        info = case)
    expect_match(conditionMessage(err), "bad_col", info = case)
    expect_no_match(conditionMessage(err), "\"x\"", info = case)
    # the resampling methods copy such columns
    expect_no_error(synthesize(cases[[case]], method = "bootstrap", seed = 1))
  }

  env <- environment()
  setClass("sd_test_measure", contains = "numeric",
           slots = c(unit = "character"), where = env)
  on.exit(removeClass("sd_test_measure", where = env), add = TRUE)
  s4 <- tibble::tibble(x = seq(1, 30) + 0.5)
  s4$bad_col <- new("sd_test_measure", seq(1, 30) / 7, unit = "kg")
  err <- expect_error(synthesize(s4, seed = 1), "another type")
  expect_match(conditionMessage(err), "bad_col")
})

test_that("numbers of an unlisted class are handled as plain numbers", {
  withr::local_seed(123)
  real <- data.frame(x = rnorm(50))
  real$tagged <- structure(rnorm(50) + real$x, class = "sd_test_tagged_num")
  out <- synthesize(real, seed = 1)$synthetic
  expect_identical(class(out$tagged), "numeric")
  expect_gt(cor(out$x, out$tagged), 0.3)
})

# ---- reproducibility ---------------------------------------------------------

test_that("a seed fixes the result and leaves the caller's stream alone", {
  withr::local_seed(124)
  real <- typed_table(150)
  real$dbl[c(3, 40)] <- NA
  real$chr3[c(3, 77)] <- NA
  run <- function(...) suppressMessages(synthesize(real, ...))
  expect_identical(run(seed = 21), run(seed = 21))
  expect_identical(run(seed = 21, strata = "fct2"),
                   run(seed = 21, strata = "fct2"))
  expect_false(identical(run(seed = 21)$synthetic, run(seed = 22)$synthetic))

  withr::local_seed(7)
  before <- .Random.seed
  run(seed = 21, strata = "fct2")
  expect_identical(.Random.seed, before)
  expect_false(seed_left_behind(run(seed = 21)))

  # without a seed the caller's stream is used and gives the same table
  withr::local_seed(31)
  first <- run()$synthetic
  withr::local_seed(31)
  expect_identical(run()$synthetic, first)
})

test_that("a seeded synthesis does not reuse the random numbers of its seed", {
  # the fit uses no random numbers, so the deviates of the copula must not
  # be those of a table simulated after set.seed() with the same seed,
  # wherever in that stream the table's deviates start; unrelated columns
  # of 200 rows have a correlation with standard deviation 0.07
  withr::local_seed(42)
  real <- data.frame(age = rnorm(200, 65, 10), sbp = rnorm(200, 130, 20),
                     outcome = rbinom(200, 1, 0.3))
  syn <- synthesize(real, seed = 42)$synthetic
  expect_lt(abs(cor(real$age, syn$age)), 0.3)
  expect_lt(abs(cor(real$sbp, syn$sbp)), 0.3)

  withr::local_seed(3)
  one <- data.frame(x = rnorm(200))
  expect_lt(abs(cor(one$x, synthesize(one, seed = 3)$synthetic$x)), 0.3)

  # rows simulated one after another, as mvtnorm::rmvnorm() does
  withr::local_seed(8)
  byrow <- as.data.frame(matrix(rnorm(400), 200, 2, byrow = TRUE))
  again <- synthesize(byrow, seed = 8)$synthetic
  expect_lt(abs(cor(byrow$V1, again$V1)), 0.3)
  expect_lt(abs(cor(byrow$V2, again$V2)), 0.3)

  # deviates that start after an odd number of uniforms: the default
  # normal generator takes two uniforms per deviate
  withr::local_seed(1)
  stats::runif(1)
  shifted <- data.frame(a = rnorm(300), b = rnorm(300))
  again <- synthesize(shifted, seed = 1)$synthetic
  expect_lt(abs(cor(shifted$a, again$a)), 0.3)
  expect_lt(abs(cor(shifted$b, again$b)), 0.3)

  # a common order of simulation, sample() of an odd length and then
  # rnorm(): reused deviates would show at a shift of the rows, so every
  # shift that leaves at least 100 rows is checked; the correlation of 100
  # unrelated rows has a standard deviation of 0.1
  withr::local_seed(5)
  sex <- sample(c("F", "M"), 201, replace = TRUE)
  age <- rnorm(201, 60, 10)
  drawn <- synthesize(data.frame(sex, age), seed = 5)$synthetic
  at_shift <- vapply(-101:101, function(k) {
    j <- seq_len(201) + k
    ok <- j >= 1 & j <= 201
    cor(drawn$age[ok], age[j[ok]])
  }, numeric(1))
  expect_lt(max(abs(at_shift)), 0.5)
})

test_that("an unseeded synthesis draws from the caller's stream", {
  # the stream of its own belongs to a seeded call: with seed = NULL the
  # caller's stream is used, so set.seed() with the seed the table was
  # simulated from makes the copula draw that table's deviates again, as
  # the help of `seed` says
  withr::local_seed(77)
  x <- data.frame(a = rnorm(200), b = rnorm(200))
  withr::local_seed(77)
  replay <- synthesize(x, seed = NULL)$synthetic
  expect_gt(cor(x$a, replay$a), 0.9)
  expect_gt(cor(x$b, replay$b), 0.9)
})

# ---- returned object ---------------------------------------------------------

test_that("the object reports roles and keeps no summary of the real data", {
  withr::local_seed(125)
  real <- typed_table(120)
  syn <- suppressMessages(synthesize(real, seed = 3, retain_real = FALSE))
  expect_named(syn, c("synthetic", "method", "n_original", "n_synthetic",
                      "variables", "retains_real", "roles"))
  expect_type(syn$roles, "character")
  expect_true(all(syn$roles %in% c("continuous", "ordinal", "nominal",
                                   "constant", "stratum")))
  shown <- cli::cli_fmt(print(syn))
  expect_true(any(grepl(
    "Column roles: 6 continuous, 8 ordinal, 2 nominal, 1 constant", shown,
    fixed = TRUE
  )))
  # the resampling methods have no roles and print as before
  for (m in c("bootstrap", "noise")) {
    expect_warning(
      other <- synthesize(real, method = m, seed = 3, retain_real = FALSE),
      "few distinct whole numbers"
    )
    expect_named(other, c("synthetic", "method", "n_original", "n_synthetic",
                          "variables", "retains_real"))
    expect_false(any(grepl("roles", cli::cli_fmt(print(other)))))
  }
})
