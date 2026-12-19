test_that("rtw() draws one Gamma total per positive Poisson count", {
  withr::local_seed(42)
  reference <- function(mu, p, phi) {
    size <- max(length(mu), length(p), length(phi))
    mu <- rep_len(mu, size)
    p <- rep_len(p, size)
    phi <- rep_len(phi, size)
    counts <- rpois(size, mu^(2 - p) / ((2 - p) * phi))
    vapply(seq_len(size), function(i) {
      if (counts[i] == 0) return(0)
      shape <- (2 - p[i]) / (p[i] - 1)
      scale <- phi[i] * (p[i] - 1) * mu[i]^(p[i] - 1)
      rgamma(1L, shape = counts[i] * shape, scale = scale)
    }, numeric(1L))
  }
  for (pars in list(
    list(mu = c(0, 2, 3, 0, 1), p = c(1.2, 1.8, 1.3, 1.6, 1.9), phi = 1),
    list(mu = c(0, 1, 2, 3), p = 1.5, phi = c(0.5, 1, 2, 3)),
    list(mu = 2, p = c(1.2, 1.8), phi = 1)
  )) {
    set.seed(42)
    expected <- do.call(reference, pars)
    set.seed(42)
    got <- do.call(rtw, pars)
    expect_equal(got, expected, tolerance = 1e-12)
  }
  expect_equal(rtw(c(0, 0), c(1.2, 1.8), 1), c(0, 0))
  expect_equal(rtw(numeric(), numeric(), numeric()), numeric())
  expect_error(rtw(1:3, c(1.2, 1.8), 1), "common nonzero length")
  expect_error(rtw(numeric(), 1.5, 1), "common nonzero length")
  expect_error(rtw(2, NA_real_, 1), "finite numeric")
  expect_error(rtw(2, 2, 1), "interval")
})

test_that("rtw() preserves zero mass, mean and variance for interleaved parameters", {
  withr::local_seed(123)
  mu <- c(.35, .8, 1.5, 3)
  p <- c(1.2, 1.8, 1.5, 1.35)
  phi <- c(.7, 1.6, 1.1, 2.4)
  n <- 40000L
  group <- rep(seq_along(mu), times = n)
  y <- rtw(mu[group], p[group], phi[group])

  zero <- exp(-mu^(2 - p) / ((2 - p) * phi))
  variance <- phi * mu^p
  # The fourth cumulant determines the sampling variance of var().
  kappa4 <- phi^3 * p * (2 * p - 1) * mu^(3 * p - 2)
  se_variance <- sqrt(kappa4 / n + 2 * variance^2 / (n - 1))
  for (i in seq_along(mu)) {
    values <- y[group == i]
    expect_lt(abs(mean(values == 0) - zero[i]), 6 * sqrt(zero[i] * (1 - zero[i]) / n))
    expect_lt(abs(mean(values) - mu[i]), 6 * sqrt(variance[i] / n))
    expect_lt(abs(var(values) - variance[i]), 6 * se_variance[i])
  }
})
