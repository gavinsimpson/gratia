distributional_samples_data <- function() {
  withr::with_seed(408, {
    n <- 180L
    d <- data.frame(x = runif(n, -.7, .7), z = runif(n, -.8, .8))
    d$off <- .2 + d$x / 3
    d$off2 <- -.3 + d$z / 4
    d$y <- sample(0:2, n, replace = TRUE)
    d
  })
}

test_that("multinomial fitted draws honour scale and each predictor's offset", {
  d <- distributional_samples_data()
  m <- mgcv::gam(list(y ~ x + offset(off), ~ z + offset(off2)),
    data = d, family = mgcv::multinom(K = 2))
  B <- rbind(coef(m), coef(m) + c(.15, -.08, -.2, .12))
  for (training in c(TRUE, FALSE)) {
    nd <- if (training) d else d[c(3, 27, 95), ]
    if (!training) {
      nd$off <- nd$off + c(.5, -.2, .7)
      nd$off2 <- nd$off2 + c(-.3, .6, -.1)
    }
    input <- if (training) NULL else nd
    eta <- lapply(seq_len(nrow(B)), function(j) {
      cbind(0, B[j, 1] + B[j, 2] * nd$x + nd$off,
        B[j, 3] + B[j, 4] * nd$z + nd$off2)
    })
    # The first coefficient draw reproduces native prediction, including offsets.
    expect_equal(unname(eta[[1]][, -1]),
      unname(predict(m, newdata = nd, type = "link")))
    for (scale in c("linear_predictor", "response")) {
      expect_silent(a <- fitted_samples(m, data = input, method = "user",
        draws = B, scale = scale))
      expect_identical(nrow(a), nrow(nd) * 3L * nrow(B))
      expect_identical(a$.row, rep(seq_len(nrow(nd)), 3L * nrow(B)))
      expect_identical(a$.category, rep(paste0("category", 1:3),
        each = nrow(nd), times = nrow(B)))
      expect_identical(a$.draw, rep(1:2, each = 3L * nrow(nd)))
      for (j in seq_len(nrow(B))) {
        expected <- eta[[j]]
        if (scale == "response") {
          expected <- exp(expected) / rowSums(exp(expected))
        }
        actual <- a[a$.draw == j, ]
        expect_equal(actual$.fitted, as.numeric(expected))
      }
    }
  }
})

test_that("fitted draws keep their order across a partial final batch", {
  m <- sampling_linear_model
  wt <- model.frame(m)$wt
  # Include one more draw than fits in a batch of 100,000 predictions.
  id <- seq_len(100000L %/% length(wt) + 1L)
  B <- cbind(id, -id / 10)
  out <- fitted_samples(m, method = "user", draws = B)
  expect_identical(out$.row, rep(seq_along(wt), length(id)))
  expect_identical(out$.draw, rep(id, each = length(wt)))
  expect_equal(out$.fitted, as.numeric(outer(1 - wt / 10, id)))
})

test_that("batched multivariate draws retain response labels and missing rows", {
  m <- m_mvn
  B <- rbind(coef(m), coef(m) + .05, coef(m) - .1)
  nd <- mvn_df[c(9, 3, 5, 9), ]
  nd$x0[2L] <- NA_real_
  for (data in list(nd, nd[2L, , drop = FALSE])) {
    context <- lss_prediction_context(m, data)
    # Compare the matrix calculation with one predictor evaluation per draw.
    reference <- context
    reference$predictors <- function(beta) lss_predictors(context, beta)
    for (quantity in c("parameters", "expectation")) {
      out <- distribution_fitted_draws(context, B, quantity, "response")
      expected <- distribution_fitted_draws(reference, B, quantity, "response")
      expect_equal(out, expected)
      expect_identical(out$.y, rep(c("response1", "response2"),
        each = nrow(data), times = nrow(B)))
      expect_identical(is.na(out$.fitted), is.na(data$x0[out$.row]))
    }
  }
})

test_that("one-predictor multinomial draws include the reference category", {
  d <- distributional_samples_data()
  d$y <- as.integer(d$y > 0)
  m <- mgcv::gam(list(y ~ x + offset(off)), data = d,
    family = mgcv::multinom(K = 1))
  B <- matrix(coef(m), nrow = 1L)
  nd <- d[c(4, 12), ]
  eta <- cbind(0, as.numeric(predict(m, nd, type = "link")))
  for (scale in c("linear_predictor", "response")) {
    a <- fitted_samples(m, data = nd, method = "user", draws = B, scale = scale)
    a <- a[order(a$.category, a$.row), ]
    expected <- if (scale == "response") exp(eta) / rowSums(exp(eta)) else eta
    expect_identical(unique(a$.category), paste0("category", 1:2))
    expect_identical(nrow(a), 4L)
    expect_equal(a$.fitted, as.numeric(expected))
  }
})

test_that("Gaussian location-scale fitted draws retain their mean interpretation", {
  for (location_link in c("identity", "log")) {
    d <- distributional_samples_data()
    mu <- 1 + d$x + d$off
    if (location_link == "log") mu <- exp(mu)
    d$y <- withr::with_seed(430, rnorm(nrow(d), mu,
      sd = .01 + exp(-.8 + .3 * d$z + d$off2)))
    m <- mgcv::gam(list(y ~ x + offset(off), ~ z + offset(off2)),
      data = d, family = mgcv::gaulss(link = list(location_link, "logb")))
    B <- rbind(coef(m), coef(m) + c(.2, -.1, .4, -.2))
    for (training in c(TRUE, FALSE)) {
      nd <- if (training) d else d[c(5, 23, 31), ]
      nd$off2 <- nd$off2 + if (training) 0 else .7
      input <- if (training) NULL else nd
      eta <- outer(nd$off, rep(1, nrow(B))) +
        outer(rep(1, nrow(nd)), B[, 1]) + outer(nd$x, B[, 2])
      for (scale in c("linear_predictor", "response")) {
        expect_silent(a <- fitted_samples(m, data = input, method = "user",
          draws = B, scale = scale))
        expected <- if (scale == "response" && location_link == "log") {
          exp(eta)
        } else eta
        expect_identical(unique(a$.parameter), c("mean", "sd"))
        expect_equal(a$.fitted[a$.parameter == "mean"], as.numeric(expected))
      }
    }
  }
})

test_that("zero-inflated Poisson fitted draws use both predictors for the mean", {
  d <- distributional_samples_data()
  d$y <- withr::with_seed(431, rpois(nrow(d), exp(.8 + d$x)))
  m <- mgcv::gam(list(y ~ x + offset(off), ~ z + offset(off2)),
    data = d, family = mgcv::ziplss())
  B <- rbind(coef(m), coef(m) + c(.2, -.1, .4, -.2))
  nd <- d[c(8, 35, 71), ]
  nd$off2 <- nd$off2 + .4
  for (input in list(NULL, nd)) {
    rows <- if (is.null(input)) d else input
    eta1 <- outer(rows$off, rep(1, nrow(B))) +
      outer(rep(1, nrow(rows)), B[, 1]) + outer(rows$x, B[, 2])
    eta2 <- outer(rows$off2, rep(1, nrow(B))) +
      outer(rep(1, nrow(rows)), B[, 3]) + outer(rows$z, B[, 4])
    # ziplss models a positive-count probability and a truncated Poisson.
    lambda <- exp(eta1)
    expected <- (-expm1(-exp(eta2))) * lambda / (-expm1(-lambda))
    expect_silent(a <- fitted_samples(m, data = input, method = "user",
      draws = B, quantity = "expectation", scale = "response"))
    expect_identical(unique(a$.parameter), "expectation")
    expect_equal(a$.fitted, as.numeric(expected))
    expect_silent(a <- fitted_samples(m, data = input, method = "user",
      draws = B, scale = "linear_predictor"))
    expect_identical(unique(a$.parameter), c("rate", "presence_probability"))
    expect_equal(a$.fitted[a$.parameter == "rate"], as.numeric(eta1))
    expect_silent(a <- posterior_samples(m, data = input, n_draws = nrow(B),
      method = "user", draws = B, seed = 14))
    expect_identical(nrow(a), nrow(rows) * nrow(B))
    expect_true(all(a$.response >= 0))
  }
  # Supporting known LSS families does not supply a mean for unknown ones.
  unknown <- m
  unknown$family$family <- "unknown_lss"
  for (input in list(NULL, nd)) {
    expect_error(fitted_samples(unknown, data = input, method = "user", draws = B),
      "Response-scale fitted samples are not supported for general family")
  }
})
