test_that("simulation and response samplers keep whole groups together", {
  m <- grouped_response_fixture()
  group <- rep(seq_len(length(m$y) / 2L), each = 2L)
  totals <- rowsum(m$y, group)
  withr::local_seed(32)
  before <- .Random.seed
  sim <- simulate(m, nsim = 3, seed = 41)
  pred <- predicted_samples(m, n_draws = 3, seed = 41)
  beta <- coef(m)
  post <- posterior_samples(m, method = "user", draws = rbind(beta, beta, beta),
    seed = 41)
  expect_identical(.Random.seed, before)
  expect_s3_class(sim, "simulate_gratia")
  expect_s3_class(post, "posterior_samples")
  expect_identical(attr(sim, "row_ids"), seq_along(m$y))
  expect_equal(pred$.response, as.numeric(as.matrix(sim)))
  expect_equal(post$.response, pred$.response)
  expect_identical(post$.row, rep(seq_along(m$y), 3L))
  for (x in sim) expect_equal(rowsum(x, group), totals)
})

test_that("fitted samples normalise each complete group for every draw", {
  m <- grouped_response_fixture()
  d <- tiny_eg1[1:6, c("x0", "x1", "x2", "x3")]
  g <- c("z", "b", "a", "a", "z", "b")
  k <- c(2, 2, 1, 2, 1, 1)
  size <- c(13, 8, 2)
  beta <- rbind(coef(m), -coef(m))
  eta <- predict(m, d, type = "lpmatrix") %*% t(beta)
  partner <- c(5, 6, 4, 3, 1, 2)
  p <- plogis(eta - eta[partner, ])
  prob <- fitted_samples(m, data = d, group = g, category = k,
    method = "user", draws = beta)
  counts <- fitted_samples(m, data = d, group = g, category = k,
    totals = size, quantity = "expectation", method = "user", draws = beta)
  link <- fitted_samples(m, data = d, scale = "link", method = "user", draws = beta)
  expect_identical(prob$.row, rep(1:6, 2))
  expect_identical(unique(prob$.parameter), "probability")
  expect_equal(prob$.fitted, as.numeric(p))
  expect_identical(unique(counts$.parameter), "expectation")
  expect_equal(counts$.fitted, as.numeric(p * size[match(g, unique(g))]))
  expect_equal(link$.fitted, as.numeric(eta))
  train <- fitted_samples(m, method = "user", draws = beta,
    quantity = "expectation")
  i <- rep(seq_len(length(m$y) / 2L), each = 2L)
  expect_equal(rowsum(matrix(train$.fitted, ncol = 2), i),
    rowsum(cbind(m$y, m$y), i))
  expect_identical(attr(prob, "prediction_info")$quantity, "parameters")
  expect_identical(attr(counts, "prediction_info")$quantity, "expectation")
})

test_that("new response draws use supplied totals in first appearance order", {
  m <- grouped_response_fixture()
  d <- tiny_eg1[1:6, c("x0", "x1", "x2", "x3")]
  g <- c("z", "b", "a", "a", "z", "b")
  k <- c(2, 2, 1, 2, 1, 1)
  size <- c(13, 8, 2)
  post <- posterior_samples(m, data = d, group = g, category = k, totals = size,
    n_draws = 4, chains = 2, seed = 20)
  pred <- predicted_samples(m, data = d, group = g, category = k, totals = size,
    n_draws = 4, seed = 20)
  expect_identical(post$.chain, rep(1:2, each = 12L))
  for (s in list(post, pred)) {
    expect_identical(s$.row, rep(1:6, 4))
    sums <- rowsum(matrix(s$.response, nrow = 6), g, reorder = FALSE)
    expect_equal(as.numeric(sums), rep(size, 4))
  }
  expect_error(simulate(m, data = d, group = g, category = k), "totals")
  expect_error(posterior_samples(m, n_draws = 2, data = d), "group and category")
  expect_error(fitted_samples(m, n_draws = 2, data = d, group = g,
    category = k, quantity = "expectation"), "totals")
  expect_error(simulate(m, weights = 1), "weights")
  expect_error(posterior_samples(m, n_draws = 2, weights = 1), "weights")
  expect_error(predicted_samples(m, n_draws = 2, exclude = "s(x0)"), "grouped")
  expect_error(simulate(m_tiny_eg1, group = g), "grouped response")
})

test_that("posterior checks use joint count draws in both plotting modes", {
  m <- grouped_response_fixture()
  raw <- posterior_predictive_plot(m, n = 3, seed = 8, scalable = FALSE)
  post <- posterior_samples(m, n_draws = 3, seed = 8)
  expect_equal(raw$data$.response[raw$data$.draw > 0L], post$.response)
  expect_true(isTRUE(attr(diagnostic_posterior_observed(m), "discrete")[[1L]]))
  streamed <- posterior_predictive_plot(m, n = 3, seed = 8,
    scalable = TRUE, batch_size = 2)
  expect_equal(lapply(streamed$layers, `[[`, "data"),
    lapply(raw$layers, `[[`, "data"), ignore_attr = TRUE)
  p <- appraise(m, ppcheck = TRUE, n_ppc = 3, seed = 8,
    scalable = TRUE, method = "normal")
  expect_equal(p[[3L]]$data, streamed$data)
  expect_error(posterior_predictive_plot(m, n = 2, seed = 8, scalable = TRUE,
    totals = 4), "totals")
})
