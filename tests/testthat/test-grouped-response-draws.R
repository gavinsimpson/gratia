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

test_that("grouped Gaussian draws use the same fitted covariance as intervals", {
  m <- grouped_covariance_fixture()
  X <- predict(m, type = "lpmatrix")
  partner <- seq_len(nrow(X)) + c(1L, -1L)
  Z <- X - X[partner, , drop = FALSE]
  for (uc in c(FALSE, TRUE)) {
    beta <- withr::with_seed(19, mgcv::rmvn(4, coef(m), vcov(m, unconditional = uc)))
    expected <- plogis(Z %*% t(beta))
    draws <- fitted_samples(m, n_draws = 4, seed = 19, unconditional = uc,
      mvn_method = "mgcv")
    expect_equal(draws$.fitted, as.numeric(expected))
  }

  # Joint response sampling uses a separate random stream for the counts.
  # Supplying Vc as the default covariance must reproduce the same draws.
  ref <- m
  ref$Vp <- m$Vc
  ref$Vc <- NULL
  expect_equal(posterior_samples(m, n_draws = 4, seed = 22,
    unconditional = TRUE)$.response,
    posterior_samples(ref, n_draws = 4, seed = 22)$.response)
  m$Vc <- NULL
  expect_warning(fallback <- fitted_samples(m, n_draws = 4, seed = 19,
    unconditional = TRUE), "smoothness uncertainty not available")
  expect_equal(fallback$.fitted, fitted_samples(m, n_draws = 4, seed = 19)$.fitted)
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

test_that("grouped responses match supplied draws by coefficient name", {
  m <- grouped_response_fixture()
  b <- post_draws(m, n_draws = 4, chains = 2, seed = 63)
  shuffled <- b[, rev(seq_len(ncol(b)))]
  attr(shuffled, "sampling") <- attr(b, "sampling")
  attr(shuffled, "fixed_acceptance") <- c(0.6, 0.4)
  attr(shuffled, "rw_acceptance") <- c(0.3, 0.5)
  restored <- post_draws(m, method = "user", draws = shuffled)
  expect_identical(restored[, ], b[, ])
  for (field in c("sampling", "fixed_acceptance", "rw_acceptance")) {
    expect_identical(attr(restored, field), attr(shuffled, field))
  }
  expect_identical(user_draws(m, draws = shuffled, index = 2:3)[, ], b[, 2:3])
  expect_identical(user_draws(m, draws = unname(b[, ])), unname(b[, ]))
  fitted <- function(x) fitted_samples(m, method = "user", draws = x)
  simulated <- function(x) posterior_samples(m, method = "user", draws = x,
    seed = 16)
  expect_identical(fitted(shuffled), fitted(b))
  expect_identical(simulated(shuffled), simulated(b))
  check <- function(x, stream) {
    plot <- posterior_predictive_plot(m, n = 4, method = "user", draws = x,
      seed = 16, scalable = stream, batch_size = 2)
    lapply(plot$layers, `[[`, "data")
  }
  expect_equal(check(shuffled, TRUE), check(b, FALSE), ignore_attr = TRUE)
})

test_that("grouped predictive checks keep supplied draw and chain identities", {
  m <- grouped_response_fixture()
  b <- post_draws(m, n_draws = 8, chains = 2, seed = 63)
  # Retain two iterations per chain, reversing both rows and columns.
  keep <- c(7L, 6L, 3L, 2L)
  subset <- b[keep, rev(seq_len(ncol(b)))]
  ids <- attr(b, "sampling")$draw_ids[keep, ]
  ids$.draw <- 100L + 3L * ids$.draw
  attr(subset, "sampling") <- list(draw_ids = ids)
  ref <- posterior_samples(m, method = "user", draws = b[keep, ], seed = 16)
  samples <- posterior_samples(m, method = "user", draws = subset, seed = 16)
  expect_identical(samples$.response, ref$.response)
  expect_identical(samples$.draw, ids$.draw[ref$.draw])
  expect_identical(samples$.chain, ids$.chain[ref$.draw])
  expect_identical(samples$.iteration, ids$.iteration[ref$.draw])

  check <- function(stream) posterior_predictive_plot(m, n = 4,
    method = "user", draws = subset, seed = 16, scalable = stream, batch_size = 2)
  raw <- check(FALSE)$data
  streamed <- check(TRUE)$data
  expect_identical(attr(raw, "sampling")$draw_ids, ids)
  expect_identical(attr(streamed, "sampling")$draw_ids, ids)
  expect_identical(raw$.draw[raw$.draw > 0L], samples$.draw)
  expect_identical(raw$.response[raw$.draw > 0L], samples$.response)
  expect_setequal(unique(streamed$.draw), c(0L, ids$.draw))
  for (id in ids$.draw) {
    counts <- samples$.response[samples$.draw == id]
    curve <- streamed[streamed$.draw == id, ]
    expected <- tabulate(match(counts, curve$.response), nbins = nrow(curve))
    expect_equal(curve$.density, expected / length(counts))
  }
})

test_that("grouped coefficient diagnostics retain the requested names", {
  skip_if_not_installed("posterior")
  m <- grouped_response_fixture()
  b <- post_draws(m, n_draws = 400, chains = 2, seed = 28)
  shuffled <- b[, rev(seq_len(ncol(b)))]
  attr(shuffled, "sampling") <- attr(b, "sampling")
  nm <- colnames(b)[3:2]
  selected <- post_draws(m, method = "user", draws = shuffled, index = nm,
    diagnostics = TRUE)
  expect_identical(selected[, ], b[, nm])
  expect_identical(attr(selected, "sampling")$coefficients$variable, nm)
})

test_that("grouped families reject ambiguous or invalid coefficient draws", {
  m <- grouped_response_fixture()
  b <- rbind(coef(m), -coef(m))
  for (label in c("", NA_character_, "unknown", colnames(b)[2L])) {
    bad <- b
    colnames(bad)[1L] <- label
    expect_error(fitted_samples(m, method = "user", draws = bad),
      "coefficient names")
  }
  for (value in list(Inf, NaN, NA_real_, "text")) {
    bad <- b
    bad[1L, 1L] <- value
    expect_error(posterior_samples(m, method = "user", draws = bad),
      "finite numeric")
  }
  expect_error(posterior_predictive_plot(m, method = "user", n = 2,
    draws = bad, scalable = TRUE), "finite numeric")
})

test_that("families can rule out MH before any backend starts sampling", {
  m <- grouped_response_fixture()
  reason <- "The likelihood does not identify a finite upper limit."
  m$family$gratia_mh_unavailable <- reason
  for (backend in c("mgcv", "family", "gratia")) {
    expect_error(mh_draws(m, n_draws = 2, burnin = 0, mh_backend = backend),
      reason, fixed = TRUE)
  }
  expect_error(fitted_samples(m, method = "mh", n_draws = 2), reason, fixed = TRUE)
  expect_error(posterior_predictive_plot(m, n = 2, method = "mh",
    scalable = TRUE), reason, fixed = TRUE)
  b <- post_draws(m, n_draws = 2, seed = 11)
  expect_identical(post_draws(m, method = "user", draws = b), b)
  for (bad in list(TRUE, "", NA_character_, c("A", "B"))) {
    m$family$gratia_mh_unavailable <- bad
    expect_error(mh_draws(m, n_draws = 2), "gratia_mh_unavailable")
  }
})

test_that("grouped fits without smooths use the family likelihood for MH", {
  m <- m_only_para
  m$family$gratia_grouped <- grouped_response_fixture()$family$gratia_grouped
  b <- post_draws(m, method = "mh", n_draws = 4, burnin = 2, chains = 2,
    seed = 91)
  reference <- mh_draws(m, mh_backend = "family", n_draws = 4, burnin = 2,
    chains = 2, seed = 91)
  expect_identical(b[, ], reference[, ])
  expect_identical(attr(b, "sampling")$chains$backend, rep("family", 2))
  expect_error(mh_draws(m, mh_backend = "mgcv", n_draws = 2), "without smooths")
  m$family$gratia_mh_unavailable <- "No proper target"
  expect_error(mh_draws(m, n_draws = 2), "No proper target")
})
