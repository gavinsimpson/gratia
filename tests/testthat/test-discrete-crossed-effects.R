test_that("crossed random intercepts use the fitted coefficient order in basis()", {
  for (discrete in c(FALSE, TRUE)) {
    m <- crossed_bam_fixture(discrete)
    nd <- model.frame(m)[1:12, ]
    expected <- as.numeric(predict(m, newdata = nd, type = "terms"))
    weighted <- basis(m, data = nd)
    raw <- basis(m, data = nd, unweighted = TRUE)
    values <- matrix(weighted$.value, nrow = nrow(nd), byrow = TRUE)
    X <- matrix(raw$.value, nrow = nrow(nd), byrow = TRUE)
    expect_equal(rowSums(values), expected)
    expect_equal(as.numeric(X %*% coef(m)[-1]), expected)
  }
})

test_that("dense and blocked MH targets retain crossed random intercepts", {
  for (discrete in c(FALSE, TRUE)) {
    m <- crossed_bam_fixture(discrete)
    dense <- sampling_target(m, compiled = TRUE)
    blocked <- sampling_target(m, dense_limit = 0, block_size = 23L)
    family <- sampling_family_target(m)
    expect_null(blocked$X)
    for (target in list(dense, family)) {
      expect_equal(as.numeric(target$X %*% coef(m)), as.numeric(fitted(m)))
    }
    # The Gaussian posterior has zero gradient at the penalised fit.
    for (target in list(dense, blocked)) {
      result <- sampling_target_eval(target, target$beta, gradient = TRUE)
      expect_lt(max(abs(result$gradient)), 1e-7)
      expect_equal(result$value, sampling_target_eval(family, family$beta))
    }
  }
})

test_that("both response derivative methods recover each crossed random slope", {
  for (discrete in c(FALSE, TRUE)) {
    m <- crossed_bam_fixture(discrete, slope = TRUE)
    nd <- model.frame(m)[1:12, ]
    h <- 1e-4
    upper <- predict(m, newdata = transform(nd, x = x + h))
    lower <- predict(m, newdata = transform(nd, x = x - h))
    expected <- as.numeric((upper - lower) / (2 * h))
    delta <- response_derivatives(m, data = nd, focal = "x", uncertainty = "delta")
    sim <- response_derivatives(m, data = nd, focal = "x", uncertainty = "simulation",
      method = "user", draws = rbind(coef(m), coef(m)), seed = 12)
    expect_equal(delta$.derivative, expected, tolerance = 1e-6)
    expect_equal(sim$.derivative, expected, tolerance = 1e-6)
  }
})

test_that("ALE averages native prediction differences for crossed random slopes", {
  for (discrete in c(FALSE, TRUE)) {
    m <- crossed_bam_fixture(discrete, slope = TRUE)
    d <- model.frame(m)
    curve <- ale(m, focal = "x", n_bins = 8, center = FALSE)
    breaks <- curve$.value
    bin <- cut(d$x, breaks, include.lowest = TRUE, labels = FALSE)
    lower <- predict(m, newdata = transform(d, x = breaks[bin]))
    upper <- predict(m, newdata = transform(d, x = breaks[bin + 1L]))
    expected <- c(0, cumsum(tapply(upper - lower, bin, mean)))
    expect_equal(curve$.ale, as.numeric(expected))
  }
})
