## Test rootograms() and related residuals functions

test_that("rootograms preserve count labels and expected frequencies", {
  for (model in list(b_pois, m_nb)) {
    mu <- fitted(model)
    k <- 0:27
    probabilities <- if (identical(model, b_pois)) {
      outer(mu, k, function(m, x) dpois(x, m))
    } else {
      outer(mu, k, function(m, x) dnbinom(x, mu = m, size = m_nb$family$getTheta(TRUE)))
    }
    out <- rootogram(model, max_count = max(k))
    expect_equal(unname(out$.fitted), colSums(probabilities))
    expect_identical(names(out$.fitted), as.character(k))
    expect_equal(unname(out$.bin), k)
  }
})

test_that("Gaussian rootograms use consecutive boundaries for unequal bins", {
  mu <- fitted(m_gam)
  breaks <- c(min(m_gam$y) - 1, quantile(m_gam$y, c(.1, .7)), max(m_gam$y) + 1)
  out <- rootogram(m_gam, breaks = unname(breaks))
  probs <- outer(mu, breaks, function(m, b) pnorm(b, m, sqrt(m_gam$sig2)))
  expect_equal(unname(out$.fitted), unname(diff(colSums(probs))))
  expect_identical(names(out$.fitted), as.character(breaks[-4L]))
  expect_equal(attr(out, "width"), unname(diff(breaks)))
})

test_that("rootogram works for a continuous Gaussian response", {
  skip_on_cran()
  expect_silent(rg <- rootogram(m_gam))

  skip_on_cran()
  expect_doppelganger("draw gaussian rootogram", draw(rg))
})

test_that("rootogram works for a discrete Poisson response", {
  expect_silent(rg <- rootogram(b_pois))

  # skip_on_ci() # testing without as moved to mac os x
  expect_doppelganger("draw poisson rootogram", draw(rg))
})

test_that("rootogram works for a discrete negative binomial response", {
  skip_on_cran()
  expect_silent(rg <- rootogram(m_nb))

  skip_on_cran()
  expect_doppelganger("draw neg bin rootogram", draw(rg))
  expect_doppelganger("draw neg bin sqrt rootogram", draw(rg, sqrt = TRUE))
  expect_doppelganger("draw neg bin suspended rootogram",
    draw(rg, type = "suspended"))
  expect_doppelganger("draw neg bin standing rootogram",
    draw(rg, type = "standing"))
})

test_that("rootogram fails for a a non-supported response", {
  skip_on_cran()
  expect_error(rootogram(m_tw),
    "Only <Poisson, Negative Binomial, Gaussian> models supported.",
    fixed = TRUE
  )
})
