# Test overview() & methods

test_that("overview works for a GAM", {
  expect_silent(ovr <- overview(m_gam))
  expect_s3_class(ovr, "tbl_df")
  expect_s3_class(ovr, "overview")
})

test_that("overview works for a GAMM", {
  expect_silent(ovr <- overview(m_gamm))
  expect_s3_class(ovr, "tbl_df")
  expect_s3_class(ovr, "overview")
})

test_that("overview works for a BAM", {
  expect_silent(ovr <- overview(m_bam))
  expect_s3_class(ovr, "tbl_df")
  expect_s3_class(ovr, "overview")
})

test_that("print() output is as expected for GAM", {
  expect_snapshot({
    print(overview(m_gam))
  })
  expect_snapshot({
    print(overview(m_gam, stars = TRUE))
  })
})

test_that("print() output is as expected for GAMM", {
  expect_snapshot({
    print(overview(m_gamm))
  })
  expect_snapshot({
    print(overview(m_gamm, stars = TRUE))
  })
})

test_that("print() output is as expected for BAM", {
  expect_snapshot({
    print(overview(m_bam))
  })
  expect_snapshot({
    print(overview(m_bam, stars = TRUE))
  })
})

test_that("overview matches the retained terms when random-effect tests are off", {
  for (m in list(rm1, random_effect_fixture(), random_effect_fixture(bam = TRUE))) {
    all_terms <- overview(m, parametric = FALSE)
    retained <- overview(m, random_effects = FALSE, parametric = FALSE)
    expected <- summary(m, re.test = FALSE)$s.table
    expect_identical(retained$term, rownames(expected))
    expect_equal(retained$edf, unname(expected[, 1L]))
    ids <- match(retained$term, all_terms$term)
    expect_equal(retained$type, all_terms$type[ids])
    expect_equal(retained$k, all_terms$k[ids])
    expect_lt(nrow(retained), nrow(all_terms))
  }
})
