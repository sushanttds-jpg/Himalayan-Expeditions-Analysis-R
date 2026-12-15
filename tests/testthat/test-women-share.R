test_that("women are counted among climbers only, by decade", {
  out <- women_share_by_decade(tiny())
  expect_equal(out$decade, c(2000, 2010))
  expect_equal(out$climbers, c(4, 3))   # the hired person is excluded
  expect_equal(out$women, c(2, 1))
  expect_equal(out$women_share, c(0.5, 1 / 3))
})

test_that("intervals contain the estimate and stay between 0 and 1", {
  out <- women_share_by_decade(tiny())
  expect_true(all(out$lower <= out$women_share & out$women_share <= out$upper))
  expect_true(all(out$lower >= 0 & out$upper <= 1))
})

test_that("the real data shows the share rising from the 1950s to the 2010s", {
  out <- women_share_by_decade(real_data())
  expect_equal(out$decade[1], 1950)
  expect_gt(out$women_share[nrow(out)], 3 * out$women_share[1])
})

test_that("wilson_ci agrees with a hand calculation", {
  ci <- wilson_ci(5, 100)   # 5 out of 100: Wilson 95% interval is about 2.2% to 11.2%
  expect_equal(round(ci$lower, 3), 0.022)
  expect_equal(round(ci$upper, 3), 0.112)
})
