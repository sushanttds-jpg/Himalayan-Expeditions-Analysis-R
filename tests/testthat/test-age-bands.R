test_that("age bands count only climbers on 8,000 m peaks with a known age", {
  out <- summit_by_age_band(tiny())
  # Excluded: the hired person, the climber on a lower peak, the climber with no age.
  expect_equal(sum(out$climbers), 5)
})

test_that("each band has the right counts", {
  out <- summit_by_age_band(tiny())
  band <- function(b) out[out$age_band == b, ]
  expect_equal(band("20-29")$climbers, 2)   # ages 25 and 28
  expect_equal(band("20-29")$summits, 1)
  expect_equal(band("30-39")$climbers, 1)   # age 35
  expect_equal(band("60+")$climbers, 2)     # ages 62 and 65
  expect_equal(band("60+")$deaths, 1)
  expect_equal(band("60+")$summit_rate, 0)
})

test_that("rates match the counts and sit inside their intervals", {
  out <- summit_by_age_band(tiny())
  expect_equal(out$summit_rate, out$summits / out$climbers)
  populated <- out[out$climbers > 0, ]
  expect_true(all(populated$lower <= populated$summit_rate & populated$summit_rate <= populated$upper))
})

test_that("the real data has six bands and a falling summit rate after 50", {
  d <- real_data()
  out <- summit_by_age_band(d)
  expect_equal(nrow(out), 6)
  expect_true(out$summit_rate[out$age_band == "60+"] < out$summit_rate[out$age_band == "30-39"])
})
