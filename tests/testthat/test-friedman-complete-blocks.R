context("Friedman complete blocks")

test_that("the test and Kendall W count the same complete blocks", {
  d <- data.frame(site = rep(1:4, each = 3), visit = rep(1:3, 4), y = rep(1:3, 4))
  d$y[d$site == 4] <- NA
  fit <- friedman_test(d, y ~ visit | site)
  effect <- friedman_effsize(d, y ~ visit | site)
  expect_equal(fit$n, 3)
  expect_equal(unname(fit$statistic), 6)
  expect_equal(effect$n, 3)
  expect_equal(unname(effect$effsize), 1)

  # With na.pass, stats::friedman.test drops the whole incomplete site.
  d$y[11:12] <- 2:3
  fit <- friedman_test(d, y ~ visit | site, na.action = na.pass)
  effect <- friedman_effsize(d, y ~ visit | site, na.action = na.pass)
  expect_equal(fit$n, 3)
  expect_equal(effect$n, 3)
  expect_equal(unname(effect$effsize), 1)
})

test_that("Friedman sample counts follow the model subset", {
  d <- data.frame(site = rep(1:4, each = 3), visit = rep(1:3, 4), y = rep(1:3, 4))
  fit <- friedman_test(d, y ~ visit | site, subset = 1:9)
  expect_equal(fit$n, 3)
})

test_that("Friedman formulas keep transformations and design checks", {
  d <- data.frame(site = rep(1:4, each = 3), visit = rep(1:3, 4), y = rep(1:3, 4))
  fit <- friedman_test(d, log(y) ~ visit | site)
  expect_equal(unname(fit$statistic), 8)
  expect_error(friedman_test(d, y ~ visit + site), "formula")
  expect_error(friedman_test(d[-1, ], y ~ visit | site), "complete block")
})

test_that("Kendall W resamples only the blocks used by the test", {
  d <- data.frame(site = rep(1:6, each = 3), visit = rep(1:3, 6),
                  y = c(1, 2, 3, 1, 3, 2, 2, 3, 1, 1, 2, 3, 2, 1, 3, NA, NA, NA))
  fit <- function(data) {
    set.seed(42)
    friedman_effsize(data, y ~ visit | site, ci = TRUE, nboot = 100)
  }
  expected <- fit(na.omit(d))
  actual <- fit(d)
  expect_equal(actual$effsize, expected$effsize)
  expect_equal(actual$conf.low, expected$conf.low)
  expect_equal(actual$conf.high, expected$conf.high)
})
