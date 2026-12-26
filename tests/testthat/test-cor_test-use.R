context("test-cor_test-use")

test_that("complete observations are shared across just the selected variables", {
  d <- data.frame(x = 1:6, y = c(2, 1, 4, 5, 3, -20),
                  z = c(5, 2, 4, 1, 3, NA), unused = NA)
  res <- cor_test(d, vars = "x", vars2 = c("y", "z"), use = "complete.obs")
  ref <- cor.test(d$x[1:5], d$y[1:5])
  expect_equal(unname(res$cor[1]), unname(signif(ref$estimate, 2)))
  expect_equal(res$p[1], ref$p.value)
  expect_equal(unname(res$df), c(3L, 3L))
  expect_equal(cor_test(d, x, y, z, use = "na.or.complete"),
               cor_test(d[1:5, ], x, y, z))
  expect_equal(cor_test(d, x, y, z), cor_test(d, x, y, z, use = "pairwise"))
  expect_equal(unname(cor_test(d, x, y, z)$df[2]), 4L)
})

test_that("all.obs rejects missing values and everything propagates them by pair", {
  d <- data.frame(x = 1:5, y = c(2, 1, 4, 5, 3), z = c(5, 2, 4, 1, NA))
  expect_error(cor_test(d, x, z, use = "all.obs"), "missing")
  expect_equal(cor_test(d, x, y, use = "all.obs"), cor_test(d, x, y))
  expect_error(cor_test(d, x, y, use = "invalid"))
  for (method in c("pearson", "kendall", "spearman")) {
    res <- cor_test(d, x, method = method, use = "everything")
    expect_equal(is.na(unname(res$cor)), c(FALSE, TRUE))
    expect_equal(is.na(res$p), c(FALSE, TRUE))
    expect_equal(res$method[1], res$method[2])
  }
})

test_that("na.or.complete keeps groups with no complete rows", {
  d <- data.frame(x = 1:6, y = c(2, 1, 4, 5, 3, -20), z = c(5, 2, 4, 1, 3, NA))
  both <- rbind(transform(d, g = "a"), transform(d, g = "b", z = NA_real_))
  res <- both %>% group_by(g) %>% cor_test(x, y, z, use = "na.or.complete")
  expect_equal(nrow(res), 18L)
  expect_true(all(res$df[res$g == "a"] == 3L))
  expect_true(all(is.na(res$p[res$g == "b"])))
})
