test_that("funnel z-scores are standardized under the null (#1)", {
  set.seed(11)
  sizes <- sample(2:50, 60, replace = TRUE)
  g <- rep(paste0("s", seq_along(sizes)), times = sizes)
  fs <- funnel_score(rnorm(length(g)), g)
  expect_equal(nrow(fs), 60L)
  expect_equal(sort(fs$exposure), sort(sizes))
  expect_equal(mean(fs$z^2), 1)
  expect_lt(abs(mean(fs$z)), 0.5)
  expect_named(attr(fs, "params"), c("mu", "sigma", "phi"))
})

test_that("funnel flag rate does not depend on site size (#1)", {
  set.seed(12)
  sizes <- rep(c(3L, 60L), each = 300)
  g <- rep(paste0("s", seq_along(sizes)), times = sizes)
  fs <- funnel_score(rnorm(length(g)), g)
  flagged <- abs(fs$z) >= 2
  small <- fs$exposure == 3L
  expect_lt(abs(mean(flagged[small]) - mean(flagged[!small])), 0.05)

  # A raw-mean ranking over-represents small sites in the top tail.
  top <- order(-abs(fs$metric))[1:30]
  expect_gt(mean(small[top]), 0.9)
})

test_that("funnel z keeps the sign of a site shift (#1)", {
  set.seed(13)
  g <- rep(paste0("s", 1:30), each = 20)
  v <- rnorm(length(g))
  v[g == "s1"] <- v[g == "s1"] - 2
  v[g == "s2"] <- v[g == "s2"] + 2
  fs <- funnel_score(v, g)
  expect_lt(fs$z[fs$group == "s1"], -2)
  expect_gt(fs$z[fs$group == "s2"], 2)
})

test_that("flag_z maps thresholds and sides (#1)", {
  z <- c(-3.5, -2.5, 0, 2.5, 3.5)
  expect_equal(flag_z(z), c(-2L, -1L, 0L, 1L, 2L))
  expect_equal(flag_z(z, side = "under"), c(-2L, -1L, 0L, 0L, 0L))
  expect_equal(flag_z(z, side = "over"), c(0L, 0L, 0L, 1L, 2L))
  expect_equal(flag_z(z, thresholds = c(-4, -3, 3, 4)),
               c(-1L, 0L, 0L, 0L, 1L))
  expect_error(flag_z(z, thresholds = c(2, 3)), "4 increasing")
})
