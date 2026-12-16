test_that("funnel scores match gsm.core (#2)", {
  # Strategy: simulate visit values for sites of different size, score them
  # with our funnel and with gsm.core, and check that both give the same site
  # z-scores. Done once for positive deviation scores and once for signed
  # residuals, which can be negative.

  # gsm.core is optional; skip the test when it is not installed
  skip_if_not_installed("gsm.core")
  # Fix the random numbers so the test is reproducible
  set.seed(14)

  # Draw the number of visits for each of 25 sites, between 2 and 40
  sizes <- sample(2:40, 25, replace = TRUE)
  # One row per visit, labelled with its site (site01 ... site25)
  visits <- data.frame(site = rep(sprintf("site%02d", 1:25), times = sizes))
  # Simulated values per visit
  visits <- visits %>%
    mutate(
      # Deviation scores: positive, log1p-transformed as in the package
      deviation = log1p(rexp(n())),
      # Signed residuals: negative or positive, mean close to zero
      residual = rnorm(n())
    )

  # Helper: site z-scores from gsm.core for one visit-level value
  gsm_scores <- function(x) {
    # One row per site in the input format gsm.core expects
    sites <- visits %>%
      # gsm.core needs a positive pooled mean; z-scores are shift-invariant
      mutate(value = x - min(x) + 1) %>%
      # Numerator = sum of values, Denominator = number of visits per site
      summarise(Numerator = sum(value), Denominator = n(), .by = site) %>%
      # Add the site identifier, level and the site mean (Metric)
      mutate(GroupID = site, GroupLevel = "Site",
             Metric = Numerator / Denominator)
    # gsm.core funnel z-scores for rates (messages are only logging)
    out <- suppressMessages(
      gsm.core::Analyze_NormalApprox(sites, strType = "rate")
    )
    # Return site and z-score, sorted by site like our output
    out %>%
      transmute(site = GroupID, z = Score) %>%
      arrange(site)
  }

  # Site level: our z-scores of the mean deviation score per site
  ours <- funnel_score(visits$deviation, visits$site)
  # gsm.core z-scores of the same values
  gsm <- gsm_scores(visits$deviation)
  # Both results list the same sites in the same order
  expect_equal(ours$group, gsm$site)
  # The z-scores are identical up to rounding error
  expect_equal(ours$z, gsm$z, tolerance = 1e-10)

  # Attribute-site level: our z-scores of the mean signed residual per site
  ours <- funnel_score(visits$residual, visits$site)
  # gsm.core z-scores of the same values (shifted inside the helper)
  gsm <- gsm_scores(visits$residual)
  # Both results list the same sites in the same order
  expect_equal(ours$group, gsm$site)
  # The z-scores are identical up to rounding error
  expect_equal(ours$z, gsm$z, tolerance = 1e-10)
})

test_that("funnel z-scores are standardized under the null", {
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

test_that("funnel flag rate does not depend on site size (#2)", {
  # Strategy: simulate pure noise for many small and many large sites, so
  # every flag is a false alarm. The funnel must flag small and large sites
  # equally often, whereas ranking raw site means mostly picks small sites.

  # Fix the random numbers so the test is reproducible
  set.seed(12)

  # 300 small sites with 3 visits and 300 large sites with 60 visits
  sizes <- rep(c(3L, 60L), each = 300)
  # One site label per visit
  site <- rep(paste0("s", seq_along(sizes)), times = sizes)
  # Pure noise, no true site effect: every flag is a false alarm
  scores <- funnel_score(rnorm(length(site)), site)
  # Share of flagged sites (|z| reaches the inner cut-off 2) per site size
  flag_rates <- scores %>%
    summarise(flag_rate = mean(abs(z) >= 2), .by = exposure)
  # Flag rate of the small sites
  small_rate <- flag_rates %>% filter(exposure == 3L) %>% pull(flag_rate)
  # Flag rate of the large sites
  large_rate <- flag_rates %>% filter(exposure == 60L) %>% pull(flag_rate)

  # Small and large sites are flagged at about the same rate (within 5 points)
  expect_lt(abs(small_rate - large_rate), 0.05)

  # For comparison: share of small sites among the 30 most extreme raw means
  small_share_top30 <- scores %>%
    slice_max(abs(metric), n = 30, with_ties = FALSE) %>%
    summarise(share = mean(exposure == 3L)) %>%
    pull(share)
  # Over 90% of them are small sites, which the funnel avoids
  expect_gt(small_share_top30, 0.9)
})

test_that("funnel z keeps the sign of a site shift", {
  set.seed(13)
  visits <- data.frame(site = rep(paste0("s", 1:30), each = 20)) %>%
    mutate(value = rnorm(n()) + case_when(site == "s1" ~ -2,
                                          site == "s2" ~ 2,
                                          .default = 0))
  fs <- funnel_score(visits$value, visits$site)
  s1_z <- fs %>% filter(group == "s1") %>% pull(z)
  s2_z <- fs %>% filter(group == "s2") %>% pull(z)
  expect_lt(s1_z, -2)
  expect_gt(s2_z, 2)
})

test_that("flag_z maps thresholds and sides", {
  z <- c(-3.5, -2.5, 0, 2.5, 3.5)
  expect_equal(flag_z(z), c(-2L, -1L, 0L, 1L, 2L))
  expect_equal(flag_z(z, side = "under"), c(-2L, -1L, 0L, 0L, 0L))
  expect_equal(flag_z(z, side = "over"), c(0L, 0L, 0L, 1L, 2L))
  expect_equal(flag_z(z, thresholds = c(-4, -3, 3, 4)),
               c(-1L, 0L, 0L, 0L, 1L))
  expect_error(flag_z(z, thresholds = c(2, 3)), "4 increasing")
})

test_that("funnel limits span a range when all exposures are equal", {
  params <- list(mu = 1, sigma = 2, phi = 1.5)
  lim <- funnel_limits(params, exposure = c(12, 12, 12),
                       thresholds = c(-2, 2))
  expect_equal(range(lim$exposure), c(11, 13))
  upper <- lim %>% filter(threshold == 2)
  expect_equal(upper$limit,
               1 + 2 * sqrt(1.5) * 2 / sqrt(upper$exposure))

  lim_single <- funnel_limits(params, exposure = 1, thresholds = 2)
  expect_equal(range(lim_single$exposure), c(1, 2))
})

test_that("funnel_score needs at least two values", {
  expect_error(funnel_score(1, "a"), "at least two values")
})
