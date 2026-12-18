# Extracted from test-util-prep.R:453

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "qtldeep", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
make_prep_data <- function() {
  data.frame(
    site_id = "site01",
    subject_id = c("A", "A", "A", "B", "B"),
    visit = c(1, 2, 3, 1, 2),
    day = c(0, 3, 5, 0, 5),
    lab = c(10, NA, 14, 12, 16),
    alt = c(20, 30, 25, 40, 35)
  )
}
make_covariate_data <- function() {
  set.seed(31)
  participants <- data.frame(site_number = rep(1:12, each = 5)) %>%
    mutate(
      site_id = sprintf("site%02d", site_number),
      subject_id = sprintf("p%03d", row_number()),
      country = case_when(site_number <= 4 ~ "DE",
                          site_number <= 8 ~ "FR",
                          TRUE ~ "NL"),
      age = 30 + row_number()
    ) %>%
    select(-site_number)
  participants %>%
    cross_join(data.frame(visit = 1:2)) %>%
    mutate(day = (visit - 1) * 7, lab = rnorm(n(), 100, 10))
}

# test -------------------------------------------------------------------------
data <- make_covariate_data() %>%
    mutate(over_50 = age > 50,
           size = factor(if_else(age > 60, "large", "small"),
                         levels = c("small", "large"), ordered = TRUE))
prep <- prep_fit(data, keys, "day", "lab",
                   covariates = c("country", "age", "over_50", "size"))
expect_equal(prep$covariate_types,
               c(country = "nominal", age = "continuous",
                 over_50 = "binary", size = "ordinal"))
expect_output(print(prep), paste0("covariates: country \\(nominal, 3 ",
                                    "levels\\), age \\(continuous\\)"))
prepared <- prep_apply(prep, data)
expect_equal(dim(prepared$covariates), c(60L, 6L))
expect_equal(nrow(prepared$rows_covariates), nrow(data))
ages <- 30 + 1:60
expect_equal(unname(prepared$covariates[, "age"]),
               (ages - mean(ages)) / sd(ages))
