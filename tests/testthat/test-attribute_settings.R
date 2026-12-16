make_settings_data <- function() {
  data.frame(
    lab = c(10.5, 12.1, 9.8),
    alt = c(20, 35, 28),
    n_ae = c(0, 2, 1),
    cum_ae = c(0, 2, 3),
    grade = factor(c("mild", "severe", "moderate"),
                   levels = c("mild", "moderate", "severe"), ordered = TRUE),
    dose_reduced = c(FALSE, TRUE, FALSE),
    status = factor(c("ok", "late", "missed"))
  )
}

test_that("data types set the default transformation, loss and residuals (#19)", {
  # Strategy: one attribute of every data type. Numeric types come from
  # `types`, categorical types from the column; each type gets its default
  # transformation, loss and scoring method, and nothing is overridden.

  # One attribute of every data type
  data <- make_settings_data()
  # Types of the numeric attributes; lab stays continuous
  types <- c(alt = "skewed", n_ae = "count", cum_ae = "cumulative_count")
  # Resolved settings
  settings <- attribute_settings(data, names(data), types = types)

  # Data type of every attribute
  expect_equal(settings %>% pull(type),
               c("continuous", "skewed", "count", "cumulative_count",
                 "ordinal", "binary", "nominal"))
  # Skewed values are log-transformed, the others keep their scale
  expect_equal(settings %>% pull(transform),
               c("none", "log", "none", "none", "rank", "indicator",
                 "indicator"))
  # Counts per visit use the Poisson loss, categories cross-entropy
  expect_equal(settings %>% pull(loss),
               c("huber", "huber", "poisson", "huber", "huber", "bce",
                 "cross_entropy"))
  # Counts per visit use Poisson residuals
  expect_equal(settings %>% pull(residuals),
               c("sd", "sd", "poisson", "sd", "sd", "brier", "brier"))
  # Nothing is overridden
  expect_true(all(settings %>% pull(overridden) == ""))
})

test_that("every setting can be overridden per attribute (#19)", {
  # Strategy: override the transformation, loss and scoring method of the
  # count per visit, the scoring method of the binary attribute and the
  # loss of all numeric and ordinal attributes at once. The overrides
  # replace the defaults and are listed in `overridden`.

  # One attribute of every data type
  data <- make_settings_data()
  types <- c(alt = "skewed", n_ae = "count", cum_ae = "cumulative_count")
  # n_ae on the square-root scale with Huber loss and standardized residuals
  settings <- attribute_settings(
    data, names(data), types = types,
    transform = c(n_ae = "sqrt"),
    residuals = c(n_ae = "sd", dose_reduced = "pearson"),
    loss = c(n_ae = "huber")
  )
  # Settings of n_ae
  n_ae <- settings %>%
    filter(attribute == "n_ae")
  # All three are replaced
  expect_equal(n_ae %>% pull(transform), "sqrt")
  expect_equal(n_ae %>% pull(loss), "huber")
  expect_equal(n_ae %>% pull(residuals), "sd")
  # and listed as overridden
  expect_equal(n_ae %>% pull(overridden), "transform, loss, residuals")
  # dose_reduced is scored with Pearson residuals
  dose_residuals <- settings %>%
    filter(attribute == "dose_reduced") %>%
    pull(residuals)
  expect_equal(dose_residuals, "pearson")

  # One loss for all numeric and ordinal attributes
  settings_mse <- attribute_settings(data, names(data), types = types,
                                     loss = "mse")
  # Numeric and ordinal attributes use squared error, categories keep theirs
  expect_equal(settings_mse %>% pull(loss),
               c("mse", "mse", "mse", "mse", "mse", "bce", "cross_entropy"))
})

test_that("settings that do not suit an attribute are rejected (#19)", {
  # Strategy: combinations that cannot work together must stop with an
  # error naming the attribute.

  # One attribute of every data type
  data <- make_settings_data()
  types <- c(alt = "skewed", n_ae = "count")

  # Poisson loss and residuals of counts need counts on their own scale
  expect_error(attribute_settings(data, names(data), types = types,
                                  transform = c(n_ae = "sqrt")),
               "n_ae: Poisson loss and residuals need transform none")
  # Categorical attributes cannot be transformed
  expect_error(attribute_settings(data, names(data),
                                  transform = c(status = "log")),
               "status: transform log for a nominal attribute")
  # Binary attributes are trained with the binary cross-entropy only
  expect_error(attribute_settings(data, names(data),
                                  loss = c(dose_reduced = "mse")),
               "dose_reduced: loss mse for a binary attribute")
  # Pearson residuals are for binary attributes
  expect_error(attribute_settings(data, names(data),
                                  residuals = c(lab = "pearson")),
               "lab: residuals pearson for a continuous attribute")
  # Numeric codes cannot be declared categorical
  expect_error(attribute_settings(data, names(data),
                                  types = c(n_ae = "nominal")),
               "convert numeric codes to a factor")
  # A factor with three levels is not binary
  expect_error(attribute_settings(data, names(data),
                                  types = c(status = "binary")),
               "binary given, nominal found")
})

test_that("an ordered factor typed nominal is treated as unordered", {
  data <- make_settings_data()
  settings <- attribute_settings(data, "grade", types = c(grade = "nominal"))
  expect_equal(settings %>% pull(type), "nominal")
  expect_equal(attribute_settings(data, "grade",
                                  types = c(grade = "ordinal"))$type,
               "ordinal")
})

test_that("settings vectors are checked", {
  data <- make_settings_data()
  expect_error(attribute_settings(data, "lab", types = "skewed"),
               "named by attribute")
  expect_error(attribute_settings(data, "lab", types = c(lab = "weird")),
               "Unsupported values in `types`: weird")
  expect_error(attribute_settings(data, "lab", transform = c(lab = "exp")),
               "Unsupported values in `transform`: exp")
  expect_error(attribute_settings(data, "lab", residuals = c(alt = "sd")),
               "not modelled: alt")
  expect_error(attribute_settings(data, "lab", loss = c("mse", "huber")),
               "one loss or a vector named")
  expect_error(attribute_settings(data, "lab", loss = c(alt = "mse")),
               "unknown attributes: alt")
  expect_error(attribute_settings(data, "lab", loss = "zip"),
               "Unsupported losses: zip")
  expect_output(print_settings(attribute_settings(data, "lab")), "lab")
})
