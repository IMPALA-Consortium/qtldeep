test_that("hsps stops on incomplete or duplicated input", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  expect_error(hsps(data, pred %>% select(-lab), c("lab", "ae")),
               "`predictions` is missing columns: lab")
  expect_error(hsps(bind_rows(data, slice(data, 1)), pred, c("lab", "ae")),
               "duplicated")
})

test_that("predictions may only be missing where observations are missing", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  pred_with_na <- pred %>%
    mutate(lab = if_else(row_number() == 1L, NA_real_, lab))
  expect_error(hsps(data, pred_with_na, c("lab", "ae")),
               "1 observed values have no prediction")
  data_with_na <- data %>%
    mutate(lab = if_else(row_number() == 1L, NA_real_, lab))
  expect_no_error(hsps(data_with_na, pred_with_na, c("lab", "ae")))
})
