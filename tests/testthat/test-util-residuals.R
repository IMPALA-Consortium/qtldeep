test_that("hsps stops on incomplete or duplicated input", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  expect_error(hsps(data, pred %>% select(-lab), c("lab", "ae")),
               "`predictions` is missing columns: lab")
  expect_error(hsps(bind_rows(data, slice(data, 1)), pred, c("lab", "ae")),
               "duplicated")
  data_with_na <- data %>%
    mutate(lab = if_else(row_number() == 1L, NA_real_, lab))
  expect_error(hsps(data_with_na, pred, c("lab", "ae")),
               "complete observations")
})
