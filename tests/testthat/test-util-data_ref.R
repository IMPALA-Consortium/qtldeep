test_that("data references are looked up by name and checked", {
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  scr <- hsps(data, pred, attributes = c("lab", "ae"))
  expect_equal(scr$data_ref$name, "data")
  expect_output(print(scr$data_ref), "Reference to `data`")
  expect_equal(nrow(as.data.frame(scr$data_ref)), nrow(data))
  expect_s3_class(plot(scr, "spaghetti", flags_from = "lab"), "ggplot")

  look_up <- function(x) as.data.frame(x$data_ref)
  environment(look_up) <- globalenv()
  expect_error(look_up(scr), "Could not find `data`")

  unchanged <- data
  data <- data %>% mutate(lab = if_else(row_number() == 1L, lab + 1, lab))
  expect_error(plot(scr, "spaghetti", flags_from = "lab"),
               "changed since scoring")
  expect_s3_class(plot(scr, "spaghetti", flags_from = "lab",
                       data = unchanged), "ggplot")

  scr_unnamed <- hsps(simulated$data, pred, attributes = c("lab", "ae"))
  expect_null(scr_unnamed$data_ref$name)
  expect_output(print(scr_unnamed$data_ref), "unnamed data")
  expect_error(plot(scr_unnamed, "cumcounts", attribute = "ae"),
               "pass it with `data =`")
})

test_that("data references notice removed columns", {
  simulated <- make_scoring_data()
  data <- simulated$data
  scr <- hsps(data, simulated$pred, attributes = c("lab", "ae"))
  data <- data %>% select(-lab)
  expect_error(as.data.frame(scr$data_ref), "missing columns: lab")
})

test_that("data references with missing values notice filled-in values", {
  simulated <- make_scoring_data()
  data <- simulated$data %>%
    mutate(lab = if_else(row_number() == 1L, NA_real_, lab))
  scr <- hsps(data, simulated$pred, attributes = c("lab", "ae"))
  expect_equal(nrow(as.data.frame(scr$data_ref)), nrow(data))
  data <- data %>% mutate(lab = if_else(is.na(lab), 0, lab))
  expect_error(as.data.frame(scr$data_ref), "changed since scoring")
})
