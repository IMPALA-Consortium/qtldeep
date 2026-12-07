test_that("data references are looked up by name and checked", {
  sd <- make_scoring_data()
  d <- sd$data
  res <- hsps(d, sd$pred, attributes = c("lab", "ae"))
  expect_equal(res$data_ref$name, "d")
  expect_output(print(res$data_ref), "Reference to `d`")
  expect_equal(nrow(as.data.frame(res$data_ref)), nrow(d))
  expect_s3_class(plot(res, "spaghetti", flags_from = "lab"), "ggplot")

  look_up <- function(x) as.data.frame(x$data_ref)
  environment(look_up) <- globalenv()
  expect_error(look_up(res), "Could not find `d`")

  d$lab[1] <- d$lab[1] + 1
  expect_error(plot(res, "spaghetti", flags_from = "lab"),
               "changed since scoring")
  expect_s3_class(plot(res, "spaghetti", flags_from = "lab",
                       data = sd$data), "ggplot")

  unnamed <- hsps(sd$data, sd$pred, attributes = c("lab", "ae"))
  expect_null(unnamed$data_ref$name)
  expect_error(plot(unnamed, "cumcounts", attribute = "ae"),
               "pass it with `data =`")
})
