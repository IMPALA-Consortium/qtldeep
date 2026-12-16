test_that("settings objects share one class family and print their settings (#21)", {
  # Strategy: create the settings of both models and both scoring methods.
  # Model settings must inherit from settings_model, scoring settings from
  # settings_scoring, all from settings, and print() must show the settings
  # type and each setting.

  # Model settings
  lstm_settings <- lstm(epochs = 3L)
  feedforward_settings <- feedforward()
  # Scoring settings
  funnel_settings <- funnel(exposure = "patients")
  quantile_settings <- quantile_threshold(q = 0.9)

  # Both models are model settings
  expect_s3_class(lstm_settings,
                  c("settings_lstm", "settings_model", "settings"),
                  exact = TRUE)
  expect_s3_class(feedforward_settings,
                  c("settings_feedforward", "settings_model", "settings"),
                  exact = TRUE)
  # Both scoring methods are scoring settings
  expect_s3_class(funnel_settings,
                  c("settings_funnel", "settings_scoring", "settings"),
                  exact = TRUE)
  expect_s3_class(quantile_settings,
                  c("settings_quantile_threshold", "settings_scoring",
                    "settings"),
                  exact = TRUE)
  # print() names the settings type and shows each setting
  expect_output(print(lstm_settings), "lstm settings")
  expect_output(print(lstm_settings), "epochs: 3")
  expect_output(print(funnel_settings), "funnel settings")
  expect_output(print(funnel_settings), "exposure: patients")
  expect_output(print(quantile_settings), "quantile_threshold settings")
})

test_that("objects that are not settings of the right family are rejected (#21)", {
  # Strategy: pass model settings where scoring settings are expected and
  # the other way round. Both must stop with a message naming the settings
  # functions to use.

  # Simulated study: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred

  # Model settings as scoring method
  expect_error(hsps(data, pred, c("lab", "ae"), method = lstm()),
               "funnel\\(\\) or quantile_threshold\\(\\)")
  # Scoring settings as model
  expect_error(autoencoder(data, time = "day", attributes = c("lab", "ae"),
                           model = funnel()),
               "lstm\\(\\) or feedforward\\(\\)")
})
