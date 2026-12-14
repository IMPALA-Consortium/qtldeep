test_that("the batch size and epochs follow the size of the training data within their limits (#23)", {
  # Strategy: derive the settings of an LSTM for 40, 480, 6,000 and 100,000
  # participants and of a feed-forward model for 3,000 visits. The batch
  # size is n / 30 rounded, within 8 to 128 participants or 32 to 512
  # visits; the epochs give about 3,000 updates, within 20 to 300.

  # 40 participants: 40 / 30 rounds to 1, raised to the lower limit 8
  small <- derive_model_settings(lstm(validation = 0), n_units = 40)
  expect_equal(small$batch_size, 8L)
  # 5 batches per epoch would need 600 epochs; capped at 300
  expect_equal(small$epochs, 300L)

  # 480 participants: batches of 16, 30 batches per epoch, 100 epochs
  medium <- derive_model_settings(lstm(validation = 0), n_units = 480)
  expect_equal(medium$batch_size, 16L)
  expect_equal(medium$epochs, 100L)

  # 6,000 participants: 200 is capped at 128, giving 47 batches per epoch
  large <- derive_model_settings(lstm(validation = 0), n_units = 6000)
  expect_equal(large$batch_size, 128L)
  # 3,000 / 47 rounds up to 64 epochs
  expect_equal(large$epochs, 64L)

  # 100,000 participants: 782 batches per epoch would need 4 epochs
  very_large <- derive_model_settings(lstm(validation = 0),
                                      n_units = 100000)
  # raised to the lower limit of 20 epochs
  expect_equal(very_large$epochs, 20L)

  # 3,000 visits of a feed-forward model: batches of 100, 100 epochs
  visits <- derive_model_settings(feedforward(validation = 0),
                                  n_units = 3000)
  expect_equal(visits$batch_size, 100L)
  expect_equal(visits$epochs, 100L)
  # Both settings are recorded as derived
  expect_equal(attr(visits, "derived"), c("batch_size", "epochs"))
})

test_that("batch size and epochs set by the user are kept (#23)", {
  # Strategy: derive the settings for 480 participants once with both
  # settings given and once with only the epochs given. Given values must
  # stay as they are and only the missing batch size may be derived.

  # Both settings given
  given <- derive_model_settings(
    lstm(epochs = 7L, batch_size = 5L, validation = 0), n_units = 480
  )
  # are kept
  expect_equal(given$epochs, 7L)
  expect_equal(given$batch_size, 5L)
  # and nothing is derived
  expect_length(attr(given, "derived"), 0L)

  # Only the epochs given
  epochs_given <- derive_model_settings(lstm(epochs = 7L, validation = 0),
                                        n_units = 480)
  # are kept
  expect_equal(epochs_given$epochs, 7L)
  # the batch size is derived: 480 / 30 = 16
  expect_equal(epochs_given$batch_size, 16L)
  expect_equal(attr(epochs_given, "derived"), "batch_size")
})

test_that("the validation share follows the number of participants within its limits (#25)", {
  # Strategy: derive the share of held-out participants for 30, 100, 480 and
  # 5,000 participants. It holds out 10% of the participants, at least 20
  # and at most 200, and none below 40 participants.

  # 30 participants: too few, no one is held out
  few <- derive_model_settings(lstm(), n_units = 30)
  expect_equal(few$validation, 0)
  # 100 participants: 10 raised to the lower limit 20, a share of 0.2
  hundred <- derive_model_settings(lstm(), n_units = 100)
  expect_equal(hundred$validation, 0.2)
  # 480 participants: 48 participants, a share of 0.1
  medium <- derive_model_settings(lstm(), n_units = 480)
  expect_equal(medium$validation, 0.1)
  # 5,000 participants: 500 capped at 200, a share of 0.04
  large <- derive_model_settings(lstm(), n_units = 5000)
  expect_equal(large$validation, 0.04)
  # A feed-forward model counts participants, not visits: 480 participants
  visits <- derive_model_settings(feedforward(), n_units = 2880,
                                  n_participants = 480)
  expect_equal(visits$validation, 0.1)
})

test_that("training settings must be NULL or positive whole numbers", {
  expect_error(lstm(epochs = 0), "`epochs` must be NULL")
  expect_error(lstm(epochs = 2.5), "`epochs` must be NULL")
  expect_error(feedforward(batch_size = "32"), "`batch_size` must be NULL")
  expect_error(feedforward(batch_size = c(8, 16)), "`batch_size` must be NULL")
  expect_output(print(lstm()), "epochs: NULL")
})

test_that("regularization settings are checked", {
  expect_error(lstm(weight_decay = -1), "`weight_decay` must be")
  expect_error(lstm(validation = 1), "`validation` must be NULL")
  expect_error(feedforward(patience = 0), "`patience` must be")
  expect_error(feedforward(refit = "yes"), "`refit` must be TRUE or FALSE")
  expect_error(lstm(tolerance = 1), "`tolerance` must be a number")
})
