test_that("score() supports funnel and ecdf scoring with averaged runs", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 10L, subjects_per_site = 6L, n_visits = 4L,
                        anomaly = "under", seed = 4)
  m <- autoencoder(sim$data, time = "day", attributes = sim$attributes$name,
                   n_runs = 2L, seed = 1,
                   model = lstm(epochs = 2L, latent_dim = 4L,
                                hidden_dim = 8L),
                   verbose = FALSE)
  scr_funnel <- score(m, sim$data,
                      directions = c(rep("two-sided", 4), "under", "under"))
  scr_ecdf <- score(m, sim$data, method = quantile_threshold(q = 0.9))
  expect_s3_class(scr_ecdf, "hsps_ecdf")
  expect_equal(nrow(scr_ecdf$site_scores), 10L)
  expect_equal(nrow(scr_funnel$site_funnel), 10L)
  expect_equal(nrow(scr_funnel$attribute_scores), 10L * 6L)
  # Averaged reconstructions keep scores on the deviation scale, not ranks.
  vs <- as.data.frame(scr_funnel)
  expect_false(all(vs$score <= 1 & vs$score >= 0))
  under_flags <- scr_funnel$attribute_scores %>%
    filter(direction == "under") %>%
    pull(flag)
  expect_true(all(under_flags <= 0L))
  expect_s3_class(plot(scr_funnel), "ggplot")
  expect_length(m$models, 2L)
  # predict() reproduces the reconstructions behind the stored residuals.
  pr <- predict(m, newdata = sim$data)
  observed <- sim$data %>%
    select(patient_id = subject_id, visit, observed = count1)
  predicted <- pr %>%
    select(patient_id = subject_id, visit, predicted = count1)
  check <- scr_funnel$residuals %>%
    left_join(observed, by = c("patient_id", "visit")) %>%
    left_join(predicted, by = c("patient_id", "visit"))
  expect_equal(check$resid_count1,
               (check$observed - check$predicted) /
                 scr_funnel$params$scale[["count1"]],
               tolerance = 1e-4)
  first_site_id <- scr_funnel$site_funnel %>% slice(1) %>% pull(site_id)
  dd <- inspect(scr_funnel, site_id = first_site_id)
  expect_s3_class(dd, "hsps_funnel_inspection")
  cc <- plot(scr_funnel, "cumcounts", attribute = "count1", data = sim$data,
             predictions = pr)
  right <- if (inherits(cc, "patchwork")) cc[[2]] else cc$sites
  lt <- ggplot2::ggplot_build(right)$plot$scales$get_scales("linetype")
  expect_true("Site expected" %in% lt$get_labels())
  expect_equal(nrow(scr_funnel$patient_attribute_scores),
               length(unique(sim$data$subject_id)) * 6L)
  expect_error(autoencoder(sim$data, attributes = sim$attributes$name),
               "`time` is required")
  expect_error(autoencoder(sim$data, time = "day", model = "lstm_ae"),
               "lstm\\(\\) or feedforward\\(\\)")
  expect_error(lstm(loss = "zip"), "Unsupported losses")
  expect_error(feedforward(huber_delta = 0), "single positive number")
  expect_output(print(lstm(epochs = 3L)), "epochs: 3")
  expect_output(print(lstm()), "aux_outcome: NULL")
})

test_that("feed-forward autoencoder fits, reports runs and predicts", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 4L, subjects_per_site = 5L, n_visits = 3L,
                        seed = 5)
  trial <- sim$data
  capture.output(expect_warning(expect_message(
    m_ae <- autoencoder(trial, time = "day",
                        attributes = sim$attributes$name,
                        model = feedforward(epochs = 2L), n_runs = 2L,
                        seed = 1, verbose = TRUE),
    "ensemble run 1/2"
  ), "bin1 = TRUE"))
  predicted <- predict(m_ae, newdata = trial)
  expect_equal(nrow(predicted), nrow(trial))
  expect_warning(
    m_default <- autoencoder(trial, time = "day",
                             model = feedforward(epochs = 1L),
                             verbose = FALSE),
    "bin1 = TRUE"
  )
  expect_equal(m_default$attributes, sim$attributes$name)
})

test_that("predict() rejects new data the model cannot handle", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  sim <- simulate_trial(n_sites = 4L, subjects_per_site = 5L, n_visits = 3L,
                        seed = 6)
  trial <- sim$data
  expect_warning(
    m <- autoencoder(trial, time = "day", attributes = sim$attributes$name,
                     model = lstm(epochs = 2L, latent_dim = 2L,
                                  hidden_dim = 4L),
                     seed = 1, verbose = FALSE),
    "bin1 = TRUE"
  )
  first_attribute <- sim$attributes$name[1]
  expect_error(predict(m, newdata = select(trial, -all_of(first_attribute))),
               "missing columns")
  first_subject_id <- trial %>% slice(1) %>% pull(subject_id)
  extra_visit <- trial %>%
    filter(subject_id == first_subject_id) %>%
    slice_max(visit, n = 1) %>%
    mutate(visit = visit + 1L, day = day + 14L)
  expect_error(predict(m, newdata = bind_rows(trial, extra_visit)),
               "more visits")
})

test_that("autoencoder validator requires a data reference and model settings", {
  model <- list(model = lstm(), models = list(), n_runs = 1L, prep = list(),
                attributes = "x", keys = c(), time = "day", data_ref = list())
  expect_error(validate_qtldeep_autoencoder(model), "hsps_dataref")
  model$data_ref <- structure(list(), class = "hsps_dataref")
  model$model <- funnel()
  expect_error(validate_qtldeep_autoencoder(model), "model settings")
})

test_that("the models receive which values were observed and when visits took place (#8)", {
  # Strategy: fit both models on data with two attributes. The LSTM input
  # must have 2 * 2 + 2 = 6 columns (values, observed indicators, days since
  # the first and the previous visit), the feed-forward input 2 * 2 + 1 = 5
  # (values, observed indicators, days since the first visit). Both output
  # the 2 attributes.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  data <- simulated$data
  # Fit an LSTM autoencoder for one epoch
  m_lstm <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                        model = lstm(epochs = 1L), verbose = FALSE)
  # Fit a feed-forward autoencoder for one epoch
  m_ae <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                      model = feedforward(epochs = 1L), verbose = FALSE)

  # LSTM network
  lstm_network <- m_lstm$models[[1]]$model
  # The LSTM reads 6 input columns
  expect_equal(lstm_network$encoder$input_size, 6L)
  # and outputs 2 attributes
  expect_equal(lstm_network$output$weight$shape[1], 2L)
  # Feed-forward network
  ae_network <- m_ae$models[[1]]$model
  # Its first layer reads 5 input columns
  expect_equal(ae_network$encoder[[1]]$weight$shape[2], 5L)
  # Predictions hold the 2 attributes
  expect_named(predict(m_ae, data), c("site_id", "subject_id", "visit",
                                      "day", "lab", "ae"))
})

test_that("a fitted autoencoder keeps the settings object of its model (#21)", {
  # Strategy: fit a feed-forward autoencoder with given settings. The model
  # must hold these settings, and print() must name the model type and its
  # Huber threshold from them.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # Feed-forward settings with a Huber threshold of 2
  model_settings <- feedforward(epochs = 1L, batch_size = 32L,
                                validation = 0, huber_delta = 2)
  # Fit
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = model_settings, verbose = FALSE)

  # The model keeps its settings unchanged
  expect_identical(m$model, model_settings)
  # print() shows the model type and Huber threshold from the settings
  expect_output(print(m), "model: feedforward \\| runs: 1 \\| Huber delta: 2")
})

test_that("a fitted model keeps the derived training settings and prints them as derived (#23)", {
  # Strategy: fit a feed-forward autoencoder with one epoch and no batch
  # size on fewer than 960 visits. n / 30 is then below 32, so the derived
  # batch size is the lower limit 32. The model must keep it, mark it as
  # derived and print it as derived; the given epochs stay as given.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # Fewer than 960 visits
  expect_lt(nrow(data), 960L)
  # Fit with one epoch, batch size derived
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = feedforward(epochs = 1L, validation = 0),
                   verbose = FALSE)

  # The derived batch size is the lower limit
  expect_equal(m$model$batch_size, 32L)
  # The given epochs are kept
  expect_equal(m$model$epochs, 1L)
  # Only the batch size is marked as derived
  expect_equal(attr(m$model, "derived"), "batch_size")
  # print() of the model shows the training settings
  expect_output(print(m), "training: epochs 1 \\| batch size 32 \\(derived\\)")
  # print() of the settings marks the derived value
  expect_output(print(m$model), "batch_size: 32 \\(derived\\)")

  # An LSTM counts participants and reports the derived values
  expect_message(
    autoencoder(data, time = "day", attributes = c("lab", "ae"),
                model = lstm(epochs = 1L), verbose = TRUE),
    "Derived from [0-9]+ participants: batch_size [0-9]+"
  )
})

test_that("a fitted model records the best epoch and is refit on all participants unless refit is turned off (#25)", {
  # Strategy: fit a feed-forward autoencoder with at most 30 epochs and a
  # patience of 2 on a trial with enough participants to hold some out.
  # The best epoch must be the earliest whose loss on the held-out
  # participants is within the default tolerance of 3% of the lowest;
  # refit, the model is trained again for exactly that many epochs, and
  # without refit it keeps the early-stopped training.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # Fit with refit (default) and without
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = feedforward(epochs = 30L, patience = 2L),
                   seed = 1, verbose = FALSE)
  m_no_refit <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                            model = feedforward(epochs = 30L, patience = 2L,
                                                refit = FALSE),
                            seed = 1, verbose = FALSE)

  # Training record of the refit model
  training <- m$models[[1]]$training
  # Some participants of the trial were held out
  expect_gt(length(training$holdout), 0L)
  expect_true(all(training$holdout %in% data$subject_id))
  # The best epoch is the earliest within 3% of the lowest held-out loss
  lowest <- min(training$validation_loss)
  close_to_lowest <- training$validation_loss <= lowest + 0.03 * abs(lowest)
  expect_equal(training$best_epoch, which(close_to_lowest)[1])
  # Training stopped at or before the upper limit of 30 epochs
  expect_lte(training$last_epoch, 30L)
  # The model was trained again for the best number of epochs
  expect_true(training$refit)
  expect_length(m$models[[1]]$history, training$best_epoch)
  # print() shows the held-out participants, the best epoch and the refit
  expect_output(print(m), "held out [0-9]+ participants \\| best epoch [0-9]+ of max 30 \\| refit")

  # Without refit, the model keeps its early-stopped training
  training_no_refit <- m_no_refit$models[[1]]$training
  expect_false(training_no_refit$refit)
  expect_length(m_no_refit$models[[1]]$history, training_no_refit$last_epoch)
})

test_that("the training plot shows the loss on held-out participants and marks the best epoch (#25)", {
  # Strategy: fit a feed-forward autoencoder with early stopping and plot
  # it. The plot must draw a training and a held-out loss curve and a
  # vertical line at the best epoch.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # Fit with early stopping
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = feedforward(epochs = 10L, patience = 2L),
                   seed = 1, verbose = FALSE)
  # Plot the training progress
  p <- plot(m)

  # Line layer: one curve per set of participants
  curves <- ggplot2::layer_data(p, 1L) %>%
    distinct(group) %>%
    nrow()
  expect_equal(curves, 2L)
  # Vertical line at the best epoch
  best_line <- ggplot2::layer_data(p, 2L) %>%
    pull(xintercept)
  expect_equal(best_line, m$models[[1]]$training$best_epoch)
})

test_that("without held-out participants the plot shows the training loss only", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  data <- make_scoring_data()$data
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = feedforward(epochs = 2L, validation = 0),
                   n_runs = 2L, seed = 1, verbose = FALSE)
  expect_output(print(m), "no early stopping")
  expect_message(p <- plot(m), "No participants were held out")
  expect_s3_class(p$facet, "FacetWrap")
})

test_that("numeric attributes use the Huber loss by default and users can choose squared error per attribute (#15)", {
  # Strategy: fit once with defaults and once with squared error for lab
  # only. The default model uses Huber for both attributes; the override
  # changes lab only, and print() shows the losses.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  simulated <- make_scoring_data()
  data <- simulated$data
  # Fit with the default loss
  m_default <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                           model = feedforward(epochs = 1L), verbose = FALSE)
  # Fit with squared error for lab only
  m_override <- autoencoder(data, time = "day",
                            attributes = c("lab", "ae"),
                            model = feedforward(epochs = 1L,
                                                loss = c(lab = "mse")),
                            verbose = FALSE)

  # Losses of the default model
  default_losses <- m_default$models[[1]]$loss_map
  # Both attributes use Huber
  expect_equal(default_losses, c(lab = "huber", ae = "huber"))
  # Losses of the model with the override
  override_losses <- m_override$models[[1]]$loss_map
  # Only lab uses squared error
  expect_equal(override_losses, c(lab = "mse", ae = "huber"))
  # print() shows the Huber threshold and squared error as an override
  expect_output(print(m_override), "Huber delta: 1")
  expect_output(print(m_override), "lab continuous +none +mse +sd +loss")
})

test_that("predictions are returned for every visit, including visits with missing values (#8)", {
  # Strategy: remove about 10% of all values of a simulated study, fit the
  # LSTM autoencoder and score it. Every visit must get predictions, also
  # for the missing values; their residuals must be missing, and every
  # visit with an observed value must be scored.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study with six attributes
  sim <- simulate_trial(n_sites = 6L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 8)
  # Fix the random numbers so the test is reproducible
  set.seed(8)
  # Remove about 10% of the values of every attribute
  trial <- sim$data %>%
    mutate(across(all_of(sim$attributes$name),
                  ~ if_else(runif(n()) < 0.1, NA_real_, as.numeric(.x))))
  # Visit with a missing first continuous attribute
  missing_visit <- trial %>%
    filter(is.na(cont1)) %>%
    slice(1)
  # Fit the LSTM autoencoder
  m <- autoencoder(trial, time = "day", attributes = sim$attributes$name,
                   model = lstm(epochs = 2L, latent_dim = 4L, hidden_dim = 8L),
                   seed = 1, verbose = FALSE)

  # Predictions for all visits
  predicted <- predict(m, trial)
  # One prediction row per visit
  expect_equal(nrow(predicted), nrow(trial))
  # Prediction of cont1 at the visit where it is missing
  missing_cont1_prediction <- predicted %>%
    semi_join(missing_visit, by = c("subject_id", "visit")) %>%
    pull(cont1)
  # The model predicts a value there
  expect_true(is.finite(missing_cont1_prediction))

  # Score the predictions
  scr <- score(m)
  # Visit deviation scores
  visit_scores <- as.data.frame(scr)
  # Residual of cont1 at that visit
  missing_cont1_residual <- visit_scores %>%
    semi_join(rename(missing_visit, patient_id = subject_id),
              by = c("patient_id", "visit")) %>%
    pull(resid_cont1)
  # The missing value has no residual
  expect_true(is.na(missing_cont1_residual))
  # Every visit has a score
  expect_false(anyNA(visit_scores %>% pull(score)))
})

test_that("a fitted model keeps its attribute settings and score() reuses them (#19)", {
  # Strategy: fit models on simulated counts per visit. Typed as counts,
  # they are trained with the Poisson loss, predicted as expected counts
  # and scored with Poisson residuals without naming any setting again.
  # Overrides at fitting are kept as well, and score() can override the
  # scoring method.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study with counts per visit (count1)
  sim <- simulate_trial(n_sites = 6L, subjects_per_site = 5L, n_visits = 4L,
                        counts = "per_visit", seed = 3)
  trial <- sim$data
  # Data types of the simulated attributes, usable as `types`
  types <- setNames(sim$attributes$type, sim$attributes$name)
  # count1 is a count per visit
  expect_equal(types[["count1"]], "count")
  # Fit with the defaults of the data types; bin1 is TRUE for few
  # participants of this small study, which gives a warning
  expect_warning(
    m <- autoencoder(trial, time = "day", attributes = sim$attributes$name,
                     types = types,
                     model = lstm(epochs = 2L, latent_dim = 4L,
                                  hidden_dim = 8L),
                     seed = 1, verbose = FALSE),
    "bin1 = TRUE"
  )

  # count1 is trained with the Poisson loss
  count_loss <- m$models[[1]]$loss_map[["count1"]]
  expect_equal(count_loss, "poisson")
  # Its predictions are expected counts, never negative
  predicted_counts <- predict(m, trial) %>%
    pull(count1)
  expect_true(all(predicted_counts > 0))
  # score() uses the model's scoring method for count1
  scr <- score(m)
  count_residuals <- scr$params$settings %>%
    filter(attribute == "count1") %>%
    pull(residuals)
  expect_equal(count_residuals, "poisson")
  # score() can use another scoring method instead
  scr_deviance <- score(m, residuals = c(count1 = "deviance"))
  deviance_setting <- scr_deviance$params$settings %>%
    filter(attribute == "count1") %>%
    pull(residuals)
  expect_equal(deviance_setting, "deviance")

  # Fit with count1 on the square-root scale, Huber loss and residuals
  # standardized by their standard deviation
  expect_warning(
    m_sqrt <- autoencoder(trial, time = "day",
                          attributes = sim$attributes$name, types = types,
                          transform = c(count1 = "sqrt"),
                          residuals = c(count1 = "sd"),
                          model = feedforward(epochs = 2L,
                                              loss = c(count1 = "huber")),
                          seed = 1, verbose = FALSE),
    "bin1 = TRUE"
  )
  # score() scores count1 on the square-root scale of the model
  scr_sqrt <- score(m_sqrt)
  sqrt_settings <- scr_sqrt$params$settings %>%
    filter(attribute == "count1")
  expect_equal(sqrt_settings %>% pull(transform), "sqrt")
  expect_equal(sqrt_settings %>% pull(residuals), "sd")
})

test_that("the autoencoder predicts probabilities for binary and nominal attributes (#18)", {
  # Strategy: fit a small LSTM autoencoder on simulated data with a logical
  # attribute (bin1) and a visit status with three levels. Predictions of
  # bin1 must be probabilities, the level probabilities of status must sum
  # to 1, the predicted status must be its most likely level, and the
  # categorical attributes must be trained with cross-entropy.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study; bin1 is logical
  sim <- simulate_trial(n_sites = 6L, subjects_per_site = 5L, n_visits = 4L,
                        seed = 2)
  # Fix the random numbers so the test is reproducible
  set.seed(2)
  # Add a visit status with three levels
  trial <- sim$data %>%
    mutate(status = factor(sample(c("ok", "late", "missed"), n(),
                                  replace = TRUE, prob = c(0.6, 0.2, 0.2)),
                           levels = c("ok", "late", "missed")))
  # Fit the LSTM autoencoder
  m <- autoencoder(trial, time = "day",
                   attributes = c("cont1", "bin1", "status"),
                   model = lstm(epochs = 2L, latent_dim = 4L,
                                hidden_dim = 8L),
                   seed = 1, verbose = FALSE)
  # Predictions for all visits
  predicted <- predict(m, trial)

  # Predictions of bin1 are probabilities
  bin1_probability <- predicted %>%
    pull(bin1)
  expect_true(all(bin1_probability > 0 & bin1_probability < 1))
  # The three level probabilities of status sum to 1
  status_total <- predicted %>%
    mutate(total = status_ok + status_late + status_missed) %>%
    pull(total)
  expect_equal(status_total, rep(1, nrow(trial)))
  # The most likely level of every visit
  most_likely <- predicted %>%
    mutate(most_likely = case_when(
      status_ok >= pmax(status_late, status_missed) ~ "ok",
      status_late >= status_missed ~ "late",
      TRUE ~ "missed"
    )) %>%
    pull(most_likely)
  # is the predicted status
  predicted_status <- predicted %>%
    pull(status)
  expect_equal(as.character(predicted_status), most_likely)
  # bin1 uses the binary and status the multi-level cross-entropy
  expect_equal(m$models[[1]]$loss_map,
               c(cont1 = "huber", bin1 = "bce", status = "cross_entropy"))

  # New data with status as text is scored with the model's levels
  new_trial <- trial %>%
    filter(visit <= 3L) %>%
    mutate(status = as.character(status))
  scr <- score(m, new_trial)
  # One residual per status level
  residual_columns <- names(as.data.frame(scr))
  expect_true(all(c("resid_status_ok", "resid_status_late",
                    "resid_status_missed") %in% residual_columns))
})

# Simulated study of eight sites; participants at sites 1 to 4 come from a
# country that reports three more events per visit
make_country_trial <- function() {
  sim <- simulate_trial(n_sites = 8L, subjects_per_site = 10L,
                        n_visits = 4L, counts = "per_visit", seed = 7)
  sim$data %>%
    mutate(
      country = if_else(site_id %in% c("S001", "S002", "S003", "S004"),
                        "high", "low"),
      count1 = if_else(country == "high", count1 + 3L, count1)
    )
}

test_that("covariates shift the expected values but are neither predicted nor scored (#31)", {
  # Strategy: in one country participants report three more events per
  # visit. Models trained with country as covariate must expect more events
  # when the same participants are labelled with that country, with both
  # model types. Predictions and scores must cover the attributes only.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study with country as covariate
  trial <- make_country_trial()
  # The same participants, all labelled with the high country
  all_high <- trial %>%
    mutate(country = "high")
  # and all labelled with the low country
  all_low <- trial %>%
    mutate(country = "low")
  # Feed-forward model with country as covariate
  m_feedforward <- autoencoder(trial, time = "day",
                               attributes = c("cont1", "count1"),
                               covariates = "country",
                               types = c(count1 = "count"),
                               model = feedforward(epochs = 30L), seed = 1,
                               verbose = FALSE)
  # LSTM model with country as covariate
  m_lstm <- autoencoder(trial, time = "day",
                        attributes = c("cont1", "count1"),
                        covariates = "country", types = c(count1 = "count"),
                        model = lstm(epochs = 30L, latent_dim = 4L,
                                     hidden_dim = 8L),
                        seed = 1, verbose = FALSE)

  # Expected events per visit of the feed-forward model, high country
  feedforward_high <- predict(m_feedforward, all_high) %>%
    pull(count1) %>%
    mean()
  # and low country
  feedforward_low <- predict(m_feedforward, all_low) %>%
    pull(count1) %>%
    mean()
  # The high country is expected to report more events
  expect_gt(feedforward_high, feedforward_low)
  # Expected events per visit of the LSTM model, high country
  lstm_high <- predict(m_lstm, all_high) %>%
    pull(count1) %>%
    mean()
  # and low country
  lstm_low <- predict(m_lstm, all_low) %>%
    pull(count1) %>%
    mean()
  # The high country is expected to report more events
  expect_gt(lstm_high, lstm_low)

  # Predictions have identifiers, time and attributes, but no country
  predicted <- predict(m_lstm, trial)
  expect_equal(names(predicted),
               c("site_id", "subject_id", "visit", "day", "cont1", "count1"))
  # Only the attributes are trained
  expect_equal(names(m_lstm$models[[1]]$loss_map), c("cont1", "count1"))
  # Only the attributes are scored
  scr <- score(m_lstm, trial)
  scored_attributes <- scr$attribute_scores %>%
    distinct(attribute) %>%
    pull(attribute)
  expect_setequal(scored_attributes, c("cont1", "count1"))
})

test_that("covariates are stored, printed and excluded from the default attributes", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  trial <- make_country_trial() %>%
    mutate(age = 40 + as.integer(factor(subject_id)) %% 30) %>%
    select(-bin1)
  m <- autoencoder(trial, time = "day", covariates = c("country", "age"),
                   model = feedforward(epochs = 1L), verbose = FALSE)
  expect_false(any(c("country", "age") %in% m$attributes))
  expect_equal(m$covariates, c("country", "age"))
  expect_output(print(m), "covariates: country \\(binary\\), age")
  expect_true(all(c("country", "age") %in% m$data_ref$fingerprint$columns))
  expect_error(predict(m, select(trial, -age)), "missing columns: age")
  m_cross <- autoencoder(trial, time = "day", attributes = "count1",
                         covariates = "country",
                         model = lstm(epochs = 2L, latent_dim = 2L,
                                      hidden_dim = 4L),
                         cross_fit = TRUE, site_folds = 4L, seed = 1,
                         verbose = FALSE)
  expect_equal(nrow(predict(m_cross, trial)), nrow(trial))
})

test_that("a bidirectional encoder reads the visits in both directions and builds the latent code from both (#33)", {
  # Strategy: fit an LSTM with a bidirectional encoder of 8 hidden units.
  # The encoder must have weights for the backward direction, the latent
  # code must be computed from 2 * 8 = 16 values (both final states), and
  # the decoder must stay unchanged with 8 units. The model predicts every
  # visit and prints the setting.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # Fit an LSTM with a bidirectional encoder
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = lstm(epochs = 2L, latent_dim = 4L,
                                hidden_dim = 8L, bidirectional = TRUE),
                   seed = 1, verbose = FALSE)

  # Network of the fitted model
  network <- m$models[[1]]$model
  # The encoder has weights for reading backwards
  encoder_weights <- names(network$encoder$parameters)
  expect_true("weight_ih_l1_reverse" %in% encoder_weights)
  # The latent code reads both final states: 2 * 8 values
  expect_equal(network$to_latent$weight$shape, c(4L, 16L))
  # The decoder reads 8 values per visit, as without a bidirectional encoder
  expect_equal(network$decoder$input_size, 8L)
  # One prediction per visit
  expect_equal(nrow(predict(m, data)), nrow(data))
  # print() names the bidirectional encoder
  expect_output(print(m), "model: lstm \\(bidirectional encoder\\)")
})

test_that("bidirectional encoders work with stacked layers and reject other values", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  data <- make_scoring_data()$data
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = lstm(epochs = 1L, latent_dim = 2L, hidden_dim = 4L,
                                n_layers = 2L, bidirectional = TRUE),
                   seed = 1, verbose = FALSE)
  expect_true(m$models[[1]]$bidirectional)
  expect_equal(nrow(predict(m, data)), nrow(data))
  expect_error(lstm(bidirectional = "yes"), "must be TRUE or FALSE")
})

# Root mean squared error of cont1 at anomalous sites divided by that at
# normal sites
anomalous_error_ratio <- function(m, sim) {
  predicted <- predict(m, sim$data) %>%
    select(subject_id, visit, predicted = cont1)
  errors <- sim$data %>%
    left_join(predicted, by = c("subject_id", "visit")) %>%
    mutate(anomalous = sim$site_labels[site_id]) %>%
    summarise(rmse = sqrt(mean((cont1 - predicted)^2)), .by = anomalous)
  anomalous_rmse <- errors %>% filter(anomalous) %>% pull(rmse)
  normal_rmse <- errors %>% filter(!anomalous) %>% pull(rmse)
  anomalous_rmse / normal_rmse
}

test_that("attribute masking reveals values swapped between participants, which an unmasked model copies (#35)", {
  # Strategy: two strongly correlated attributes; at a quarter of the sites
  # cont1 is swapped between the participants at each visit, so its values
  # stay plausible but no longer fit cont2. An unmasked model copies cont1
  # and its errors at these sites grow little. Models trained to predict
  # cont1 with cont1 masked, feed-forward and LSTM, must give these sites
  # errors more than twice as large as at normal sites.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # cont1 swapped between participants at 4 of 16 sites
  sim <- simulate_trial(n_sites = 16L, subjects_per_site = 6L,
                        n_visits = 5L, p_cont = 2L, p_count = 0L,
                        p_binary = 0L, correlation = 0.98, anomaly = "swap",
                        anomaly_fraction = 0.25, seed = 1)
  # Unmasked feed-forward model
  m_none <- autoencoder(sim$data, time = "day",
                        attributes = c("cont1", "cont2"),
                        model = feedforward(epochs = 30L), seed = 1,
                        verbose = FALSE)
  # Feed-forward model with attribute masking
  m_feedforward <- autoencoder(sim$data, time = "day",
                               attributes = c("cont1", "cont2"),
                               model = feedforward(epochs = 30L,
                                                   masking = "attribute"),
                               seed = 1, verbose = FALSE)
  # LSTM with attribute masking
  m_lstm <- autoencoder(sim$data, time = "day",
                        attributes = c("cont1", "cont2"),
                        model = lstm(epochs = 50L, latent_dim = 8L,
                                     hidden_dim = 16L,
                                     masking = "attribute"),
                        seed = 1, verbose = FALSE)

  # The unmasked model's errors at swapped sites grow little
  expect_lt(anomalous_error_ratio(m_none, sim), 1.8)
  # With masking, errors at swapped sites are more than twice as large
  expect_gt(anomalous_error_ratio(m_feedforward, sim), 2)
  expect_gt(anomalous_error_ratio(m_lstm, sim), 2)
  # print() shows the masking
  expect_output(print(m_lstm), "masking: attribute \\(rate 0.2\\)")
})

test_that("with attribute masking, expected events follow the country instead of the participant's own events (#31, #35)", {
  # Strategy: participants in one country report three more events per
  # visit. Relabel the same participants once as from the high and once as
  # from the low country and compare their mean expected events. An
  # unmasked model reads each participant's own events, so the label moves
  # the expectation by less than one event; a model trained with masked
  # attributes predicts the events without seeing them and must move it by
  # more than 1.5 of the three events.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study with country as covariate
  trial <- make_country_trial()
  # The same participants, all labelled with the high country
  all_high <- trial %>%
    mutate(country = "high")
  # and all labelled with the low country
  all_low <- trial %>%
    mutate(country = "low")
  # Unmasked LSTM with country as covariate
  m_none <- autoencoder(trial, time = "day",
                        attributes = c("cont1", "count1"),
                        covariates = "country", types = c(count1 = "count"),
                        model = lstm(epochs = 50L, latent_dim = 8L,
                                     hidden_dim = 16L),
                        seed = 1, verbose = FALSE)
  # LSTM with attribute masking
  m_masked <- autoencoder(trial, time = "day",
                          attributes = c("cont1", "count1"),
                          covariates = "country",
                          types = c(count1 = "count"),
                          model = lstm(epochs = 50L, latent_dim = 8L,
                                       hidden_dim = 16L,
                                       masking = "attribute"),
                          seed = 1, verbose = FALSE)

  # Effect of the label on the expected events of the unmasked model
  none_high <- predict(m_none, all_high) %>%
    pull(count1) %>%
    mean()
  none_low <- predict(m_none, all_low) %>%
    pull(count1) %>%
    mean()
  # The label moves the expectation by less than one event
  expect_lt(none_high - none_low, 1)
  # Effect of the label on the expected events of the masked model
  masked_high <- predict(m_masked, all_high) %>%
    pull(count1) %>%
    mean()
  masked_low <- predict(m_masked, all_low) %>%
    pull(count1) %>%
    mean()
  # The label moves the expectation by more than 1.5 of the three events
  expect_gt(masked_high - masked_low, 1.5)
})

test_that("value masking reveals visits permuted within participants, which an unmasked model copies (#35)", {
  # Strategy: two strongly correlated attributes; at a quarter of the sites
  # the visits of cont1 are permuted within each participant, so cont1 no
  # longer fits cont2 at the same visit. An unmasked LSTM copies cont1; an
  # LSTM trained to predict single masked values must give these sites
  # errors about twice as large as at normal sites.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Visits of cont1 permuted within participants at 4 of 16 sites
  sim <- simulate_trial(n_sites = 16L, subjects_per_site = 6L,
                        n_visits = 5L, p_cont = 2L, p_count = 0L,
                        p_binary = 0L, correlation = 0.98,
                        anomaly = "permute", anomaly_fraction = 0.25,
                        seed = 1)
  # Unmasked LSTM
  m_none <- autoencoder(sim$data, time = "day",
                        attributes = c("cont1", "cont2"),
                        model = lstm(epochs = 50L, latent_dim = 8L,
                                     hidden_dim = 16L),
                        seed = 1, verbose = FALSE)
  # LSTM with value masking
  m_value <- autoencoder(sim$data, time = "day",
                         attributes = c("cont1", "cont2"),
                         model = lstm(epochs = 50L, latent_dim = 8L,
                                      hidden_dim = 16L, masking = "value"),
                         seed = 1, verbose = FALSE)

  # The unmasked model's errors at permuted sites do not grow
  expect_lt(anomalous_error_ratio(m_none, sim), 1.2)
  # With value masking they are about twice as large
  expect_gt(anomalous_error_ratio(m_value, sim), 1.8)
})

test_that("masked models work with ensembles and cross-fitting, and an unused mask rate changes nothing", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  data <- make_scoring_data()$data
  m_default <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                           model = lstm(epochs = 2L, latent_dim = 2L,
                                        hidden_dim = 4L),
                           seed = 1, verbose = FALSE)
  m_unused_rate <- autoencoder(data, time = "day",
                               attributes = c("lab", "ae"),
                               model = lstm(epochs = 2L, latent_dim = 2L,
                                            hidden_dim = 4L, mask_rate = 0.5),
                               seed = 1, verbose = FALSE)
  expect_equal(predict(m_unused_rate, data), predict(m_default, data))
  n_participants <- n_distinct(data$subject_id)
  m_masked <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                          model = lstm(epochs = 2L, latent_dim = 2L,
                                       hidden_dim = 4L, masking = "value",
                                       aux_outcome = rep(1, n_participants)),
                          n_runs = 2L, seed = 1, verbose = FALSE)
  expect_equal(nrow(predict(m_masked, data)), nrow(data))
  m_cross <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                         model = lstm(epochs = 2L, latent_dim = 2L,
                                      hidden_dim = 4L, masking = "attribute"),
                         cross_fit = TRUE, seed = 1, verbose = FALSE)
  expect_equal(nrow(predict(m_cross, data)), nrow(data))
  m_feedforward <- autoencoder(data, time = "day",
                               attributes = c("lab", "ae"),
                               model = feedforward(epochs = 2L,
                                                   masking = "attribute"),
                               cross_fit = TRUE, seed = 1, verbose = FALSE)
  expect_equal(nrow(predict(m_feedforward, data)), nrow(data))
  expect_error(autoencoder(data, time = "day", attributes = "lab",
                           model = feedforward(epochs = 1L,
                                               masking = "attribute"),
                           verbose = FALSE),
               "at least two attributes")
})
