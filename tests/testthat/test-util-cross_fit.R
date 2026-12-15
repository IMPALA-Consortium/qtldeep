test_that("sites are split into folds of similar size and each site is in exactly one fold (#28)", {
  # Strategy: ten sites with 10, 10, 8, 8, 6, 6, 4, 4, 2 and 2 participants
  # split into 5 folds. Dealt back and forth by size, every fold gets two
  # sites and 12 participants.

  # Site of every participant
  sizes <- c(S01 = 10, S02 = 10, S03 = 8, S04 = 8, S05 = 6, S06 = 6,
             S07 = 4, S08 = 4, S09 = 2, S10 = 2)
  site_id <- rep(names(sizes), times = sizes)
  # Split the sites into 5 folds
  set.seed(1)
  site_fold <- assign_site_folds(site_id, k = 5L)

  # Every site has exactly one fold
  expect_equal(names(site_fold), names(sizes))
  expect_true(all(site_fold %in% 1:5))
  # Every fold has two sites
  expect_equal(as.integer(table(site_fold)), rep(2L, 5L))
  # and 12 participants
  participants_per_fold <- tapply(sizes, site_fold, sum)
  expect_equal(as.integer(participants_per_fold), rep(12L, 5L))
})

test_that("the one-standard-error rule keeps the earliest epoch within one standard error of the lowest mean loss (#28)", {
  # Strategy: mean out-of-fold losses 10, 5, 2, 1.8 and 1.9 with a standard
  # error of 0.5. The lowest mean is 1.8 at epoch 4, and 1.8 + 0.5 = 2.3, so
  # the earliest epoch within one standard error is epoch 3 (2.0). Epoch 4
  # does not fall by more than one standard error below epoch 3, so with a
  # patience of 2 training stops after epoch 5.

  # Mean loss and standard error per epoch
  mean_loss <- c(10, 5, 2, 1.8, 1.9)
  se <- rep(0.5, 5)

  # The earliest epoch within one standard error of the lowest mean
  expect_equal(one_se_best(mean_loss, se), 3L)
  # After epoch 4 only one epoch passed without improvement: continue
  expect_null(one_se_epoch(mean_loss[1:4], se[1:4], patience = 2L))
  # After epoch 5 two epochs passed: stop and keep epoch 3
  expect_equal(one_se_epoch(mean_loss, se, patience = 2L), 3L)
})

# A trainer that records which participants it trains and evaluates
make_fake_trainer <- function(offsets) {
  state <- new.env()
  state$epoch <- 0
  state$trained <- list()
  state$evaluated <- list()
  state$loaded <- NA
  mean_loss <- c(10, 5, 2, 1.8, 1.9, 2.0, 2.1)
  list(
    state = state,
    net = list(
      state_dict = function() {
        list(w = list(clone = function() list(value = state$epoch)))
      },
      load_state_dict = function(weights) state$loaded <- weights$w$value
    ),
    train_epoch = function(units) {
      state$epoch <- state$epoch + 1
      state$trained[[state$epoch]] <- units
      1 / state$epoch
    },
    participant_loss = function(units) {
      state$evaluated[[state$epoch]] <- units
      mean_loss[state$epoch] + offsets[units]
    },
    finish = function(training) {
      list(loaded = state$loaded, trained = state$trained,
           evaluated = state$evaluated)
    }
  )
}

test_that("the standard error comes from the out-of-fold loss of each participant and every participant is evaluated by the model that did not train on it (#28)", {
  # Strategy: four participants at two sites, one fold each. A participant's
  # loss is the mean loss of the epoch plus an offset of -1 or 1, so the
  # standard deviation of the four losses is 1.155 and their standard error
  # 0.577. Mean losses 10, 5, 2, 1.8, 1.9 give the best epoch 3, and
  # training stops after epoch 5. Each fold must train on the other fold's
  # participants and evaluate its own.

  # Participants 1, 2 at site A (fold 1) and 3, 4 at site B (fold 2)
  site_id <- c("A", "A", "B", "B")
  site_fold <- c(A = 1L, B = 2L)
  # Offsets of the participants' losses from the mean loss
  offsets <- c(-1, 1, -1, 1)
  # Cross-fit two fake trainers
  trainers <- list(make_fake_trainer(offsets), make_fake_trainer(offsets))
  next_trainer <- 0
  make_trainer <- function() {
    next_trainer <<- next_trainer + 1
    trainers[[next_trainer]]
  }
  fitted <- cross_fit(make_trainer, site_id, site_fold, epochs = 7L,
                      patience = 2L, verbose = FALSE)
  training <- fitted$training

  # Mean out-of-fold loss per epoch until training stopped after epoch 5
  expect_equal(training$mean_loss, c(10, 5, 2, 1.8, 1.9))
  # Standard error: standard deviation of the four losses / sqrt(4)
  expect_equal(training$se, rep(stats::sd(offsets) / 2, 5L))
  # The common best epoch is the earliest within one standard error of 1.8
  expect_equal(training$best_epoch, 3L)
  expect_equal(training$last_epoch, 5L)

  # Fold 1 trains on participants 3 and 4 and is evaluated on 1 and 2
  expect_equal(fitted$models[[1]]$trained[[1]], c(3L, 4L))
  expect_equal(fitted$models[[1]]$evaluated[[1]], c(1L, 2L))
  # Fold 2 trains on participants 1 and 2 and is evaluated on 3 and 4
  expect_equal(fitted$models[[2]]$trained[[1]], c(1L, 2L))
  expect_equal(fitted$models[[2]]$evaluated[[1]], c(3L, 4L))
  # Both models keep the weights of epoch 3
  expect_equal(fitted$models[[1]]$loaded, 3)
  expect_equal(fitted$models[[2]]$loaded, 3)
})

test_that("cross-fit validation requires one model per fold", {
  site_fold <- c(A = 1L, B = 2L)
  expect_error(validate_qtldeep_cross_fit(
    new_qtldeep_cross_fit(list(models = list(1), site_fold = site_fold,
                               training = list()))
  ), "one model per fold")
  expect_error(validate_qtldeep_cross_fit(list(models = list())),
               "missing")
})

test_that("a cross-fitted model trains its folds together and keeps a common best epoch (#28)", {
  # Strategy: fit a feed-forward autoencoder with 3 folds of sites for at
  # most 8 epochs. The three fold models must have been trained for the same
  # number of epochs, each fold's training losses recorded, and the best
  # epoch must be the one the one-standard-error rule chooses from the
  # recorded out-of-fold losses.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # Fit with cross-fitting
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = feedforward(epochs = 8L, patience = 2L),
                   cross_fit = TRUE, site_folds = 3L, seed = 1,
                   verbose = FALSE)

  # Training record of the cross-fitted run
  training <- m$models[[1]]$training
  # One model per fold
  expect_length(m$models[[1]]$models, 3L)
  # Training losses of three folds for every epoch trained
  expect_equal(dim(training$train_loss), c(training$last_epoch, 3L))
  # The best epoch is the earliest within one standard error of the lowest
  expect_equal(training$best_epoch,
               one_se_best(training$mean_loss, training$se))
  # Every site belongs to a fold
  expect_equal(sort(names(m$models[[1]]$site_fold)),
               sort(unique(data$site_id)))
  # print() shows the folds and the rule
  expect_output(print(m), "cross-fitting with 3 folds of sites")
  expect_output(print(m), "one-standard-error rule")
})

test_that("every training site is predicted by the model that did not train on it and new sites by the average of all fold models (#28)", {
  # Strategy: fit feed-forward and LSTM autoencoders with 3 folds. For
  # every site, predictions must equal those of the model of its fold; a
  # site that was not in the training data must get the mean of the
  # predictions of the three fold models.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # A site that was not in the training data: site01 under another name
  new_site <- data %>%
    filter(site_id == "site01") %>%
    mutate(site_id = "new_site", subject_id = paste0(subject_id, "_new"))
  all_data <- bind_rows(data, new_site)

  for (model in list(feedforward(epochs = 2L, validation = 0),
                     lstm(epochs = 2L, validation = 0))) {
    # Fit with cross-fitting
    m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                     model = model, cross_fit = TRUE, site_folds = 3L,
                     seed = 1, verbose = FALSE)
    prepared <- prep_apply(m$prep, all_data)
    cross <- m$models[[1]]
    outputs <- lapply(cross$models, reconstruct, prepared = prepared)
    predicted <- reconstruct(cross, prepared)
    stack <- function(x) if (is.list(x)) do.call(rbind, x) else x
    row_site <- rep(prepared$ids$site_id, prepared$lengths)

    # Site02 is predicted by the model of its fold
    own_fold <- cross$site_fold[["site02"]]
    in_site02 <- row_site == "site02"
    expect_equal(stack(predicted)[in_site02, ],
                 stack(outputs[[own_fold]])[in_site02, ])
    # The new site is predicted by the mean of the three models
    in_new <- row_site == "new_site"
    mean_of_models <- Reduce(`+`, lapply(outputs, stack)) / 3
    expect_equal(stack(predicted)[in_new, ], mean_of_models[in_new, ])
    # The fold models differ, so the choice of model matters
    expect_false(isTRUE(all.equal(stack(outputs[[1]]), stack(outputs[[2]]))))
  }
})

test_that("site folds are derived from the number of sites", {
  expect_equal(derive_site_folds(30L), 5L)
  expect_equal(derive_site_folds(10L), 5L)
  expect_equal(derive_site_folds(9L), 9L)
  expect_equal(derive_site_folds(4L), 4L)
  expect_equal(derive_site_folds(3L), 0L)
  expect_equal(derive_site_folds(30L, site_folds = 7), 7L)
  expect_error(derive_site_folds(5L, site_folds = 6), "exceeds the number")
})

test_that("cross-fitting settings are checked and small studies fall back", {
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")
  data <- make_scoring_data()$data
  attributes <- c("lab", "ae")
  expect_error(autoencoder(data, time = "day", attributes = attributes,
                           cross_fit = "yes"), "`cross_fit` must be")
  expect_error(autoencoder(data, time = "day", attributes = attributes,
                           site_folds = 1), "`site_folds` must be")
  few_sites <- make_scoring_data(n_sites = 3L)$data
  expect_message(
    m <- autoencoder(few_sites, time = "day", attributes = attributes,
                     model = feedforward(epochs = 1L, validation = 0),
                     cross_fit = TRUE, verbose = FALSE),
    "Fewer than 4 sites"
  )
  expect_equal(m$site_folds, 0L)
  expect_message(
    autoencoder(data, time = "day", attributes = attributes,
                model = feedforward(epochs = 1L), cross_fit = TRUE,
                site_folds = 2L, n_runs = 2L, verbose = TRUE),
    "Cross-fitting with 2 folds of sites"
  )
})

test_that("the training plot of a cross-fitted model shows the out-of-fold loss with a band of one standard error (#28)", {
  # Strategy: fit with 3 folds and plot. The plot must draw a band of one
  # standard error around the mean out-of-fold loss and mark the best epoch.
  skip_if_not_installed("torch")
  skip_if(!torch::torch_is_installed(), "torch backend not installed")

  # Simulated study data: lab values and adverse event (ae) counts
  data <- make_scoring_data()$data
  # Fit with cross-fitting
  m <- autoencoder(data, time = "day", attributes = c("lab", "ae"),
                   model = feedforward(epochs = 6L, patience = 2L),
                   cross_fit = TRUE, site_folds = 3L, seed = 1,
                   verbose = FALSE)
  # Plot the training progress
  p <- plot(m)

  # The band spans the mean loss plus and minus one standard error
  training <- m$models[[1]]$training
  band <- ggplot2::layer_data(p, 1L)
  expect_equal(band$ymax - band$ymin, 2 * training$se)
  # The best epoch is marked
  best_line <- ggplot2::layer_data(p, 3L) %>%
    pull(xintercept)
  expect_equal(best_line, training$best_epoch)
})
