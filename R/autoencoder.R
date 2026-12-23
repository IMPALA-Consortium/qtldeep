#' Fit an autoencoder to trial data
#'
#' Fits an LSTM (default) or feed-forward autoencoder that learns normal
#' trial behaviour from the data, optionally as an ensemble of `n_runs`
#' fits. The result is a model only: `predict()` returns the expected value
#' of every attribute at every visit, on the data scale, and [score()] scores
#' observations against these predictions with [hsps()].
#'
#' @section Data:
#' `data` has one row per participant and visit that took place and one
#' column per attribute:
#' * `time` holds the visit date or study day. Visits are ordered by it; the
#'   visit identifier does not have to encode order, and skipped, delayed or
#'   unscheduled visits keep their spacing.
#' * Numeric attributes are given as collected. State their data type in
#'   `types`: `"skewed"` for positive, skewed values such as most
#'   laboratory values, `"count"` for events per visit and
#'   `"cumulative_count"` for events up to each visit; other numeric
#'   attributes are continuous.
#' * Categorical attributes are factors, logical or character columns. With
#'   two levels they are binary, with more levels nominal; ordered factors
#'   are ordinal. Convert numeric codes of categories to factors.
#' * Missing values are allowed and left missing; every visit needs at least
#'   one observed attribute.
#'
#' The data type sets how an attribute is transformed, trained and scored;
#' `transform`, `residuals` and the `loss` of `lstm()` or `feedforward()`
#' override this per attribute, see [attribute_settings()]. The settings are
#' stored with the model, and [score()] reuses them.
#'
#' The data preparation is learned from `data` and reused unchanged for new
#' data: numeric attributes are transformed (e.g. `log(x + offset)` for
#' skewed attributes), ordinal attributes are coded by rank, and both are
#' standardized and their missing values filled with the training mean.
#' Attributes trained with the Poisson loss keep their counts. Binary
#' attributes are coded 0 and 1 and nominal attributes as one indicator per
#' level; missing values of these are filled with the training share. The
#' models also receive which values were
#' observed and the days since the first and the previous visit, and learn
#' only from observed values.
#'
#' @section Covariates:
#' `covariates` are characteristics of a participant, such as country or
#' age group, that condition the expected values. They are never predicted,
#' never part of the loss and never scored. Only the decoder receives them,
#' next to the latent code, so the expected values can differ between
#' groups of participants.
#' * A covariate is constant within each participant and has no missing
#'   values.
#' * Categorical covariates are encoded like categorical attributes, with
#'   no limit on the number of levels; numeric and ordinal covariates are
#'   standardized.
#' * A level of a categorical covariate found at a single site stops the
#'   fit: the covariate would identify that site, and the model would learn
#'   the site's anomaly as expected. Merge rare levels or use a coarser
#'   grouping, such as region instead of country. Levels at fewer than 3
#'   sites or with fewer than 10 participants give a warning. Numeric
#'   covariates that are constant per site can identify a site as well;
#'   they are not checked.
#' * `predict()` and [score()] need the covariates in `newdata`. Levels not
#'   seen in training give a warning; these participants get no effect of
#'   the covariate.
#'
#' Levels of binary and nominal attributes with fewer than 10 participants
#' give a warning as well.
#'
#' @section Models:
#' `lstm()` and `feedforward()` hold the model and training settings passed
#' as `model`:
#' * `lstm()` (default) reads each participant's visits in time order and
#'   compresses them into one latent code per participant; the decoder
#'   reconstructs every visit from it. With `bidirectional = TRUE` the
#'   encoder reads the visits in both directions; `reverse` independently
#'   sets the order in which the decoder reconstructs them.
#' * `feedforward()` learns each visit on its own, with the days since the
#'   participant's first visit as time input.
#'
#' By default, both are trained with the Huber loss for continuous, skewed,
#' cumulative count and ordinal attributes, the Poisson loss for counts, the
#' binary cross-entropy for binary and the cross-entropy over the levels for
#' nominal attributes.
#'
#' `epochs` and `batch_size` left `NULL` are derived from the number of
#' training units `n`, participants for `lstm()` and visits for
#' `feedforward()`: the batch size is `n / 30` rounded, within 8 to 128
#' (`lstm()`) or 32 to 512 (`feedforward()`), and the number of epochs gives
#' about 3,000 updates, within 20 to 300. The fitted model keeps the values
#' used in `model`; `print()` marks them as derived.
#'
#' @section Regularization:
#' Training is regularized by default:
#' * Decoupled weight decay (AdamW) with strength `weight_decay`.
#' * Early stopping: a share `validation` of the participants is held out,
#'   drawn within sites and never split; sites with one participant stay in
#'   training. Left `NULL`, the share holds out 10% of the participants, at
#'   least 20 and at most 200, and none below 40 participants. Training
#'   stops after `patience` epochs in which the loss on the held-out
#'   participants did not fall by more than `tolerance` (relative), and
#'   keeps the weights of the earliest epoch within `tolerance` of the
#'   lowest loss, close to the elbow of the loss curve; `epochs` is an
#'   upper limit. With `refit = TRUE`, the model is then
#'   trained again on all participants for the best number of epochs;
#'   otherwise held-out participants are scored by a model that has not
#'   seen them.
#'
#' Each run keeps its losses per epoch, its best epoch and its held-out
#' participants in `training`. `plot()` draws the loss per epoch of each
#' run on the training participants and, with early stopping, on the
#' held-out participants, with the best epoch marked; the training loss is
#' averaged over the batches of an epoch, with dropout.
#'
#' @section Cross-fitting:
#' With `cross_fit = TRUE`, sites are split into `site_folds` folds of
#' similar numbers of participants and one model per fold is trained on the
#' other folds; every site is predicted and scored by the model that did
#' not see it, new sites by the average of all fold models. Left `NULL`,
#' `site_folds` is 5, one site per fold below 10 sites, and below 4 sites
#' the model is fitted without cross-fitting.
#'
#' The fold models are trained together. After every epoch, each
#' participant's loss under the model of its own fold is computed; training
#' stops after `patience` epochs in which their mean did not fall by more
#' than one standard error, and all fold models keep the weights of the
#' earliest epoch within one standard error of the lowest mean (the
#' one-standard-error rule). `validation`, `tolerance` and `refit` are not
#' used. `plot()` draws the mean out-of-fold loss with a band of one
#' standard error.
#'
#' @section Masking:
#' Without masking, a model predicts each value from inputs that include
#' that same value, so a wrong but plausible value is copied and leaves no
#' residual. `masking` in `lstm()` or `feedforward()` masks values in the
#' input, like missing values, and trains the model to predict them from
#' the rest:
#' * `"attribute"` masks an attribute at all visits of a participant; it is
#'   predicted from the other attributes, the covariates and time. This
#'   reveals values that contradict the other attributes, such as values
#'   swapped between participants. Needs at least two attributes.
#' * `"value"` (`lstm()` only) masks single values; the participant's other
#'   visits and the other attributes at the same visit stay unmasked. This
#'   also reveals values that contradict the participant's history, such as
#'   permuted or repeated visits.
#'
#' In training, a share `mask_rate` of the attributes or values is masked at
#' random in every batch, and the loss covers the masked values only.
#' `predict()`, [score()] and early stopping apply the model's masking
#' automatically: every value is predicted once while masked, in one pass
#' per attribute for `"attribute"` or in `ceiling(1 / mask_rate)` passes
#' for `"value"`. Prediction therefore takes as many times longer as there
#' are passes; with `"attribute"`, runtime grows with the number of
#' attributes.
#'
#' @param data Data frame with one row per participant and visit, see
#'   section Data.
#' @inheritParams shared-params
#' @param time Column with the visit date (`Date`) or study day (numeric).
#'   Required.
#' @param attributes Character vector of attributes to model; defaults to
#'   all numeric, logical and factor columns other than the identifiers,
#'   `time` and `covariates`.
#' @param covariates Optional character vector of covariate columns, see
#'   section Covariates.
#' @param types Optional data types named by attribute, e.g.
#'   `c(alt = "skewed", n_ae = "count")`, see [attribute_settings()].
#' @param transform,residuals Optional transformations and scoring methods
#'   named by attribute, overriding the defaults of the data types, see
#'   [attribute_settings()]. `residuals` is used by [score()].
#' @param max_levels Largest number of levels of a nominal attribute.
#' @param model Model settings from `lstm()` (default) or `feedforward()`,
#'   see section Models.
#' @param cross_fit Fit one model per fold of sites and score every site
#'   with the model that did not see it, see section Cross-fitting.
#' @param site_folds Number of folds of sites; `NULL` derives it from the
#'   number of sites, see section Cross-fitting.
#' @param n_runs Number of fits with different seeds to ensemble;
#'   `predict()` averages their predictions.
#' @param seed Optional random seed; run `r` of an ensemble uses
#'   `seed + r - 1`.
#' @param verbose Print training progress.
#'
#' @return `autoencoder()` returns an object of class `qtldeep_autoencoder`
#'   with the fitted `models` of all runs, the model settings `model` (the
#'   object from `lstm()` or `feedforward()`), `n_runs`, the data
#'   preparation (`prep`), `attributes`, `covariates`, the identifier
#'   columns (`keys`), the
#'   `time` column and a reference to the training data (`data_ref`, see
#'   [hsps_dataref]).
#'
#'   `predict()` returns a data frame with the identifier and time columns
#'   and one prediction column per attribute, ordered by participant and
#'   time, with predictions also where values are missing. Predictions are
#'   on the data scale; counts trained with the Poisson loss get expected
#'   counts, ordinal attributes rank scores, binary
#'   attributes the probability of their second level, and nominal
#'   attributes the most likely level followed by one probability column
#'   per level, `<attribute>_<level>`.
#'
#'   `lstm()` and `feedforward()` return the settings as objects of class
#'   `settings_lstm` or `settings_feedforward`, both inheriting from
#'   `settings_model`.
#'
#' @seealso [score()] to score a fitted model, [hsps()] to score predictions
#'   of any model, [simulate_trial()] for example data and
#'   `vignette("funnel-scoring")` for a worked example.
#'
#' @examples
#' if (requireNamespace("torch", quietly = TRUE) &&
#'     torch::torch_is_installed()) {
#'   sim <- simulate_trial(n_sites = 6, subjects_per_site = 5, n_visits = 4,
#'                         seed = 1)
#'   trial <- sim$data
#'
#'   # LSTM autoencoder; few epochs keep the example fast
#'   m <- autoencoder(trial, time = "day",
#'                    attributes = sim$attributes$name,
#'                    model = lstm(epochs = 5), seed = 1, verbose = FALSE)
#'   m
#'
#'   # expected values on the data scale
#'   head(predict(m, trial))
#'
#'   # score the training data
#'   scr <- score(m)
#'   scr
#'
#'   # Poisson loss for the count attribute, Huber for the others
#'   m_poisson <- autoencoder(trial, time = "day",
#'                            attributes = sim$attributes$name,
#'                            model = lstm(epochs = 5,
#'                                         loss = c(count1 = "poisson")),
#'                            seed = 1, verbose = FALSE)
#'   m_poisson
#'
#'   # Country as covariate: sites S001 to S003 report three more events
#'   trial_country <- trial
#'   trial_country$country <- ifelse(
#'     trial_country$site_id %in% c("S001", "S002", "S003"), "high", "low"
#'   )
#'   trial_country$count1 <- trial_country$count1 +
#'     3L * (trial_country$country == "high")
#'   m_country <- autoencoder(trial_country, time = "day",
#'                            attributes = c("cont1", "count1"),
#'                            covariates = "country",
#'                            model = lstm(epochs = 5), seed = 1,
#'                            verbose = FALSE)
#'   m_country
#'
#'   # predictions and scores cover the attributes only
#'   head(predict(m_country, trial_country))
#' }
#' @export
autoencoder <- function(data,
                        site_id = "site_id",
                        subject_id = "subject_id",
                        visit = "visit",
                        time,
                        attributes = NULL,
                        covariates = NULL,
                        types = NULL,
                        transform = NULL,
                        residuals = NULL,
                        max_levels = 7L,
                        model = lstm(),
                        cross_fit = FALSE,
                        site_folds = NULL,
                        n_runs = 1L,
                        seed = NULL,
                        verbose = TRUE) {
  # See ADR-0009, ADR-0011, ADR-0012, ADR-0014, ADR-0016, ADR-0017, ADR-0018,
  # ADR-0019, ADR-0020 and ADR-0021.
  if (missing(time)) {
    stop("`time` is required: the column with the visit date or study day.",
         call. = FALSE)
  }
  if (!inherits(model, "settings_model")) {
    stop("`model` must be lstm() or feedforward().", call. = FALSE)
  }
  if (!isTRUE(cross_fit) && !isFALSE(cross_fit)) {
    stop("`cross_fit` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(site_folds) &&
      !(is.numeric(site_folds) && length(site_folds) == 1L &&
          !is.na(site_folds) && site_folds >= 2 &&
          site_folds == round(site_folds))) {
    stop("`site_folds` must be NULL or a whole number of at least 2.",
         call. = FALSE)
  }

  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  covariates <- covariates %||% character()
  if (is.null(attributes)) {
    candidates <- vapply(data, function(x) {
      is.numeric(x) || is.logical(x) || is.factor(x)
    }, logical(1L))
    attributes <- setdiff(names(data)[candidates],
                          c(unname(keys), time, covariates))
  }
  prep <- prep_fit(data, keys, time, attributes, types, transform, residuals,
                   model$loss, max_levels, covariates)
  prepared <- prep_apply(prep, data)

  is_lstm <- inherits(model, "settings_lstm")
  n_units <- if (is_lstm) dim(prepared$x)[1L] else nrow(prepared$rows)
  n_participants <- dim(prepared$x)[1L]
  model <- derive_model_settings(model, n_units, n_participants)
  derived <- attr(model, "derived")
  if (verbose && length(derived) > 0L) {
    message("Derived from ", n_units,
            if (is_lstm) " participants: " else " visits: ",
            paste(derived, signif(unlist(model[derived]), 3), sep = " ",
                  collapse = ", "))
  }

  n_runs <- max(1L, as.integer(n_runs))
  folds <- 0L
  if (cross_fit) {
    folds <- derive_site_folds(length(unique(prepared$ids$site_id)),
                               site_folds)
    if (folds == 0L) {
      message("Fewer than 4 sites: fitted without cross-fitting.")
    } else if (verbose) {
      message("Cross-fitting with ", folds, " folds of sites")
    }
  }
  fitter <- if (is_lstm) lstm_ae_fit else ae_fit
  fit_settings <- unclass(model)[setdiff(names(model),
                                         c("epochs", "validation", "refit"))]
  fit_run <- function(holdout, epochs, run_seed) {
    do.call(fitter, c(
      list(prepared = prepared, attributes = attributes, seed = run_seed,
           verbose = verbose, holdout = holdout, epochs = epochs),
      fit_settings
    ))
  }
  trainer_fun <- if (is_lstm) lstm_ae_trainer else ae_trainer
  trainer_settings <- unclass(model)[intersect(names(model),
                                               names(formals(trainer_fun)))]
  make_trainer <- function() {
    do.call(trainer_fun, c(list(prepared = prepared,
                                attributes = attributes),
                           trainer_settings))
  }
  models <- vector("list", n_runs)
  for (r in seq_len(n_runs)) {
    if (verbose && n_runs > 1L) message("--- ensemble run ", r, "/", n_runs)
    run_seed <- if (!is.null(seed)) seed + r - 1L
    if (!is.null(run_seed)) set.seed(run_seed)
    if (folds > 0L) {
      check_torch_backend()
      if (!is.null(run_seed)) torch::torch_manual_seed(run_seed)
      site_fold <- assign_site_folds(prepared$ids$site_id, folds)
      models[[r]] <- cross_fit(make_trainer, prepared$ids$site_id,
                               site_fold, model$epochs, model$patience,
                               verbose)
      next
    }
    holdout <- split_participants(prepared$ids$site_id, model$validation)
    m_run <- fit_run(holdout, model$epochs, run_seed)
    training <- m_run$training
    training$holdout <- prepared$ids$subject_id[holdout]
    if (model$refit && any(holdout)) {
      if (verbose) message("Refit on all participants for ",
                           training$best_epoch, " epochs")
      m_run <- fit_run(NULL, training$best_epoch, run_seed)
      training$refit <- TRUE
    }
    m_run$training <- training
    models[[r]] <- m_run
  }

  validate_qtldeep_autoencoder(new_qtldeep_autoencoder(list(
    models = models,
    model = model,
    site_folds = folds,
    n_runs = n_runs,
    prep = prep,
    attributes = attributes,
    covariates = covariates,
    keys = keys,
    time = time,
    data_ref = data_ref(data, substitute(data),
                        c(unname(keys), time, attributes, covariates))
  )))
}

#' @rdname autoencoder
#' @param object,x A `qtldeep_autoencoder` object from `autoencoder()`.
#' @param newdata Data frame with the identifier, time, attribute and
#'   covariate columns used in `autoencoder()`. With [lstm()], participants
#'   may not have more visits than in the training data.
#' @param ... Unused.
#' @export
predict.qtldeep_autoencoder <- function(object, newdata, ...) {
  prep <- object$prep
  prepared <- prep_apply(prep, newdata)
  is_lstm <- inherits(object$model, "settings_lstm")
  if (is_lstm && any(prepared$lengths > prep$max_len)) {
    stop("`newdata` has participants with more visits than the model was ",
         "trained on (", prep$max_len, ").", call. = FALSE)
  }
  pred <- 0
  for (m in object$models) {
    pred_r <- if (is_lstm) {
      do.call(rbind, reconstruct(m, prepared))
    } else {
      reconstruct(m, prepared)
    }
    pred <- pred + pred_r / length(object$models)
  }
  pred <- prep_inverse(prep, pred)
  cols <- c(unname(object$keys), object$time)
  out <- cbind(prepared$data[, cols, drop = FALSE], as.data.frame(pred))
  rownames(out) <- NULL
  out
}

#' @rdname autoencoder
#' @export
print.qtldeep_autoencoder <- function(x, ...) {
  cat("qtldeep autoencoder\n")
  cat("  model:", sub("^settings_", "", class(x$model)[1L]),
      if (isTRUE(x$model$bidirectional)) "(bidirectional encoder)",
      "| runs:", x$n_runs, "| Huber delta:", x$model$huber_delta,
      if (!(x$model$masking %||% "none") %in% "none") {
        paste0("| masking: ", x$model$masking, " (rate ",
               x$model$mask_rate, ")")
      }, "\n")
  derived <- attr(x$model, "derived")
  training <- vapply(c("epochs", "batch_size"), function(setting) {
    paste0(x$model[[setting]], if (setting %in% derived) " (derived)")
  }, character(1L))
  cat("  training: epochs", training[["epochs"]], "| batch size",
      training[["batch_size"]], "\n")
  runs <- lapply(x$models, `[[`, "training")
  best <- vapply(runs, `[[`, numeric(1L), "best_epoch")
  n_held_out <- length(runs[[1L]]$holdout)
  stopping <- if (isTRUE(x$site_folds > 0L)) {
    paste0("cross-fitting with ", x$site_folds, " folds of sites | best ",
           "epoch ", paste(best, collapse = ", "), " of max ",
           x$model$epochs, " (one-standard-error rule)")
  } else if (n_held_out == 0L) {
    "no early stopping"
  } else {
    paste0("held out ", n_held_out, " participants | best epoch ",
           paste(best, collapse = ", "), " of max ", x$model$epochs,
           if (runs[[1L]]$refit) " | refit")
  }
  cat("  regularization: weight decay", format(x$model$weight_decay), "|",
      stopping, "\n")
  print_settings(x$prep$settings)
  if (length(x$covariates) > 0L) {
    cat("  covariates:", covariate_summary(x$prep), "\n")
  }
  cat("  data: ")
  print(x$data_ref)
  invisible(x)
}

#' @rdname autoencoder
#' @export
plot.qtldeep_autoencoder <- function(x, ...) {
  runs <- lapply(seq_along(x$models), function(r) {
    training <- x$models[[r]]$training
    if (inherits(x$models[[r]], "qtldeep_cross_fit")) {
      epochs <- seq_along(training$mean_loss)
      return(rbind(
        data.frame(run = r, epoch = epochs,
                   loss = rowMeans(training$train_loss),
                   lower = NA_real_, upper = NA_real_, set = "training"),
        data.frame(run = r, epoch = epochs, loss = training$mean_loss,
                   lower = training$mean_loss - training$se,
                   upper = training$mean_loss + training$se,
                   set = "out-of-fold participants")
      ))
    }
    epochs <- seq_along(training$loss)
    losses <- data.frame(run = r, epoch = epochs, loss = training$loss,
                         lower = NA_real_, upper = NA_real_,
                         set = "training")
    if (!is.null(training$validation_loss)) {
      losses <- rbind(losses, data.frame(
        run = r, epoch = epochs, loss = training$validation_loss,
        lower = NA_real_, upper = NA_real_, set = "held-out participants"
      ))
    }
    losses
  })
  losses <- do.call(rbind, runs)
  best <- data.frame(
    run = seq_along(x$models),
    epoch = vapply(x$models, function(m) m$training$best_epoch, numeric(1L))
  )
  if (all(losses$set == "training")) {
    message("No participants were held out; only the training loss is ",
            "shown.")
  }
  band <- losses[!is.na(losses$lower), , drop = FALSE]
  p <- ggplot2::ggplot(losses, ggplot2::aes(.data$epoch, .data$loss)) +
    (if (nrow(band) > 0L) {
      ggplot2::geom_ribbon(data = band,
                           ggplot2::aes(ymin = .data$lower,
                                        ymax = .data$upper),
                           fill = "grey80")
    }) +
    ggplot2::geom_line(ggplot2::aes(linetype = .data$set)) +
    ggplot2::geom_vline(data = best,
                        ggplot2::aes(xintercept = .data$epoch),
                        linetype = "dotted", colour = "firebrick") +
    ggplot2::scale_linetype_manual(
      values = c(training = "solid", `held-out participants` = "dashed",
                 `out-of-fold participants` = "dashed"),
      name = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::labs(x = "Epoch", y = "Loss", title = "Training progress",
                  subtitle = if (nrow(band) > 0L) {
                    "Dotted line: best epoch; band: one standard error"
                  } else {
                    "Dotted line: best epoch"
                  })
  if (length(x$models) > 1L) {
    p <- p + ggplot2::facet_wrap(~run, labeller = ggplot2::label_both)
  }
  p
}

#' @rdname qtldeep-classes
new_qtldeep_autoencoder <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_autoencoder")
}

#' @rdname qtldeep-classes
validate_qtldeep_autoencoder <- function(x) {
  check_fields(x, c("model", "models", "n_runs", "prep", "attributes",
                    "keys", "time", "data_ref"), "qtldeep_autoencoder")
  if (!inherits(x$data_ref, "hsps_dataref")) {
    stop("Invalid `qtldeep_autoencoder`: `data_ref` must be an ",
         "hsps_dataref.", call. = FALSE)
  }
  if (!inherits(x$model, "settings_model")) {
    stop("Invalid `qtldeep_autoencoder`: `model` must be model settings ",
         "from lstm() or feedforward().", call. = FALSE)
  }
  x
}
