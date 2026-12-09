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
#' * Numeric attributes are given as collected. Name positive, skewed
#'   attributes such as most laboratory values in `skewed`; they are
#'   modelled and scored on the log scale. Event counts are given as
#'   cumulative counts per participant.
#' * Categorical attributes are factors, logical or character columns. With
#'   two levels they are binary, with more levels nominal; ordered factors
#'   are ordinal. Convert numeric codes of categories to factors.
#' * Missing values are allowed and left missing; every visit needs at least
#'   one observed attribute.
#'
#' The data preparation is learned from `data` and reused unchanged for new
#' data: skewed attributes are transformed with `log(x + offset)`, ordinal
#' attributes are coded by rank, numeric and ordinal attributes are
#' standardized and their missing values filled with the training mean.
#' Binary attributes are coded 0 and 1 and nominal attributes as one
#' indicator per level; their missing values are filled with the training
#' share of each level. The models also receive which values were
#' observed and the days since the first and the previous visit, and learn
#' only from observed values.
#'
#' @section Models:
#' `lstm()` and `feedforward()` hold the model and training settings passed
#' as `model`:
#' * `lstm()` (default) reads each participant's visits in time order and
#'   compresses them into one latent code per participant; the decoder
#'   reconstructs every visit from it.
#' * `feedforward()` learns each visit on its own, with the days since the
#'   participant's first visit as time input.
#'
#' Both are trained with the Huber loss for numeric and ordinal attributes by
#' default, the binary cross-entropy for binary and the cross-entropy over
#' the levels for nominal attributes.
#'
#' @param data Data frame with one row per participant and visit, see
#'   section Data.
#' @inheritParams shared-params
#' @param time Column with the visit date (`Date`) or study day (numeric).
#'   Required.
#' @param attributes Character vector of attributes to model; defaults to
#'   all numeric, logical and factor columns other than the identifiers and
#'   `time`.
#' @param skewed Optional character vector of positive, skewed numeric
#'   attributes, e.g. most laboratory values.
#' @param max_levels Largest number of levels of a nominal attribute.
#' @param model Model settings from `lstm()` (default) or `feedforward()`,
#'   see section Models.
#' @param n_runs Number of fits with different seeds to ensemble;
#'   `predict()` averages their predictions.
#' @param seed Optional random seed; run `r` of an ensemble uses
#'   `seed + r - 1`.
#' @param verbose Print training progress.
#'
#' @return `autoencoder()` returns an object of class `qtldeep_autoencoder`
#'   with the fitted `models` of all runs, `model_type`, `n_runs`, the data
#'   preparation (`prep`), `attributes`, the identifier columns (`keys`), the
#'   `time` column and a reference to the training data (`data_ref`, see
#'   [hsps_dataref]).
#'
#'   `predict()` returns a data frame with the identifier and time columns
#'   and one prediction column per attribute, ordered by participant and
#'   time, with predictions also where values are missing. Predictions are
#'   on the data scale; ordinal attributes get rank scores, binary
#'   attributes the probability of their second level, and nominal
#'   attributes the most likely level followed by one probability column
#'   per level, `<attribute>_<level>`.
#'
#'   `lstm()` and `feedforward()` return the settings as objects of class
#'   `qtldeep_lstm` or `qtldeep_feedforward`.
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
#'   # squared error for the count attribute, Huber for the others
#'   m_mse <- autoencoder(trial, time = "day",
#'                        attributes = sim$attributes$name,
#'                        model = lstm(epochs = 5, loss = c(count1 = "mse")),
#'                        seed = 1, verbose = FALSE)
#'   m_mse
#' }
#' @export
autoencoder <- function(data,
                        site_id = "site_id",
                        subject_id = "subject_id",
                        visit = "visit",
                        time,
                        attributes = NULL,
                        skewed = NULL,
                        max_levels = 7L,
                        model = lstm(),
                        n_runs = 1L,
                        seed = NULL,
                        verbose = TRUE) {
  # See ADR-0009, ADR-0011, ADR-0012, ADR-0014 and ADR-0016.
  if (missing(time)) {
    stop("`time` is required: the column with the visit date or study day.",
         call. = FALSE)
  }
  if (!inherits(model, "qtldeep_model")) {
    stop("`model` must be lstm() or feedforward().", call. = FALSE)
  }

  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  if (is.null(attributes)) {
    candidates <- vapply(data, function(x) {
      is.numeric(x) || is.logical(x) || is.factor(x)
    }, logical(1L))
    attributes <- setdiff(names(data)[candidates], c(unname(keys), time))
  }
  prep <- prep_fit(data, keys, time, attributes, skewed, max_levels)
  prepared <- prep_apply(prep, data)

  n_runs <- max(1L, as.integer(n_runs))
  model_type <- sub("qtldeep_", "", class(model)[1L])
  fitter <- if (model_type == "feedforward") ae_fit else lstm_ae_fit
  models <- vector("list", n_runs)
  for (r in seq_len(n_runs)) {
    if (verbose && n_runs > 1L) message("--- ensemble run ", r, "/", n_runs)
    run_seed <- if (!is.null(seed)) seed + r - 1L
    models[[r]] <- do.call(fitter, c(
      list(prepared = prepared, attributes = attributes, seed = run_seed,
           verbose = verbose),
      unclass(model)
    ))
  }

  validate_qtldeep_autoencoder(new_qtldeep_autoencoder(list(
    models = models,
    model_type = model_type,
    n_runs = n_runs,
    prep = prep,
    attributes = attributes,
    keys = keys,
    time = time,
    data_ref = data_ref(data, substitute(data),
                        c(unname(keys), time, attributes))
  )))
}

#' @rdname autoencoder
#' @param object,x A `qtldeep_autoencoder` object from `autoencoder()`.
#' @param newdata Data frame with the identifier, time and attribute columns
#'   used in `autoencoder()`. With [lstm()], participants may not have more
#'   visits than in the training data.
#' @param ... Unused.
#' @export
predict.qtldeep_autoencoder <- function(object, newdata, ...) {
  prep <- object$prep
  prepared <- prep_apply(prep, newdata)
  if (object$model_type == "lstm" &&
      any(prepared$lengths > prep$max_len)) {
    stop("`newdata` has participants with more visits than the model was ",
         "trained on (", prep$max_len, ").", call. = FALSE)
  }
  pred <- 0
  for (m in object$models) {
    pred_r <- if (object$model_type == "feedforward") {
      reconstruct(m, prepared)
    } else {
      do.call(rbind, reconstruct(m, prepared))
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
  cat("  model:", x$model_type, "| runs:", x$n_runs, "\n")
  cat("  attributes:", paste0(x$attributes, " (", x$prep$types, ")",
                              collapse = ", "), "\n")
  m <- x$models[[1L]]
  by_loss <- split(names(m$loss_map), m$loss_map)
  cat("  losses:", paste0(
    names(by_loss),
    ifelse(names(by_loss) == "huber",
           paste0(" (delta ", m$huber_delta, ")"), ""),
    " for ", vapply(by_loss, paste, character(1L), collapse = ", "),
    collapse = "; "
  ), "\n")
  cat("  data: ")
  print(x$data_ref)
  invisible(x)
}

#' @rdname qtldeep-classes
new_qtldeep_autoencoder <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_autoencoder")
}

#' @rdname qtldeep-classes
validate_qtldeep_autoencoder <- function(x) {
  check_fields(x, c("model_type", "models", "n_runs", "prep", "attributes",
                    "keys", "time", "data_ref"), "qtldeep_autoencoder")
  if (!inherits(x$data_ref, "hsps_dataref")) {
    stop("Invalid `qtldeep_autoencoder`: `data_ref` must be an ",
         "hsps_dataref.", call. = FALSE)
  }
  x
}
