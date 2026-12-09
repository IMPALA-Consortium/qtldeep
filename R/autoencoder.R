#' Fit an autoencoder to trial data
#'
#' Prepares the data (see below), builds per-participant sequences and fits a
#' feed-forward or LSTM autoencoder, optionally as an ensemble of `n_runs`
#' fits. The result is a model only: [predict()] returns reconstructions on
#' the data scale and [score()] scores them with [hsps()].
#'
#' The data needs one row per participant and visit that took place, with
#' the visit date or study day in `time` (see ADR-0009). Visits are ordered by
#' `time`; the visit identifier does not have to encode order. Attributes of
#' type `"skewed"` are log-transformed, and all attributes are standardized
#' with parameters learned from `data` and reused for new data (see
#' ADR-0011). Missing values are filled with the training mean; the models
#' also receive which values were observed and the time since the first and
#' the previous visit, and learn only from observed values (see ADR-0012).
#'
#' @param data Data frame with one row per participant and visit.
#' @inheritParams shared-params
#' @param time Column with the visit date (`Date`) or study day (numeric).
#' @param attributes Character vector of numeric attributes to model;
#'   defaults to all numeric columns other than the identifiers and `time`.
#' @param types Named character vector of data types, `"continuous"` or
#'   `"skewed"` (positive and skewed, e.g. most laboratory values);
#'   attributes not named are continuous.
#' @param model `"lstm_ae"` (default, captures within-subject temporal
#'   dependencies) or `"ae"` (feed-forward, visits independent).
#' @param model_args Named list of extra arguments passed to [ae_fit()] or
#'   [lstm_ae_fit()], e.g. `epochs`. The reconstruction loss is the Huber
#'   loss with threshold 1 on the standardized scale; set `loss = "mse"` for
#'   squared error, a vector named by attribute such as
#'   `loss = c(alt = "mse")` to override single attributes, and
#'   `huber_delta` for the threshold. See ADR-0014.
#' @param n_runs Number of model fits (with different seeds) to ensemble;
#'   [predict()] averages their reconstructions.
#' @param seed Optional base random seed; run `r` uses `seed + r - 1`.
#' @param verbose Print progress.
#'
#' @return An object of class `qtldeep_autoencoder` with the fitted `models`
#'   of all runs, `model_type`, `n_runs`, the data preparation (`prep`),
#'   `attributes`, the identifier columns (`keys`), the `time` column and a
#'   reference to the training data (`data_ref`, see [hsps_dataref]).
#' @export
autoencoder <- function(data,
                        site_id = "site_id",
                        subject_id = "subject_id",
                        visit = "visit",
                        time,
                        attributes = NULL,
                        types = NULL,
                        model = c("lstm_ae", "ae"),
                        model_args = list(),
                        n_runs = 1L,
                        seed = NULL,
                        verbose = TRUE) {
  if (missing(time)) {
    stop("`time` is required: the column with the visit date or study day.",
         call. = FALSE)
  }
  model <- match.arg(model)

  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  if (is.null(attributes)) {
    numeric_cols <- names(data)[vapply(data, is.numeric, logical(1L))]
    attributes <- setdiff(numeric_cols, c(unname(keys), time))
  }
  prep <- prep_fit(data, keys, time, attributes, types)
  prepared <- prep_apply(prep, data)

  n_runs <- max(1L, as.integer(n_runs))
  fits <- vector("list", n_runs)
  for (r in seq_len(n_runs)) {
    if (verbose && n_runs > 1L) message("--- ensemble run ", r, "/", n_runs)
    run_args <- model_args
    if (!is.null(seed) && is.null(run_args$seed)) {
      run_args$seed <- seed + r - 1L
    }
    fitter <- if (model == "ae") ae_fit else lstm_ae_fit
    fits[[r]] <- do.call(fitter, utils::modifyList(
      list(prepared = prepared, attributes = attributes, verbose = verbose),
      run_args
    ))
  }

  validate_qtldeep_autoencoder(new_qtldeep_autoencoder(list(
    models = fits,
    model_type = model,
    n_runs = n_runs,
    prep = prep,
    attributes = attributes,
    keys = keys,
    time = time,
    data_ref = data_ref(data, substitute(data),
                        c(unname(keys), time, attributes))
  )))
}

#' Predictions of a fitted autoencoder
#'
#' `newdata` is prepared with the stored data preparation, reconstructed by
#' every run's model, averaged and returned on the data scale.
#'
#' @param object A `qtldeep_autoencoder` object from [autoencoder()].
#' @param newdata Data frame with the identifier, time and attribute columns
#'   used in [autoencoder()].
#' @param ... Unused.
#'
#' @return A data frame with the identifier and time columns and one
#'   prediction column per attribute, ordered by participant and time, with
#'   predictions also for missing values.
#' @export
predict.qtldeep_autoencoder <- function(object, newdata, ...) {
  prep <- object$prep
  prepared <- prep_apply(prep, newdata)
  if (object$model_type == "lstm_ae" &&
      any(prepared$lengths > prep$max_len)) {
    stop("`newdata` has participants with more visits than the model was ",
         "trained on (", prep$max_len, ").", call. = FALSE)
  }
  pred <- 0
  for (fit in object$models) {
    pred_r <- if (object$model_type == "ae") {
      reconstruct(fit, prepared)
    } else {
      do.call(rbind, reconstruct(fit, prepared))
    }
    pred <- pred + pred_r / length(object$models)
  }
  pred <- prep_inverse(prep, pred)
  cols <- c(unname(object$keys), object$time)
  out <- cbind(prepared$data[, cols, drop = FALSE], as.data.frame(pred))
  rownames(out) <- NULL
  out
}

#' @export
print.qtldeep_autoencoder <- function(x, ...) {
  cat("qtldeep autoencoder\n")
  cat("  model:", x$model_type, "| runs:", x$n_runs, "\n")
  cat("  attributes:", paste(x$attributes, collapse = ", "), "\n")
  fit <- x$models[[1L]]
  by_loss <- split(names(fit$loss_map), fit$loss_map)
  cat("  losses:", paste0(
    names(by_loss),
    ifelse(names(by_loss) == "huber",
           paste0(" (delta ", fit$huber_delta, ")"), ""),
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
