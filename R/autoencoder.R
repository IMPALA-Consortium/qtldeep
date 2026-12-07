#' Fit an autoencoder to long-format trial data
#'
#' Prepares per-subject sequences, normalizes the attributes and fits a
#' feed-forward or LSTM autoencoder, optionally as an ensemble of `n_runs`
#' fits. The result is a model only: [predict()] returns reconstructions on
#' the data scale and [score()] scores them with [hsps()].
#'
#' @param data Long-format data frame with one row per visit.
#' @inheritParams shared-params
#' @param attributes Character vector of numeric attributes to model;
#'   defaults to all numeric columns other than the identifiers.
#' @param model `"lstm_ae"` (default, captures within-subject temporal
#'   dependencies) or `"ae"` (feed-forward, visits independent).
#' @param model_args Named list of extra arguments passed to [ae_fit()] or
#'   [lstm_ae_fit()].
#' @param n_runs Number of model fits (with different seeds) to ensemble;
#'   [predict()] averages their reconstructions.
#' @param seed Optional base random seed; run `r` uses `seed + r - 1`.
#' @param normalize Z-score normalize attributes before modeling.
#' @param verbose Print progress.
#'
#' @return An object of class `qtldeep_autoencoder` with the fitted `models`
#'   of all runs, `model_type`, `n_runs`, the normalization parameters
#'   (`prep`), `attributes`, the identifier columns (`keys`) and a reference
#'   to the training data (`data_ref`, see [hsps_dataref]).
#' @export
autoencoder <- function(data,
                        site_id = "site_id",
                        subject_id = "subject_id",
                        visit = "visit",
                        attributes = NULL,
                        model = c("lstm_ae", "ae"),
                        model_args = list(),
                        n_runs = 1L,
                        seed = NULL,
                        normalize = TRUE,
                        verbose = TRUE) {
  model <- match.arg(model)
  if (!is.null(model_args$loss) && any(model_args$loss != "mse")) {
    warning("Non-MSE losses return link-scale reconstructions; residuals ",
            "are not on the data scale.", call. = FALSE)
  }

  seqs <- prep_sequences(data, site_id = site_id, subject_id = subject_id,
                         visit = visit, attributes = attributes,
                         normalize = normalize)
  attributes <- seqs$attributes
  x <- do.call(rbind, seqs$x)

  n_runs <- max(1L, as.integer(n_runs))
  fits <- vector("list", n_runs)
  for (r in seq_len(n_runs)) {
    if (verbose && n_runs > 1L) message("--- ensemble run ", r, "/", n_runs)
    run_args <- model_args
    if (!is.null(seed) && is.null(run_args$seed)) {
      run_args$seed <- seed + r - 1L
    }
    fits[[r]] <- if (model == "ae") {
      do.call(ae_fit, utils::modifyList(list(x = x, verbose = verbose),
                                        run_args))
    } else {
      do.call(lstm_ae_fit,
              utils::modifyList(list(seqs = seqs, verbose = verbose),
                                run_args))
    }
  }

  keys <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  validate_qtldeep_autoencoder(new_qtldeep_autoencoder(list(
    models = fits,
    model_type = model,
    n_runs = n_runs,
    prep = list(center = seqs$center, scale = seqs$scale,
                max_len = seqs$max_len),
    attributes = attributes,
    keys = keys,
    data_ref = data_ref(data, substitute(data),
                        c(unname(keys), attributes))
  )))
}

#' Predictions of a fitted autoencoder
#'
#' `newdata` is normalized with the stored centre and scale, reconstructed by
#' every run's model, averaged and returned on the data scale.
#'
#' @param object A `qtldeep_autoencoder` object from [autoencoder()].
#' @param newdata Long-format data frame with the identifier and attribute
#'   columns used in [autoencoder()].
#' @param ... Unused.
#'
#' @return A data frame with the identifier columns and one prediction column
#'   per attribute, ordered by subject and visit.
#' @export
predict.qtldeep_autoencoder <- function(object, newdata, ...) {
  keys <- object$keys
  attributes <- object$attributes
  missing_cols <- setdiff(c(unname(keys), attributes), names(newdata))
  if (length(missing_cols) > 0L) {
    stop("`newdata` is missing columns: ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  nd <- newdata[order(newdata[[keys[["subject_id"]]]],
                      newdata[[keys[["visit"]]]]), , drop = FALSE]
  x <- as.matrix(nd[, attributes, drop = FALSE])
  storage.mode(x) <- "numeric"
  prep <- object$prep
  subjects <- nd[[keys[["subject_id"]]]]
  if (object$model_type == "lstm_ae" && any(table(subjects) > prep$max_len)) {
    stop("`newdata` has subjects with more visits than the model was ",
         "trained on (", prep$max_len, ").", call. = FALSE)
  }
  xs <- sweep(sweep(x, 2L, prep$center, `-`), 2L, prep$scale, `/`)
  xs[!is.finite(xs)] <- 0
  groups <- split(seq_len(nrow(x)), subjects)
  pred <- 0
  for (fit in object$models) {
    pred_r <- if (object$model_type == "ae") {
      reconstruct(fit, xs)
    } else {
      # reconstruct() normalizes list input with the model's stored scale.
      seqs <- lapply(groups, function(i) x[i, , drop = FALSE])
      do.call(rbind, reconstruct(fit, seqs))
    }
    pred <- pred + pred_r / length(object$models)
  }
  pred <- sweep(sweep(pred, 2L, prep$scale, `*`), 2L, prep$center, `+`)
  colnames(pred) <- attributes
  out <- cbind(nd[, unname(keys), drop = FALSE], as.data.frame(pred))
  rownames(out) <- NULL
  out
}

#' @export
print.qtldeep_autoencoder <- function(x, ...) {
  cat("qtldeep autoencoder\n")
  cat("  model:", x$model_type, "| runs:", x$n_runs, "\n")
  cat("  attributes:", paste(x$attributes, collapse = ", "), "\n")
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
                    "keys", "data_ref"), "qtldeep_autoencoder")
  if (!inherits(x$data_ref, "hsps_dataref")) {
    stop("Invalid `qtldeep_autoencoder`: `data_ref` must be an ",
         "hsps_dataref.", call. = FALSE)
  }
  x
}
