#' End-to-end hierarchical anomaly monitoring pipeline
#'
#' Runs the full framework on long-format trial data: prepares per-subject
#' sequences, fits a feed-forward or LSTM autoencoder, and scores its
#' reconstructions with [hsps()]: visit-level deviation scores
#' (Equations 1-3), funnel z-scores per site and per attribute, and the
#' paper's ECDF aggregation and threshold (Equations 4-8).
#'
#' @param data Long-format data frame with one row per visit.
#' @param site_id,subject_id,visit Names of the hierarchy columns.
#' @param attributes Character vector of numeric attributes to monitor;
#'   defaults to all numeric columns other than the identifiers.
#' @param model Prediction model supplying the reconstructions: `"lstm_ae"`
#'   (default, captures within-subject temporal dependencies) or `"ae"`.
#' @param directions Per-attribute risk directions (`"two-sided"`, `"under"`
#'   or `"over"`); recycled.
#' @param weight Deviation-score weighting: `"identity"`, `"variance"` or
#'   `"mahalanobis"`.
#' @param top_k Optional mean-of-top-k scoring (see
#'   [deviation_scores_visit()]).
#' @param score Site-level scoring method that drives `flags`: `"funnel"`
#'   (z-scores corrected for site exposure) or `"ecdf"` (empirical quantile
#'   threshold). Both are always computed; see [hsps()].
#' @param thresholds Funnel z-score cut-offs, see [flag_z()].
#' @param exposure Funnel unit: `"visits"` or `"patients"`.
#' @param transform Transformation of deviation scores before the funnel.
#' @param g1 Patient-level aggregation operator (Equation 4), ECDF scoring.
#' @param g2 Site-level aggregation operator (Equation 5), ECDF scoring; if
#'   `NULL`, chosen from site sizes via [recommend_g2()].
#' @param trim Trim fraction when `g2 = "trimmed"`.
#' @param q Target upper-tail probability for the ECDF threshold; tuned by
#'   cross-validation when `labels` are supplied and `q = NULL`.
#' @param labels Optional named logical/0-1 vector of true site labels for
#'   tuning `q*`.
#' @param metric Criterion used to tune `q*`.
#' @param folds Cross-validation folds for tuning.
#' @param model_args Named list of extra arguments passed to [ae_fit()] or
#'   [lstm_ae_fit()].
#' @param n_runs Number of model fits (with different seeds) to ensemble.
#'   Reconstructions are averaged across runs before scoring, which keeps
#'   scores on the deviation scale.
#' @param seed Optional base random seed; run `r` uses `seed + r - 1`.
#' @param normalize Z-score normalize attributes before modeling.
#' @param verbose Print progress.
#'
#' @return An object of class `c("qtldeep_monitor", "hsps")`: the
#'   [hsps()] output plus the fitted models of all runs and the
#'   normalization parameters (`prep`), so [predict()] reproduces the
#'   predictions. The data is referenced, not stored, see [hsps_dataref].
#'   Supports [inspect()], [visit_scores()], [plot.hsps()], whose plots of
#'   expected values use [predict()] automatically, and `print`.
#' @export
monitor <- function(data,
                    site_id = "site_id",
                    subject_id = "subject_id",
                    visit = "visit",
                    attributes = NULL,
                    model = c("lstm_ae", "ae"),
                    directions = "two-sided",
                    weight = c("identity", "variance", "mahalanobis"),
                    top_k = NULL,
                    score = c("funnel", "ecdf"),
                    thresholds = c(-3, -2, 2, 3),
                    exposure = c("visits", "patients"),
                    transform = c("log1p", "log", "none"),
                    g1 = c("mean", "median", "sum", "max"),
                    g2 = NULL,
                    trim = 0.10,
                    q = NULL,
                    labels = NULL,
                    metric = c("f1", "precision", "recall"),
                    folds = 5L,
                    model_args = list(),
                    n_runs = 1L,
                    seed = NULL,
                    normalize = TRUE,
                    verbose = TRUE) {
  model <- match.arg(model)
  score <- match.arg(score)
  if (score == "funnel" && !is.null(model_args$loss) &&
      any(model_args$loss != "mse")) {
    warning("Non-MSE losses return link-scale reconstructions; signed ",
            "residuals and funnel z-scores are not on the data scale.",
            call. = FALSE)
  }

  seqs <- prep_sequences(data, site_id = site_id, subject_id = subject_id,
                         visit = visit, attributes = attributes,
                         normalize = normalize)
  attributes <- seqs$attributes
  x <- do.call(rbind, seqs$x)

  n_runs <- max(1L, as.integer(n_runs))
  pred <- 0
  fits <- vector("list", n_runs)
  for (r in seq_len(n_runs)) {
    if (verbose && n_runs > 1L) message("--- ensemble run ", r, "/", n_runs)
    run_args <- model_args
    if (!is.null(seed) && is.null(run_args$seed)) {
      run_args$seed <- seed + r - 1L
    }
    if (model == "ae") {
      fit <- do.call(ae_fit, utils::modifyList(list(x = x, verbose = verbose),
                                               run_args))
      pred_r <- reconstruct(fit, x)
    } else {
      fit <- do.call(lstm_ae_fit,
                     utils::modifyList(list(seqs = seqs, verbose = verbose),
                                       run_args))
      pred_r <- do.call(rbind, reconstruct(fit, seqs))
    }
    pred <- pred + pred_r / n_runs
    fits[[r]] <- fit
  }
  colnames(pred) <- colnames(x) <- attributes

  # Must reproduce prep_sequences() ordering so rows line up with `x`.
  ids <- seqs$ids
  data_sorted <- data[order(data[[subject_id]], data[[visit]]), , drop = FALSE]
  visit_vals <- split(data_sorted[[visit]], data_sorted[[subject_id]])
  keys <- data.frame(
    site_id = rep(ids$site_id, times = seqs$lengths),
    subject_id = rep(ids$subject_id, times = seqs$lengths),
    visit = unlist(visit_vals[ids$subject_id], use.names = FALSE),
    stringsAsFactors = FALSE
  )

  unscale <- function(m) {
    sweep(sweep(m, 2L, seqs$scale, `*`), 2L, seqs$center, `+`)
  }
  res <- hsps(
    cbind(keys, as.data.frame(unscale(x))),
    cbind(keys, as.data.frame(unscale(pred))),
    attributes = attributes, directions = directions, weight = weight,
    top_k = top_k, score = score, thresholds = thresholds,
    exposure = exposure, transform = transform, standardize = normalize,
    g1 = g1, g2 = g2, trim = trim, q = q, labels = labels, metric = metric,
    folds = folds
  )
  key_cols <- c(site_id = site_id, subject_id = subject_id, visit = visit)
  res$params$keys <- key_cols
  res$data_ref <- data_ref(data, substitute(data),
                           c(unname(key_cols), attributes))
  res$model_type <- model
  res$models <- fits
  res$n_runs <- n_runs
  res$prep <- list(center = seqs$center, scale = seqs$scale,
                   max_len = seqs$max_len)
  validate_qtldeep_monitor(new_qtldeep_monitor(unclass(res)))
}

#' Predictions of a fitted monitor
#'
#' Reproduces the reconstructions used for scoring: `newdata` is normalized
#' with the stored centre and scale, reconstructed by every run's model,
#' averaged and returned on the data scale.
#'
#' @param object A `qtldeep_monitor` object from [monitor()].
#' @param newdata Long-format data frame with the identifier and attribute
#'   columns used in [monitor()].
#' @param ... Unused.
#'
#' @return A data frame with the identifier columns and one prediction column
#'   per attribute, ordered by subject and visit.
#' @export
predict.qtldeep_monitor <- function(object, newdata, ...) {
  keys <- object$params$keys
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
print.qtldeep_monitor <- function(x, ...) {
  cat("qtldeep monitor\n")
  cat("  model:", x$model_type, "| runs:", x$n_runs, "\n")
  NextMethod()
}
