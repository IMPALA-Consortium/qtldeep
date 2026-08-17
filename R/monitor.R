#' End-to-end hierarchical anomaly monitoring pipeline
#'
#' Runs the full framework on long-format trial data: prepares per-subject
#' sequences, fits a feed-forward or LSTM autoencoder, computes visit-level
#' deviation scores from the reconstruction residuals (Equations 1-3),
#' aggregates them to patient and site levels (Equations 4-5), calibrates the
#' alert threshold (Equations 6-7) and flags anomalous sites (Equation 8).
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
#' @param g1 Patient-level aggregation operator (Equation 4).
#' @param g2 Site-level aggregation operator (Equation 5); if `NULL`, chosen
#'   automatically per site size via [recommend_g2()] using the median
#'   enrollment.
#' @param trim Trim fraction when `g2 = "trimmed"`.
#' @param q Target upper-tail probability for the alert threshold; tuned by
#'   cross-validation when `labels` are supplied and `q = NULL`.
#' @param labels Optional named logical/0-1 vector of true site labels for
#'   tuning `q*`.
#' @param metric Criterion used to tune `q*`.
#' @param folds Cross-validation folds for tuning.
#' @param model_args Named list of extra arguments passed to [ae_fit()] or
#'   [lstm_ae_fit()].
#' @param n_runs Number of model fits (with different seeds) to ensemble.
#'   Autoencoder anomaly rankings can vary between training runs; ensembling
#'   averages rank-transformed visit scores across runs for more stable
#'   detection. Use 1 for a single fit.
#' @param seed Optional base random seed; run `r` uses `seed + r - 1`.
#' @param normalize Z-score normalize attributes before modeling.
#' @param verbose Print progress.
#'
#' @return An object of class `qtldeep_monitor` containing the visit-level
#'   data with scores and attribute contributions, patient- and site-level
#'   scores, the calibrated threshold, site flags, and the fitted model.
#'   Supports [drill_down()] for flagged sites and `print`/`plot` methods.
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
  weight <- match.arg(weight)
  g1 <- match.arg(g1)
  metric <- match.arg(metric)

  seqs <- prep_sequences(data, site_id = site_id, subject_id = subject_id,
                         visit = visit, attributes = attributes,
                         normalize = normalize)
  attributes <- seqs$attributes

  x <- do.call(rbind, seqs$x)
  # Ensemble across independent fits: autoencoder anomaly rankings can be
  # unstable when anomalous records contaminate training (the model can learn
  # to reconstruct them well, inverting the ranking). Averaging
  # rank-transformed scores across seeds makes the final ranking robust.
  n_runs <- max(1L, as.integer(n_runs))
  run_vs <- vector("list", n_runs)
  fit <- NULL
  for (r in seq_len(n_runs)) {
    if (verbose && n_runs > 1L) message("--- ensemble run ", r, "/", n_runs)
    run_args <- model_args
    if (!is.null(seed) && is.null(run_args$seed)) {
      run_args$seed <- seed + r - 1L
    }
    if (model == "ae") {
      fit <- do.call(ae_fit, utils::modifyList(list(x = x, verbose = verbose),
                                               run_args))
      pred <- reconstruct(fit, x)
    } else {
      fit <- do.call(lstm_ae_fit,
                     utils::modifyList(list(seqs = seqs, verbose = verbose),
                                       run_args))
      recon <- reconstruct(fit, seqs)
      pred <- do.call(rbind, recon)
    }
    run_vs[[r]] <- deviation_scores_visit(x, pred, directions = directions,
                                          weight = weight, top_k = top_k)
  }

  if (n_runs == 1L) {
    vs <- run_vs[[1L]]
  } else {
    # Rank-averaging puts runs on a common [0, 1] scale before combining;
    # raw-score averaging would let one high-variance run dominate.
    n_vis <- length(run_vs[[1L]]$score)
    rank_mat <- vapply(run_vs, function(v) rank(v$score) / n_vis,
                       numeric(n_vis))
    # Contributions stay roughly additive after dividing by each run's mean
    # score, so drill-down attribution still reflects relative importance.
    scale_r <- vapply(run_vs, function(v) mean(v$score), numeric(1L))
    contrib <- Reduce(`+`, lapply(seq_len(n_runs), function(r) {
      run_vs[[r]]$contributions / scale_r[r]
    })) / n_runs
    vs <- run_vs[[1L]]
    vs$score <- rowMeans(rank_mat)
    vs$contributions <- contrib
  }

  ids <- seqs$ids
  # Must reproduce the subject/visit ordering used by prep_sequences() so
  # visit values line up with the stacked score vector.
  data_sorted <- data[order(data[[subject_id]], data[[visit]]), , drop = FALSE]
  visit_vals <- split(data_sorted[[visit]], data_sorted[[subject_id]])
  visit_vec <- unlist(visit_vals[ids$subject_id], use.names = FALSE)

  visit_df <- data.frame(
    site_id = rep(ids$site_id, times = seqs$lengths),
    patient_id = rep(ids$subject_id, times = seqs$lengths),
    visit = visit_vec,
    score = vs$score,
    stringsAsFactors = FALSE
  )
  contrib <- vs$contributions
  colnames(contrib) <- paste0("contrib_", colnames(contrib))
  visit_df <- cbind(visit_df, as.data.frame(contrib))

  pat <- aggregate_patient(visit_df, g1 = g1)
  pat$site_id <- ids$site_id[match(pat$patient_id, ids$subject_id)]

  if (is.null(g2)) {
    # Modal recommendation across sites; a single g2 must be chosen because
    # E_site values must be comparable for the shared ECDF threshold.
    g2_site <- recommend_g2(as.integer(table(pat$site_id)))
    g2 <- names(which.max(table(g2_site)))
    if (verbose) message("Auto-selected g2 = '", g2, "' from site sizes.")
  } else {
    g2 <- match.arg(g2, c("mean", "trimmed", "median"))
  }
  site <- aggregate_site(pat, g2 = g2, trim = trim)

  score_vec <- stats::setNames(site$E_site, site$site_id)
  thr <- calibrate_threshold(score_vec, q = q, labels = labels,
                             metric = metric, folds = folds)
  flags <- flag_sites(site, thr)

  dir_vec <- stats::setNames(rep_len(directions, length(attributes)),
                             attributes)
  structure(
    list(visit_data = visit_df,
         patient_scores = pat,
         site_scores = site,
         threshold = thr,
         flags = flags,
         directions = dir_vec,
         g1 = g1, g2 = g2,
         model_type = model,
         model = fit,
         attributes = attributes,
         seqs = seqs),
    class = "qtldeep_monitor"
  )
}

#' @export
print.qtldeep_monitor <- function(x, ...) {
  cat("qtldeep monitor\n")
  cat("  model:", x$model_type, "| g1:", x$g1, "| g2:", x$g2, "\n")
  cat("  sites:", nrow(x$site_scores), "| patients:",
      nrow(x$patient_scores), "| visits:", nrow(x$visit_data), "\n")
  cat("  threshold alpha:", signif(x$threshold$alpha, 4),
      " (q =", x$threshold$q, ")\n")
  n_flag <- sum(x$flags$flagged)
  cat("  flagged sites:", n_flag, "\n")
  if (n_flag > 0) {
    flagged <- x$flags[x$flags$flagged, , drop = FALSE]
    for (i in seq_len(nrow(flagged))) {
      cat("   - ", flagged$site_id[i], " (score ",
          signif(flagged$score[i], 4), ")\n", sep = "")
    }
  }
  invisible(x)
}

#' @export
plot.qtldeep_monitor <- function(x, ...) {
  ss <- x$site_scores
  ss <- ss[order(ss$E_site), , drop = FALSE]
  flagged <- x$flags$flagged[match(ss$site_id, x$flags$site_id)]
  cols <- ifelse(flagged, "firebrick", "steelblue")
  graphics::dotchart(
    ss$E_site,
    labels = ss$site_id,
    groups = NULL,
    color = cols,
    pch = 19,
    xlab = "Site-level deviation score",
    main = "qtldeep site monitoring"
  )
  graphics::abline(v = x$threshold$alpha, lty = 2, col = "firebrick")
  graphics::legend("bottomright",
                   legend = c("flagged", "not flagged", "threshold"),
                   col = c("firebrick", "steelblue", "firebrick"),
                   pch = c(19, 19, NA), lty = c(NA, NA, 2), bty = "n")
  invisible(x)
}
