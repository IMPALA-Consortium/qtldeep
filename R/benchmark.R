#' Benchmark anomaly-detection methods on a simulated trial
#'
#' Fits each requested method to the simulated data, computes site-level
#' deviation scores, and evaluates discrimination against the true site
#' labels (AUC) plus precision, recall and F1 at the empirical `q`-quantile
#' threshold.
#'
#' @param sim A `qtldeep_sim` object from [simulate_trial()].
#' @param methods Character vector: `"lstm_ae"`, `"ae"` and/or `"zscore"`
#'   (a parametric-style baseline using global z-scores).
#' @param q Upper-tail probability used for flagging.
#' @param directions Per-attribute risk directions passed to
#'   [deviation_scores_visit()]; use `"under"`/`"over"` for attributes with a
#'   one-sided reporting risk (recycled).
#' @param model_args Named list of extra arguments passed to [ae_fit()] and
#'   [lstm_ae_fit()] (elements `ae` and `lstm_ae`).
#' @param verbose Print progress.
#'
#' @return A data frame with one row per method and columns `auc`,
#'   `precision`, `recall`, `f1`.
#' @export
benchmark <- function(sim,
                      methods = c("lstm_ae", "ae", "zscore"),
                      q = 0.9,
                      directions = "two-sided",
                      model_args = list(),
                      verbose = TRUE) {
  stopifnot(inherits(sim, "qtldeep_sim"))
  data <- sim$data
  labels <- sim$site_labels
  attributes <- sim$attributes$name

  keys <- c(site_id = "site_id", subject_id = "subject_id", visit = "visit")
  prepared <- prep_apply(prep_fit(data, keys, "day", attributes), data)
  # Binary outputs are logits; observations are coded 0 and 1.
  is_binary <- prepared$types[prepared$columns] == "binary"
  site_scores <- list()

  for (method in methods) {
    if (verbose) message("--- method: ", method)
    if (method == "zscore") {
      obs <- prepared$rows
      pred <- matrix(colMeans(obs), nrow = nrow(obs), ncol = ncol(obs),
                     byrow = TRUE)
      vs <- deviation_scores_visit(obs, pred, directions = directions)
      site_scores[[method]] <- simulate_site_scores(vs, prepared)
    } else if (method == "ae") {
      args <- utils::modifyList(
        list(prepared = prepared, attributes = attributes, latent_dim = 8L,
             hidden = c(32L, 16L), epochs = 30L, verbose = verbose),
        model_args$ae %||% list()
      )
      m <- do.call(ae_fit, args)
      pred <- reconstruct(m, prepared)
      pred[, is_binary] <- stats::plogis(pred[, is_binary])
      vs <- deviation_scores_visit(prepared$rows, pred,
                                   directions = directions)
      site_scores[[method]] <- simulate_site_scores(vs, prepared)
    } else if (method == "lstm_ae") {
      args <- utils::modifyList(
        list(prepared = prepared, attributes = attributes,
             latent_dim = 12L, hidden_dim = 24L, epochs = 30L,
             verbose = verbose),
        model_args$lstm_ae %||% list()
      )
      m <- do.call(lstm_ae_fit, args)
      recon <- reconstruct(m, prepared)
      obs <- prepared$rows
      pred <- do.call(rbind, recon)
      pred[, is_binary] <- stats::plogis(pred[, is_binary])
      vs <- deviation_scores_visit(obs, pred, directions = directions)
      site_scores[[method]] <- simulate_site_scores(vs, prepared)
    } else {
      stop("Unknown method '", method, "'.")
    }
  }

  out <- lapply(site_scores, function(ss) {
    scores <- ss$E_site
    truth <- as.integer(labels[ss$site_id])
    alpha <- stats::quantile(scores, probs = q, type = 1)
    pred <- as.integer(scores > alpha)
    c(auc = compute_auc(scores, truth), classification_metrics(pred, truth))
  })
  res <- do.call(rbind, out)
  data.frame(
    method = rownames(res),
    auc = res[, "auc"],
    precision = res[, "precision"],
    recall = res[, "recall"],
    f1 = res[, "f1"],
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' Site scores for benchmarking
#'
#' Rolls visit deviation scores up to sites with plain means at both levels,
#' so benchmarks compare scoring quality rather than aggregation tuning.
#'
#' @param vs A `hsps_visit_deviation_scores` object.
#' @param seqs Prepared data from [prep_apply()] the scores were computed
#'   from.
#' @return Site-level scores from [aggregate_site()].
#' @keywords internal
simulate_site_scores <- function(vs, seqs) {
  ids <- seqs$ids
  visit_df <- data.frame(
    site_id = rep(ids$site_id, times = seqs$lengths),
    patient_id = rep(ids$subject_id, times = seqs$lengths),
    score = vs$score,
    stringsAsFactors = FALSE
  )
  pat <- aggregate_patient(visit_df, g1 = "mean")
  site_map <- ids$site_id[match(pat$patient_id, ids$subject_id)]
  pat$site_id <- site_map
  aggregate_site(pat, g2 = "mean", score_col = "E_patient")
}
