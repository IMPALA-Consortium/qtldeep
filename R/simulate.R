#' Simulate a hierarchical clinical trial with injectable anomalies
#'
#' Generates a synthetic trial with a study/site/subject/visit hierarchy and a
#' mixture of continuous (AR(1) longitudinal), count (Poisson) and binary
#' (Bernoulli) attributes, modeled on real-world trial structures. A fraction
#' of sites can be made anomalous via under-reporting, over-reporting,
#' gradual drift or abrupt shifts, enabling benchmark evaluations.
#'
#' @param n_sites Number of investigator sites.
#' @param subjects_per_site Number of subjects enrolled per site.
#' @param n_visits Number of scheduled visits per subject.
#' @param p_cont,p_count,p_binary Number of continuous, count and binary
#'   attributes.
#' @param anomaly Anomaly pattern to inject: `"under"` (under-reporting of
#'   counts/binaries), `"over"` (over-reporting), `"drift"` (gradual temporal
#'   drift of continuous attributes), `"shift"` (abrupt level shift of
#'   continuous attributes) or `"none"`.
#' @param anomaly_fraction Fraction of sites that are anomalous.
#' @param effect_size Magnitude of the injected anomaly, in standard units.
#' @param rho Within-subject temporal correlation of continuous attributes.
#' @param seed Optional random seed.
#'
#' @return An object of class `qtldeep_sim`: a list with `data` (long-format
#'   data frame: `site_id`, `subject_id`, `visit`, then attribute columns),
#'   `site_labels` (named logical vector, `TRUE` = anomalous site),
#'   `attributes` (data frame of attribute names and types) and simulation
#'   parameters.
#' @export
simulate_trial <- function(n_sites = 20L,
                           subjects_per_site = 30L,
                           n_visits = 8L,
                           p_cont = 4L,
                           p_count = 1L,
                           p_binary = 1L,
                           anomaly = c("under", "over", "drift", "shift", "none"),
                           anomaly_fraction = 0.15,
                           effect_size = 2,
                           rho = 0.4,
                           seed = NULL) {
  anomaly <- match.arg(anomaly)
  if (!is.null(seed)) set.seed(seed)

  site_ids <- sprintf("S%03d", seq_len(n_sites))
  n_anom <- if (anomaly == "none") 0L else max(1L, round(n_sites * anomaly_fraction))
  anom_sites <- if (n_anom > 0L) sample(site_ids, n_anom) else character(0)

  cont_names <- paste0("cont", seq_len(p_cont))
  count_names <- paste0("count", seq_len(p_count))
  bin_names <- paste0("bin", seq_len(p_binary))
  lambda0 <- stats::runif(p_count, 1, 3)
  p0 <- stats::runif(p_binary, 0.05, 0.20)

  rows <- vector("list", n_sites * subjects_per_site)
  k <- 0L
  for (s in site_ids) {
    site_eff <- stats::rnorm(p_cont, 0, 0.3)
    site_count_eff <- stats::rnorm(p_count, 0, 0.2)
    is_anom <- s %in% anom_sites
    for (subj in seq_len(subjects_per_site)) {
      k <- k + 1L
      subj_eff <- stats::rnorm(p_cont, 0, 0.5)
      # Stationary AR(1) latent trajectory per continuous attribute: the
      # sqrt(1 - rho^2) innovation scaling keeps the marginal variance at 1
      # regardless of rho, so effect sizes stay comparable across settings.
      latent <- matrix(0, nrow = n_visits, ncol = p_cont)
      innov <- matrix(stats::rnorm(n_visits * p_cont), nrow = n_visits)
      latent[1L, ] <- innov[1L, ]
      if (n_visits > 1L) {
        for (t in 2L:n_visits) {
          latent[t, ] <- rho * latent[t - 1L, ] + sqrt(1 - rho^2) * innov[t, ]
        }
      }
      x_cont <- sweep(sweep(latent, 2L, site_eff, `+`), 2L, subj_eff, `+`)
      lam <- lambda0 * exp(site_count_eff)
      x_count <- sapply(seq_len(p_count), function(j) {
        stats::rpois(n_visits, lam[j])
      })
      x_bin <- sapply(seq_len(p_binary), function(j) {
        stats::rbinom(n_visits, 1L, p0[j])
      })
      # sapply simplifies to a vector when there is a single attribute.
      if (p_count == 1L) x_count <- matrix(x_count, ncol = 1L)
      if (p_binary == 1L) x_bin <- matrix(x_bin, ncol = 1L)

      # Anomalies are re-simulated with perturbed rates/probabilities rather
      # than deterministically transformed, so anomalous visits keep natural
      # sampling noise instead of being a noiseless scaling of normal data.
      if (is_anom) {
        if (anomaly == "under") {
          if (p_count > 0L) {
            x_count <- sapply(seq_len(p_count), function(j) {
              stats::rpois(n_visits, lam[j] * exp(-effect_size))
            })
            if (p_count == 1L) x_count <- matrix(x_count, ncol = 1L)
          }
          if (p_binary > 0L) {
            x_bin <- sapply(seq_len(p_binary), function(j) {
              stats::rbinom(n_visits, 1L, min(1, p0[j] * exp(-effect_size)))
            })
            if (p_binary == 1L) x_bin <- matrix(x_bin, ncol = 1L)
          }
        } else if (anomaly == "over") {
          if (p_count > 0L) {
            x_count <- sapply(seq_len(p_count), function(j) {
              stats::rpois(n_visits, lam[j] * exp(effect_size / 2))
            })
            if (p_count == 1L) x_count <- matrix(x_count, ncol = 1L)
          }
          if (p_binary > 0L) {
            x_bin <- sapply(seq_len(p_binary), function(j) {
              stats::rbinom(n_visits, 1L, min(1, p0[j] * exp(effect_size / 2)))
            })
            if (p_binary == 1L) x_bin <- matrix(x_bin, ncol = 1L)
          }
        } else if (anomaly == "drift" && p_cont > 0L) {
          trend <- effect_size * (seq_len(n_visits) - 1) / max(1, n_visits - 1)
          x_cont[, 1L] <- x_cont[, 1L] + trend
        } else if (anomaly == "shift" && p_cont > 0L) {
          x_cont[, 1L] <- x_cont[, 1L] + effect_size
        }
      }

      df <- data.frame(
        site_id = s,
        subject_id = sprintf("%s-%03d", s, subj),
        visit = seq_len(n_visits),
        x_cont, x_count, x_bin,
        stringsAsFactors = FALSE
      )
      names(df) <- c("site_id", "subject_id", "visit",
                     cont_names, count_names, bin_names)
      rows[[k]] <- df
    }
  }
  data <- do.call(rbind, rows)
  attr_df <- data.frame(
    name = c(cont_names, count_names, bin_names),
    type = c(rep("continuous", p_cont), rep("count", p_count),
             rep("binary", p_binary)),
    stringsAsFactors = FALSE
  )
  site_labels <- stats::setNames(site_ids %in% anom_sites, site_ids)
  validate_qtldeep_sim(new_qtldeep_sim(
    list(data = data, site_labels = site_labels, attributes = attr_df,
         anomaly = anomaly, anomaly_fraction = anomaly_fraction,
         effect_size = effect_size)
  ))
}

#' @export
print.qtldeep_sim <- function(x, ...) {
  cat("Simulated trial (qtldeep)\n")
  cat("  sites:", length(x$site_labels), " (", sum(x$site_labels),
      " anomalous: '", x$anomaly, "')\n", sep = "")
  cat("  subjects:", length(unique(x$data$subject_id)), "\n")
  cat("  visits:", nrow(x$data), "\n")
  cat("  attributes:", paste(x$attributes$name, collapse = ", "), "\n")
  invisible(x)
}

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

  seqs <- prep_sequences(data, attributes = attributes)
  site_scores <- list()

  for (m in methods) {
    if (verbose) message("--- method: ", m)
    if (m == "zscore") {
      obs <- do.call(rbind, seqs$x)
      pred <- matrix(0, nrow = nrow(obs), ncol = ncol(obs))
      vs <- deviation_scores_visit(obs, pred, directions = directions,
                                   weight = "variance")
      site_scores[[m]] <- simulate_site_scores(vs, seqs)
    } else if (m == "ae") {
      x <- do.call(rbind, seqs$x)
      args <- utils::modifyList(
        list(x = x, latent_dim = 8L, hidden = c(32L, 16L), epochs = 30L,
             verbose = verbose),
        model_args$ae %||% list()
      )
      fit <- do.call(ae_fit, args)
      pred <- reconstruct(fit, x)
      vs <- deviation_scores_visit(x, pred, directions = directions,
                                   weight = "variance")
      site_scores[[m]] <- simulate_site_scores(vs, seqs)
    } else if (m == "lstm_ae") {
      args <- utils::modifyList(
        list(seqs = seqs, latent_dim = 12L, hidden_dim = 24L, epochs = 30L,
             verbose = verbose),
        model_args$lstm_ae %||% list()
      )
      fit <- do.call(lstm_ae_fit, args)
      recon <- reconstruct(fit, seqs)
      obs <- do.call(rbind, seqs$x)
      pred <- do.call(rbind, recon)
      vs <- deviation_scores_visit(obs, pred, directions = directions,
                                   weight = "variance")
      site_scores[[m]] <- simulate_site_scores(vs, seqs)
    } else {
      stop("Unknown method '", m, "'.")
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
#' Rolls visit scores up to sites with plain means at both levels, so
#' benchmarks compare scoring quality rather than aggregation tuning.
#'
#' @param vs A `hsps_visitscores` object.
#' @param seqs The `qtldeep_seqs` object the scores were computed from.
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
