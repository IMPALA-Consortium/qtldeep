#' Simulate a hierarchical clinical trial with injectable anomalies
#'
#' Generates a synthetic trial with a study/site/subject/visit hierarchy and a
#' mixture of continuous (AR(1) longitudinal), count (Poisson events per
#' visit, given per visit or cumulatively per subject) and binary
#' (Bernoulli, logical) attributes, modeled on real-world trial structures.
#' A fraction
#' of sites can be made anomalous via under-reporting, over-reporting,
#' gradual drift or abrupt shifts, enabling benchmark evaluations.
#'
#' @param n_sites Number of investigator sites.
#' @param subjects_per_site Number of subjects enrolled per site: one number
#'   for all sites or one per site.
#' @param n_visits Number of scheduled visits per subject.
#' @param p_cont,p_count,p_binary Number of continuous, count and binary
#'   attributes.
#' @param anomaly Anomaly pattern to inject: `"under"` (under-reporting of
#'   counts/binaries), `"over"` (over-reporting), `"drift"` (gradual temporal
#'   drift of continuous attributes), `"shift"` (abrupt level shift of
#'   continuous attributes) or `"none"`. The following patterns make the
#'   first continuous attribute wrong but plausible, keeping its
#'   distribution: `"swap"` (values swapped between the participants of a
#'   site at each visit), `"permute"` (a participant's visits permuted),
#'   `"resample"` (values drawn from the study distribution) and
#'   `"repeat_first"` (the first value repeated at all visits).
#' @param anomaly_fraction Fraction of sites that are anomalous.
#' @param effect_size Magnitude of the injected anomaly, in standard units.
#' @param rho Within-subject temporal correlation of continuous attributes.
#' @param correlation Correlation between the continuous attributes, from 0
#'   (default, independent) to below 1, through a common component of
#'   participant effects and visit values.
#' @param counts Give counts `"cumulative"`ly per subject (default) or
#'   `"per_visit"`.
#' @param dropout Probability that a subject leaves the trial at each visit
#'   after the first; the remaining visits are not recorded. 0 (default)
#'   keeps all visits.
#' @param seed Optional random seed.
#'
#' @return An object of class `qtldeep_sim`: a list with `data` (data frame:
#'   `site_id`, `subject_id`, `visit`, `day` (study day, visits every 14
#'   days), then attribute columns),
#'   `site_labels` (named logical vector, `TRUE` = anomalous site),
#'   `attributes` (data frame of attribute names and data types, usable as
#'   `types`, see [attribute_settings()]) and simulation parameters.
#' @export
simulate_trial <- function(n_sites = 20L,
                           subjects_per_site = 30L,
                           n_visits = 8L,
                           p_cont = 4L,
                           p_count = 1L,
                           p_binary = 1L,
                           anomaly = c("under", "over", "drift", "shift",
                                       "none", "swap", "permute", "resample",
                                       "repeat_first"),
                           anomaly_fraction = 0.15,
                           effect_size = 2,
                           rho = 0.4,
                           correlation = 0,
                           counts = c("cumulative", "per_visit"),
                           dropout = 0,
                           seed = NULL) {
  anomaly <- match.arg(anomaly)
  counts <- match.arg(counts)
  if (!(length(subjects_per_site) %in% c(1L, n_sites)) ||
      !is.numeric(subjects_per_site) || anyNA(subjects_per_site) ||
      any(subjects_per_site < 1) ||
      any(subjects_per_site != round(subjects_per_site))) {
    stop("`subjects_per_site` must be one whole number of at least 1 or ",
         "one per site.", call. = FALSE)
  }
  if (!(is.numeric(dropout) && length(dropout) == 1L && !is.na(dropout) &&
        dropout >= 0 && dropout < 1)) {
    stop("`dropout` must be a probability of at least 0 and below 1.",
         call. = FALSE)
  }
  if (!(is.numeric(correlation) && length(correlation) == 1L &&
        !is.na(correlation) && correlation >= 0 && correlation < 1)) {
    stop("`correlation` must be a number of at least 0 and below 1.",
         call. = FALSE)
  }
  subjects_per_site <- rep_len(as.integer(subjects_per_site), n_sites)
  if (!is.null(seed)) set.seed(seed)

  site_ids <- sprintf("S%03d", seq_len(n_sites))
  n_anom <- if (anomaly == "none") 0L else max(1L, round(n_sites * anomaly_fraction))
  anom_sites <- if (n_anom > 0L) sample(site_ids, n_anom) else character(0)

  cont_names <- sprintf("cont%d", seq_len(p_cont))
  count_names <- sprintf("count%d", seq_len(p_count))
  bin_names <- sprintf("bin%d", seq_len(p_binary))
  lambda0 <- stats::runif(p_count, 1, 3)
  p0 <- stats::runif(p_binary, 0.05, 0.20)

  rows <- vector("list", sum(subjects_per_site))
  k <- 0L
  for (site in seq_along(site_ids)) {
    s <- site_ids[site]
    site_eff <- stats::rnorm(p_cont, 0, 0.3)
    if (correlation > 0) {
      site_eff <- sqrt(correlation) * stats::rnorm(1L, 0, 0.3) +
        sqrt(1 - correlation) * site_eff
    }
    site_count_eff <- stats::rnorm(p_count, 0, 0.2)
    is_anom <- s %in% anom_sites
    for (subj in seq_len(subjects_per_site[site])) {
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
      # Drawn only with correlation, so the default keeps earlier simulations.
      if (correlation > 0) {
        common <- numeric(n_visits)
        common[1L] <- stats::rnorm(1L)
        if (n_visits > 1L) {
          for (t in 2L:n_visits) {
            common[t] <- rho * common[t - 1L] +
              sqrt(1 - rho^2) * stats::rnorm(1L)
          }
        }
        latent <- sqrt(correlation) * common + sqrt(1 - correlation) * latent
        subj_eff <- sqrt(correlation) * stats::rnorm(1L, 0, 0.5) +
          sqrt(1 - correlation) * subj_eff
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

      if (counts == "cumulative" && p_count > 0L) {
        x_count <- apply(x_count, 2L, cumsum)
      }
      df <- data.frame(
        site_id = s,
        subject_id = sprintf("%s-%03d", s, subj),
        visit = seq_len(n_visits),
        day = (seq_len(n_visits) - 1L) * 14L,
        x_cont,
        matrix(if (p_count > 0L) x_count else numeric(0),
               nrow = n_visits, ncol = p_count),
        matrix(if (p_binary > 0L) x_bin == 1L else logical(0),
               nrow = n_visits, ncol = p_binary),
        stringsAsFactors = FALSE
      )
      names(df) <- c("site_id", "subject_id", "visit", "day",
                     cont_names, count_names, bin_names)
      # Drawn only with dropout, so the default keeps earlier simulations.
      if (dropout > 0 && n_visits > 1L) {
        leaves <- stats::runif(n_visits - 1L) < dropout
        if (any(leaves)) df <- df[seq_len(which(leaves)[1L]), , drop = FALSE]
      }
      rows[[k]] <- df
    }
  }
  data <- do.call(rbind, rows)
  plausible <- c("swap", "permute", "resample", "repeat_first")
  if (anomaly %in% plausible && p_cont > 0L) {
    data[[cont_names[1L]]] <- plausible_anomaly(data, cont_names[1L],
                                                anom_sites, anomaly)
  }
  attr_df <- data.frame(
    name = c(cont_names, count_names, bin_names),
    type = c(rep("continuous", p_cont),
             rep(if (counts == "cumulative") "cumulative_count" else "count",
                 p_count),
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

#' Make an attribute wrong but plausible at anomalous sites
#'
#' @param data Simulated data, ordered by participant and visit.
#' @param column Attribute to alter.
#' @param sites Anomalous sites.
#' @param anomaly `"swap"`, `"permute"`, `"resample"` or `"repeat_first"`,
#'   see [simulate_trial()].
#' @return The altered values of `column`.
#' @keywords internal
plausible_anomaly <- function(data, column, sites, anomaly) {
  values <- data[[column]]
  in_site <- data$site_id %in% sites
  shuffle <- function(v) v[sample.int(length(v))]
  altered <- switch(
    anomaly,
    swap = stats::ave(values[in_site], data$site_id[in_site],
                      data$visit[in_site], FUN = shuffle),
    permute = stats::ave(values[in_site], data$subject_id[in_site],
                         FUN = shuffle),
    resample = sample(values, sum(in_site), replace = TRUE),
    repeat_first = stats::ave(values[in_site], data$subject_id[in_site],
                              FUN = function(v) rep(v[1L], length(v)))
  )
  values[in_site] <- altered
  values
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

#' @rdname qtldeep-classes
new_qtldeep_sim <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_sim")
}

#' @rdname qtldeep-classes
validate_qtldeep_sim <- function(x) {
  check_fields(x, c("data", "site_labels", "attributes", "anomaly"),
               "qtldeep_sim")
  x
}
