#' Assign sites to folds of similar size
#'
#' Sites are ordered by their number of participants, ties at random, and
#' dealt to the folds back and forth (1, 2, ..., k, k, ..., 2, 1, ...), so
#' folds get similar numbers of participants. The fold labels are permuted
#' at random.
#'
#' @param site_id Site of every participant.
#' @param k Number of folds.
#' @return An integer vector with the fold of every site, named by site.
#' @keywords internal
assign_site_folds <- function(site_id, k) {
  # See ADR-0020.
  sizes <- table(site_id)
  sites <- names(sizes)[order(-as.integer(sizes), stats::runif(length(sizes)))]
  position <- (seq_along(sites) - 1L) %% (2L * k)
  dealt <- ifelse(position < k, position + 1L, 2L * k - position)
  folds <- sample.int(k)[dealt]
  stats::setNames(folds, sites)[sort(sites)]
}

#' Best epoch by the one-standard-error rule
#'
#' @param mean_loss Mean out-of-fold loss per epoch.
#' @param se Its standard error per epoch.
#' @return The earliest epoch whose mean loss is within one standard error,
#'   taken at the lowest mean, of the lowest mean.
#' @keywords internal
one_se_best <- function(mean_loss, se) {
  lowest <- which.min(mean_loss)
  which(mean_loss <= mean_loss[lowest] + se[lowest])[1L]
}

#' Best epoch once cross-fitting should stop
#'
#' An epoch improves on the last improvement only if it lowers the mean
#' loss by more than one standard error of the last improvement.
#'
#' @inheritParams one_se_best
#' @param patience Epochs without improvement before stopping.
#' @return [one_se_best()] if the last `patience` epochs did not improve,
#'   otherwise `NULL`.
#' @keywords internal
one_se_epoch <- function(mean_loss, se, patience) {
  # See ADR-0020.
  last_improvement <- 1L
  for (epoch in seq_along(mean_loss)[-1L]) {
    reference <- last_improvement
    if (mean_loss[epoch] < mean_loss[reference] - se[reference]) {
      last_improvement <- epoch
    }
  }
  if (length(mean_loss) - last_improvement >= patience) {
    one_se_best(mean_loss, se)
  }
}

#' Train one network per fold of sites, together
#'
#' Every epoch trains the network of each fold on the participants of the
#' other folds and computes each participant's loss under the network of
#' its own fold. Training stops by [one_se_epoch()], and every network
#' keeps its weights of the common best epoch.
#'
#' @param make_trainer Function without arguments returning a new trainer,
#'   see [ae_trainer()].
#' @param site_id Site of every participant.
#' @param site_fold Fold of every site, see [assign_site_folds()].
#' @param epochs Upper limit of epochs.
#' @param patience Epochs without improvement before stopping.
#' @param verbose Print training progress.
#' @return An object of class `qtldeep_cross_fit` with the fitted `models`
#'   of all folds, `site_fold` and `training`: the training loss per fold
#'   and epoch, the mean out-of-fold loss and its standard error per epoch,
#'   and the best and last epoch.
#' @keywords internal
cross_fit <- function(make_trainer, site_id, site_fold, epochs, patience,
                      verbose) {
  # See ADR-0020.
  k <- max(site_fold)
  trainers <- lapply(seq_len(k), function(fold) make_trainer())
  participant_fold <- unname(site_fold[site_id])
  n <- length(participant_fold)
  train_loss <- matrix(numeric(0), nrow = 0L, ncol = k)
  mean_loss <- numeric(0)
  se <- numeric(0)
  candidates <- list()
  for (epoch in seq_len(epochs)) {
    epoch_train <- numeric(k)
    out_of_fold <- numeric(n)
    for (fold in seq_len(k)) {
      epoch_train[fold] <- trainers[[fold]]$train_epoch(
        which(participant_fold != fold)
      )
    }
    for (fold in seq_len(k)) {
      units <- which(participant_fold == fold)
      out_of_fold[units] <- trainers[[fold]]$participant_loss(units)
    }
    train_loss <- rbind(train_loss, epoch_train)
    mean_loss[epoch] <- mean(out_of_fold)
    se[epoch] <- stats::sd(out_of_fold) / sqrt(n)
    report_epoch(epoch, epochs, mean_loss[epoch], verbose)
    # Generous margin: the final margin is only known once training stops.
    lowest <- which.min(mean_loss)
    keep <- mean_loss <= mean_loss[lowest] + 3 * max(se)
    if (keep[epoch]) {
      candidates[[as.character(epoch)]] <- lapply(trainers, function(t) {
        lapply(t$net$state_dict(), function(w) w$clone())
      })
    }
    candidates <- candidates[names(candidates) %in% as.character(which(keep))]
    if (!is.null(one_se_epoch(mean_loss, se, patience))) break
  }
  best <- one_se_best(mean_loss, se)
  weights <- candidates[[as.character(best)]]
  rownames(train_loss) <- NULL
  training <- list(train_loss = train_loss, mean_loss = mean_loss, se = se,
                   best_epoch = best, last_epoch = length(mean_loss))
  models <- lapply(seq_len(k), function(fold) {
    trainers[[fold]]$net$load_state_dict(weights[[fold]])
    trainers[[fold]]$finish(training_record(train_loss[, fold], numeric(0)))
  })
  validate_qtldeep_cross_fit(new_qtldeep_cross_fit(
    list(models = models, site_fold = site_fold, training = training)
  ))
}

#' @export
reconstruct.qtldeep_cross_fit <- function(object, prepared, ...) {
  outputs <- lapply(object$models, reconstruct, prepared = prepared)
  fold <- unname(object$site_fold[prepared$ids$site_id])
  k <- length(outputs)
  # Sites seen in training get their own fold's model, new sites the mean.
  if (is.list(outputs[[1L]])) {
    lapply(seq_along(fold), function(i) {
      if (!is.na(fold[i])) return(outputs[[fold[i]]][[i]])
      Reduce(`+`, lapply(outputs, `[[`, i)) / k
    })
  } else {
    average <- Reduce(`+`, outputs) / k
    row_fold <- rep(fold, prepared$lengths)
    for (f in unique(stats::na.omit(row_fold))) {
      rows <- which(row_fold == f)
      average[rows, ] <- outputs[[f]][rows, , drop = FALSE]
    }
    average
  }
}

#' @rdname qtldeep-classes
new_qtldeep_cross_fit <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_cross_fit")
}

#' @rdname qtldeep-classes
validate_qtldeep_cross_fit <- function(x) {
  check_fields(x, c("models", "site_fold", "training"), "qtldeep_cross_fit")
  if (length(x$models) != max(x$site_fold)) {
    stop("Invalid `qtldeep_cross_fit`: one model per fold is required.",
         call. = FALSE)
  }
  x
}
