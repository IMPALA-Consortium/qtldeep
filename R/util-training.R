#' Hold out participants within sites
#'
#' Draws about a `share` of the participants of every site by systematic
#' sampling with a random start, so each site contributes about the same
#' share. Sites with one participant stay in training.
#'
#' @param site_id Site of every participant.
#' @param share Share of participants to hold out, below 1.
#' @return A logical vector, `TRUE` for held-out participants.
#' @keywords internal
split_participants <- function(site_id, share) {
  # See ADR-0019.
  held_out <- logical(length(site_id))
  if (share <= 0) return(held_out)
  for (site in unique(site_id)) {
    members <- which(site_id == site)
    if (length(members) < 2L) next
    members <- members[sample.int(length(members))]
    start <- stats::runif(1L)
    position <- share * seq_along(members) + start
    taken <- floor(position) > floor(position - share)
    # Always keep one participant of the site in training.
    if (all(taken)) taken[1L] <- FALSE
    held_out[members[taken]] <- TRUE
  }
  held_out
}

#' Epochs close to the lowest loss
#'
#' @param validation_loss Loss on the held-out participants per epoch.
#' @param tolerance Relative tolerance.
#' @return A logical vector, `TRUE` for epochs whose loss is within
#'   `tolerance` of the lowest loss, relative to its absolute value.
#' @keywords internal
near_best <- function(validation_loss, tolerance) {
  lowest <- min(validation_loss)
  validation_loss <= lowest + tolerance * abs(lowest)
}

#' Best epoch: the earliest close to the lowest loss
#'
#' @inheritParams near_best
#' @return The earliest epoch whose loss is within `tolerance` of the lowest.
#' @keywords internal
best_epoch <- function(validation_loss, tolerance = 0) {
  which(near_best(validation_loss, tolerance))[1L]
}

#' Best epoch once training should stop
#'
#' An epoch improves on the last improvement only if it lowers the loss by
#' more than `tolerance`, relative to the loss of the last improvement.
#'
#' @param validation_loss Loss on the held-out participants per epoch so
#'   far.
#' @param patience Epochs without improvement before stopping.
#' @param tolerance Relative tolerance, see [near_best()].
#' @return [best_epoch()] if the last `patience` epochs did not improve,
#'   otherwise `NULL`.
#' @keywords internal
early_stop_epoch <- function(validation_loss, patience, tolerance = 0) {
  # See ADR-0019.
  last_improvement <- 1L
  for (epoch in seq_along(validation_loss)[-1L]) {
    reference <- validation_loss[last_improvement]
    if (validation_loss[epoch] < reference - tolerance * abs(reference)) {
      last_improvement <- epoch
    }
  }
  if (length(validation_loss) - last_improvement >= patience) {
    best_epoch(validation_loss, tolerance)
  }
}

#' Keep the weights of epochs close to the lowest loss
#'
#' The best epoch is only known once training stops, so the weights of all
#' epochs that may still become the best are kept.
#'
#' @param candidates Named list of kept weights, by epoch.
#' @param net The network after the last epoch.
#' @inheritParams near_best
#' @return `candidates` with the weights of the last epoch if it is close to
#'   the lowest loss, without epochs that no longer are.
#' @keywords internal
keep_near_best <- function(candidates, net, validation_loss, tolerance) {
  near <- near_best(validation_loss, tolerance)
  epoch <- length(validation_loss)
  if (near[epoch]) {
    candidates[[as.character(epoch)]] <- lapply(net$state_dict(),
                                                function(t) t$clone())
  }
  candidates[names(candidates) %in% as.character(which(near))]
}

#' Optimizer with decoupled weight decay
#'
#' @param parameters Network parameters.
#' @param lr Learning rate.
#' @param weight_decay Strength of the decoupled weight decay.
#' @return A torch AdamW optimizer.
#' @keywords internal
training_optimizer <- function(parameters, lr, weight_decay) {
  # See ADR-0019.
  torch::optim_adamw(parameters, lr = lr, weight_decay = weight_decay)
}

#' Record of a training run
#'
#' @param loss Training loss per epoch.
#' @param validation_loss Loss on the held-out participants per epoch, empty
#'   without early stopping.
#' @param tolerance Relative tolerance, see [best_epoch()].
#' @return A list with `loss`, `validation_loss` (`NULL` without early
#'   stopping), `best_epoch` (the last epoch without early stopping),
#'   `last_epoch`, `holdout` (held-out participants, set by
#'   [autoencoder()]) and `refit`.
#' @keywords internal
training_record <- function(loss, validation_loss, tolerance = 0) {
  validated <- length(validation_loss) > 0L
  list(
    loss = loss,
    validation_loss = if (validated) validation_loss,
    best_epoch = if (validated) best_epoch(validation_loss, tolerance) else
      length(loss),
    last_epoch = length(loss),
    holdout = character(0),
    refit = FALSE
  )
}
