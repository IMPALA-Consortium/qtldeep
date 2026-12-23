loss_valid <- c("huber", "mse", "poisson", "bce", "cross_entropy")

#' Reconstruction loss per attribute
#'
#' @param loss `NULL` for the defaults of the data types, one loss for all
#'   numeric and ordinal attributes, or a vector named by attribute, see
#'   [resolve_loss()].
#' @param attributes Attribute names.
#' @param huber_delta Huber threshold on the standardized scale.
#' @param types Optional data types named by attribute; all attributes are
#'   continuous if `NULL`.
#' @return Named character vector with the loss of every attribute.
#' @keywords internal
build_loss_map <- function(loss, attributes, huber_delta, types = NULL) {
  if (!is.numeric(huber_delta) || length(huber_delta) != 1L ||
      !(huber_delta > 0)) {
    stop("`huber_delta` must be a single positive number.", call. = FALSE)
  }
  types <- types %||%
    stats::setNames(rep("continuous", length(attributes)), attributes)
  out <- resolve_loss(loss, types[attributes])
  unsuited <- names(out)[!mapply(function(l, type) {
    l %in% setting_choices[[type]]$loss
  }, out, types[attributes])]
  if (length(unsuited) > 0L) {
    stop("Losses that do not suit their attribute: ",
         paste0(unsuited, " (", out[unsuited], ")", collapse = ", "),
         call. = FALSE)
  }
  out
}

#' Reconstruction loss on observed values
#'
#' The elementwise loss of a numeric attribute is the squared error or the
#' Huber loss scaled to equal the squared error below `huber_delta`:
#' `e^2` if `|e| <= delta`, else `2 * delta * |e| - delta^2`, or the
#' Poisson loss `exp(yhat) - y * yhat` of a log expected count. Binary
#' attributes use the binary cross-entropy of their logit, nominal
#' attributes the cross-entropy of the softmax over their level columns.
#' Losses are averaged over the observed cells of each attribute, then over
#' the attributes with at least one observed cell, so missing values and
#' padding contribute nothing, an often missing attribute keeps its weight
#' and a nominal attribute counts once.
#'
#' @param yhat,y Predicted and observed tensors, (N, columns) or
#'   (N, T, columns).
#' @param mask Tensor of the same shape, 1 where `y` was observed.
#' @param loss_map Loss of every attribute, see [build_loss_map()].
#' @param huber_delta Huber threshold on the standardized scale.
#' @param column_attribute Position in `loss_map` of the attribute of every
#'   column; by default one column per attribute.
#' @return A scalar loss tensor.
#' @keywords internal
masked_loss <- function(yhat, y, mask, loss_map, huber_delta = 1,
                        column_attribute = seq_along(loss_map)) {
  # See ADR-0012, ADR-0014, ADR-0016 and ADR-0017.
  terms <- loss_terms(yhat, y, mask, loss_map, huber_delta, column_attribute)
  dims <- seq_len(y$dim() - 1L)
  observed <- terms$observed$sum(dim = dims)
  per_term <- (terms$value * terms$observed)$sum(dim = dims) /
    observed$clamp(min = 1)
  has_observed <- (observed > 0)$to(dtype = per_term$dtype)
  (per_term * has_observed)$sum() / has_observed$sum()$clamp(min = 1)
}

#' Loss of every observed cell
#'
#' Elementwise losses as described in [masked_loss()]. A nominal attribute
#' gets its cross-entropy in its first level column and no loss in the
#' others, so every attribute has exactly one term column.
#'
#' @inheritParams masked_loss
#' @return A list with tensors `value` and `observed` of the shape of `y`;
#'   `observed` is 1 for the observed cells of term columns.
#' @keywords internal
loss_terms <- function(yhat, y, mask, loss_map, huber_delta = 1,
                       column_attribute = seq_along(loss_map)) {
  column_loss <- unname(loss_map)[column_attribute]
  is_loss <- function(name) {
    torch::torch_tensor(column_loss == name, dtype = torch::torch_bool(),
                        device = y$device)
  }
  error <- yhat - y
  squared <- error^2
  absolute <- error$abs()
  huber <- torch::torch_where(absolute <= huber_delta, squared,
                              2 * huber_delta * absolute - huber_delta^2)
  bce <- torch::nnf_binary_cross_entropy_with_logits(yhat, y,
                                                     reduction = "none")
  value <- torch::torch_where(is_loss("huber"), huber, squared)
  value <- torch::torch_where(is_loss("bce"), bce, value)
  # Clamping keeps exp() finite in the columns where the branch is unused.
  value <- torch::torch_where(is_loss("poisson"),
                              yhat$clamp(max = 20)$exp() - y * yhat, value)
  is_term <- column_loss != "cross_entropy"
  nominal <- unique(column_attribute[column_loss == "cross_entropy"])
  as_index <- function(i) {
    torch::torch_tensor(i, dtype = torch::torch_long(), device = y$device)
  }
  for (a in nominal) {
    level_columns <- which(column_attribute == a)
    level_y <- y$index_select(-1L, as_index(level_columns))
    level_yhat <- yhat$index_select(-1L, as_index(level_columns))
    cross_entropy <- -(level_y * torch::nnf_log_softmax(level_yhat, dim = -1L))$
      sum(dim = -1L)
    first <- torch::torch_tensor(seq_along(column_loss) == level_columns[1L],
                                 dtype = torch::torch_bool(),
                                 device = y$device)
    value <- torch::torch_where(first, cross_entropy$unsqueeze(-1L), value)
    is_term[level_columns[1L]] <- TRUE
  }
  term <- torch::torch_tensor(1 * is_term, dtype = mask$dtype,
                              device = y$device)
  list(value = value, observed = mask * term)
}

#' Reconstruction loss per participant
#'
#' Averages the loss terms of each participant over its observed cells per
#' attribute, then over the attributes it has observed, as [masked_loss()]
#' does for all participants together.
#'
#' @inheritParams masked_loss
#' @param participant Participant of every row of a (rows, columns) tensor;
#'   `NULL` for (participants, visits, columns) tensors.
#' @return A numeric vector with one loss per participant.
#' @keywords internal
participant_loss <- function(yhat, y, mask, loss_map, huber_delta = 1,
                             column_attribute = seq_along(loss_map),
                             participant = NULL) {
  terms <- loss_terms(yhat, y, mask, loss_map, huber_delta, column_attribute)
  weighted <- terms$value * terms$observed
  observed <- terms$observed
  if (is.null(participant)) {
    weighted <- weighted$sum(dim = 2L)
    observed <- observed$sum(dim = 2L)
  }
  weighted <- as.matrix(weighted$detach()$cpu())
  observed <- as.matrix(observed$cpu())
  if (!is.null(participant)) {
    weighted <- rowsum(weighted, participant, reorder = FALSE)
    observed <- rowsum(observed, participant, reorder = FALSE)
  }
  per_term <- weighted / pmax(observed, 1)
  has_observed <- observed > 0
  rowSums(per_term * has_observed) / pmax(rowSums(has_observed), 1)
}

ae_net <- torch::nn_module(
  classname = "qtldeep_ae_net",
  initialize = function(input_dim, p, latent_dim, hidden, dropout,
                        n_covariates = 0L) {
    enc <- list()
    in_dim <- input_dim
    for (h in hidden) {
      enc <- c(enc, list(torch::nn_linear(in_dim, h), torch::nn_relu(),
                         torch::nn_dropout(dropout)))
      in_dim <- h
    }
    enc <- c(enc, list(torch::nn_linear(in_dim, latent_dim)))
    self$encoder <- do.call(torch::nn_sequential, enc)

    # Covariates enter the decoder only, next to the latent code (ADR-0021).
    decoder_in <- latent_dim + n_covariates
    hidden_rev <- rev(hidden)
    dec <- if (length(hidden_rev) > 0L) {
      list(torch::nn_linear(decoder_in, hidden_rev[1L]))
    } else {
      list(torch::nn_linear(decoder_in, p))
    }
    if (length(hidden_rev) > 0L) {
      in_dim <- hidden_rev[1L]
      for (i in seq_along(hidden_rev)) {
        out_dim <- if (i < length(hidden_rev)) hidden_rev[i + 1L] else p
        dec <- c(dec, list(torch::nn_relu(), torch::nn_dropout(dropout),
                           torch::nn_linear(in_dim, out_dim)))
        in_dim <- out_dim
      }
    }
    self$decoder <- do.call(torch::nn_sequential, dec)
    self$input_dim <- input_dim
    self$n_covariates <- n_covariates
  },
  forward = function(x) {
    if (self$n_covariates == 0L) {
      return(self$decoder(self$encoder(x)))
    }
    observed <- x[, 1:self$input_dim, drop = FALSE]
    covariates <- x[, (self$input_dim + 1L):(self$input_dim +
                                               self$n_covariates),
                    drop = FALSE]
    z <- self$encoder(observed)
    self$decoder(torch::torch_cat(list(z, covariates), dim = 2L))
  }
)

#' Fit a feed-forward autoencoder (Section 2.2.1)
#'
#' Trains an encoder-decoder network to compress each visit into a latent
#' code and reconstruct its attribute values. The input of a visit is its
#' values, which of them were observed and the days since the participant's
#' first visit. The loss is computed on observed values only, see
#' [masked_loss()].
#'
#' @param prepared Prepared data from [prep_apply()]; uses `rows`,
#'   `rows_mask`, `rows_time`, `types` and `columns`.
#' @param attributes Attribute names; those of `prepared` if `NULL`.
#' @param latent_dim Size of the latent code `z`.
#' @param hidden Integer vector of hidden layer widths for the encoder; the
#'   decoder mirrors it.
#' @param epochs,lr,dropout,batch_size Training hyper-parameters; `epochs`
#'   is the upper limit with early stopping.
#' @param weight_decay Strength of the decoupled weight decay.
#' @param holdout Optional logical vector, one value per participant,
#'   `TRUE` for participants held out for early stopping; see
#'   [split_participants()].
#' @param patience Epochs without improvement on the held-out participants
#'   before training stops.
#' @param tolerance Relative improvement of the held-out loss that counts;
#'   the best epoch is the earliest within it of the lowest loss, see
#'   [early_stop_epoch()].
#' @param loss Loss overrides, see [build_loss_map()]; `NULL` uses the
#'   defaults of the data types.
#' @param huber_delta Huber threshold on the standardized scale (standard
#'   deviations); default 1.
#' @param device Torch device, e.g. `"cpu"` or `"cuda"`.
#' @param masking Masking mode: `"none"` or `"attribute"`, see
#'   [random_mask()] and [prediction_masks()].
#' @param mask_rate Share of masked units in training.
#' @param seed Optional random seed.
#' @param verbose Print training progress.
#'
#' @return An object of class `qtldeep_ae` containing the trained network and
#'   training configuration; `training` holds the loss per epoch, the loss
#'   on held-out participants, the best and the last epoch.
#' @keywords internal
ae_fit <- function(prepared,
                   attributes = NULL,
                   latent_dim = 8L,
                   hidden = c(64L, 32L),
                   epochs = 50L,
                   lr = 1e-3,
                   dropout = 0.2,
                   batch_size = 32L,
                   weight_decay = 0,
                   holdout = NULL,
                   patience = 10L,
                   tolerance = 0,
                   loss = NULL,
                   huber_delta = 1,
                   device = "cpu",
                   masking = "none",
                   mask_rate = 0.2,
                   seed = NULL,
                   verbose = TRUE) {
  check_torch_backend()
  if (!is.null(seed)) {
    set.seed(seed)
    torch::torch_manual_seed(seed)
  }
  trainer <- ae_trainer(prepared, attributes, latent_dim, hidden, lr,
                        dropout, batch_size, weight_decay, loss, huber_delta,
                        device, masking, mask_rate)
  training <- train_with_early_stopping(trainer, holdout, epochs, patience,
                                        tolerance, verbose)
  trainer$finish(training)
}

#' Trainer of a feed-forward autoencoder
#'
#' Builds the network and returns functions that train and evaluate it on
#' given participants, so one or several networks can be trained by the
#' same loop, see [train_with_early_stopping()] and [cross_fit()].
#'
#' @inheritParams ae_fit
#' @return A list with `n_units` (participants), `net`, `train_epoch(units)`
#'   (mean batch loss), `loss(units)` (pooled loss), `participant_loss(units)`
#'   (one loss per participant, in the order of `sort(units)`) and
#'   `finish(training)` (the fitted `qtldeep_ae`).
#' @keywords internal
ae_trainer <- function(prepared, attributes, latent_dim, hidden, lr, dropout,
                       batch_size, weight_decay, loss, huber_delta, device,
                       masking = "none", mask_rate = 0.2) {
  x <- prepared$rows
  p <- ncol(x)
  attributes <- attributes %||% names(prepared$types)
  check_masked_attributes(masking, attributes)
  loss_map <- build_loss_map(loss, attributes, huber_delta, prepared$types)
  column_attribute <- match(unname(prepared$columns), attributes)
  input <- ae_input(prepared, device)
  n_covariates <- ncol(prepared$rows_covariates)
  net <- ae_net(input$size(2L) - n_covariates, p, as.integer(latent_dim),
                as.integer(hidden), dropout, n_covariates)
  net$to(device = device)
  opt <- training_optimizer(net$parameters, lr, weight_decay)
  xt <- torch::torch_tensor(x, dtype = torch::torch_float(), device = device)
  mt <- torch::torch_tensor(prepared$rows_mask, dtype = torch::torch_float(),
                            device = device)
  participant <- rep(seq_along(prepared$lengths), prepared$lengths)
  rows_of <- function(units) which(participant %in% units)
  n_attributes <- length(attributes)
  fill <- torch::torch_tensor(prepared$fill, dtype = torch::torch_float(),
                              device = device)
  predict_rows <- function(rows) {
    rows_input <- input[rows, , drop = FALSE]
    if (masking == "none") return(net(rows_input))
    masks <- prediction_masks(masking, mask_rate, length(rows), n_attributes)
    masked_output(net, rows_input, masks, column_attribute, fill)
  }
  evaluate <- function(rows, per_participant) {
    net$eval()
    torch::with_no_grad({
      yhat <- predict_rows(rows)
      if (per_participant) {
        participant_loss(yhat, xt[rows, , drop = FALSE],
                         mt[rows, , drop = FALSE], loss_map, huber_delta,
                         column_attribute, participant = participant[rows])
      } else {
        masked_loss(yhat, xt[rows, , drop = FALSE], mt[rows, , drop = FALSE],
                    loss_map, huber_delta, column_attribute)$item()
      }
    })
  }

  list(
    n_units = length(prepared$lengths),
    net = net,
    train_epoch = function(units) {
      rows <- rows_of(units)
      n <- length(rows)
      net$train()
      # Manual minibatch loop (rather than a torch dataloader) keeps
      # shuffling on the R side, which makes runs reproducible from `seed`.
      perm <- rows[sample(n)]
      epoch_loss <- 0
      n_batches <- ceiling(n / batch_size)
      for (b in seq_len(n_batches)) {
        idx <- perm[((b - 1L) * batch_size + 1L):min(b * batch_size, n)]
        opt$zero_grad()
        batch_input <- input[idx, , drop = FALSE]
        loss_mask <- mt[idx, , drop = FALSE]
        if (masking != "none") {
          mask <- column_mask(random_mask(masking, mask_rate, length(idx),
                                          n_attributes),
                              column_attribute, device)
          batch_input <- mask_input(batch_input, mask, fill)
          loss_mask <- loss_mask * mask
        }
        yhat <- net(batch_input)
        l <- masked_loss(yhat, xt[idx, , drop = FALSE], loss_mask, loss_map,
                         huber_delta, column_attribute)
        l$backward()
        opt$step()
        epoch_loss <- epoch_loss + l$item()
      }
      epoch_loss / n_batches
    },
    loss = function(units) evaluate(rows_of(units), FALSE),
    participant_loss = function(units) evaluate(rows_of(units), TRUE),
    finish = function(training) {
      validate_qtldeep_ae(new_qtldeep_ae(
        list(model = net, p = p, attributes = attributes,
             columns = names(prepared$columns),
             latent_dim = latent_dim, hidden = hidden, loss_map = loss_map,
             huber_delta = huber_delta, history = training$loss,
             training = training, device = device, masking = masking,
             mask_rate = mask_rate, fill = prepared$fill,
             column_attribute = column_attribute)
      ))
    }
  )
}

#' Network input of the feed-forward autoencoder
#'
#' @param prepared Prepared data from [prep_apply()].
#' @param device Torch device.
#' @return A (visits, 2 columns + 1 + covariate columns) tensor: values,
#'   observed indicators, days since the first visit and the encoded
#'   covariates, which only the decoder receives.
#' @keywords internal
ae_input <- function(prepared, device) {
  torch::torch_tensor(
    cbind(prepared$rows, prepared$rows_mask, prepared$rows_time,
          prepared$rows_covariates),
    dtype = torch::torch_float(), device = device
  )
}

#' Reconstruct observations with a trained autoencoder
#'
#' @param object A trained model (`qtldeep_ae` or `qtldeep_lstm_ae`).
#' @param prepared Prepared data from [prep_apply()].
#' @param ... Unused.
#' @return Model outputs in the standardized space, logits for binary and
#'   nominal attributes: a matrix with one row per visit and one column per
#'   encoded column for `qtldeep_ae`, a list of per-participant matrices
#'   for `qtldeep_lstm_ae`.
#' @keywords internal
reconstruct <- function(object, prepared, ...) {
  UseMethod("reconstruct")
}

#' @export
reconstruct.qtldeep_ae <- function(object, prepared, ...) {
  object$model$eval()
  input <- ae_input(prepared, object$device)
  masking <- object$masking %||% "none"
  torch::with_no_grad({
    yhat <- if (masking == "none") {
      object$model(input)
    } else {
      masks <- prediction_masks(masking, object$mask_rate, input$size(1L),
                                length(object$attributes))
      fill <- torch::torch_tensor(object$fill, dtype = torch::torch_float(),
                                  device = object$device)
      masked_output(object$model, input, masks, object$column_attribute,
                    fill)
    }
  })
  out <- as.matrix(yhat$cpu())
  colnames(out) <- object$columns
  out
}

#' @rdname qtldeep-classes
new_qtldeep_ae <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_ae")
}

#' @rdname qtldeep-classes
validate_qtldeep_ae <- function(x) {
  check_fields(x, c("model", "p", "attributes", "device"), "qtldeep_ae")
  x
}
