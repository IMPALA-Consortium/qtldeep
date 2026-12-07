#' Constructors and validators for qtldeep and hsps S3 classes
#'
#' Following the Advanced R pattern, `new_*()` constructors only set the class
#' and `validate_*()` functions check the structure. User-facing helpers call
#' both: [prep_sequences()], [ae_fit()], [lstm_ae_fit()],
#' [calibrate_threshold()], [recalibrate_rolling()], [flag_sites()],
#' [simulate_trial()], [deviation_scores_visit()], [inspect()], [hsps()],
#' [score()] and [autoencoder()].
#'
#' @param x A list with the class fields (a data frame for flags).
#' @param class Subclasses to prepend.
#' @return `x` with its class set (constructors) or `x` unchanged after
#'   checking (validators).
#' @name qtldeep-classes
#' @keywords internal
NULL

#' Check that an object has the required fields
#'
#' @param x A list.
#' @param fields Required element names.
#' @param class Class name used in the error message.
#' @return `x`, invisibly; errors if fields are missing.
#' @keywords internal
check_fields <- function(x, fields, class) {
  missing <- setdiff(fields, names(x))
  if (length(missing) > 0L) {
    stop("Invalid `", class, "` object; missing: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  invisible(x)
}

#' @rdname qtldeep-classes
new_qtldeep_seqs <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_seqs")
}

#' @rdname qtldeep-classes
validate_qtldeep_seqs <- function(x) {
  check_fields(x, c("x", "array", "mask", "lengths", "ids", "center",
                    "scale", "attributes", "max_len"), "qtldeep_seqs")
  if (length(x$x) != nrow(x$ids) || length(x$lengths) != nrow(x$ids)) {
    stop("Invalid `qtldeep_seqs`: sequences, lengths and ids differ in size.",
         call. = FALSE)
  }
  x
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

#' @rdname qtldeep-classes
new_qtldeep_lstm_ae <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "qtldeep_lstm_ae")
}

#' @rdname qtldeep-classes
validate_qtldeep_lstm_ae <- function(x) {
  check_fields(x, c("model", "p", "attributes", "device", "max_len",
                    "reverse"), "qtldeep_lstm_ae")
  x
}

#' @rdname qtldeep-classes
new_hsps_threshold <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "hsps_threshold")
}

#' @rdname qtldeep-classes
validate_hsps_threshold <- function(x) {
  check_fields(x, c("alpha", "q", "metric", "cv", "n_sites"),
               "hsps_threshold")
  if (!is.numeric(x$alpha) || length(x$alpha) != 1L ||
      !is.numeric(x$q) || x$q <= 0 || x$q >= 1) {
    stop("Invalid `hsps_threshold`: `alpha` must be one number and `q` ",
         "in (0, 1).", call. = FALSE)
  }
  x
}

#' @rdname qtldeep-classes
new_hsps_flags <- function(x) {
  stopifnot(is.data.frame(x))
  class(x) <- c("hsps_flags", "data.frame")
  x
}

#' @rdname qtldeep-classes
validate_hsps_flags <- function(x) {
  check_fields(x, c("site_id", "score", "threshold", "flagged"),
               "hsps_flags")
  if (!is.logical(x$flagged)) {
    stop("Invalid `hsps_flags`: `flagged` must be logical.", call. = FALSE)
  }
  x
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

#' @rdname qtldeep-classes
new_hsps_visitscores <- function(x) {
  stopifnot(is.list(x))
  structure(x, class = "hsps_visitscores")
}

#' @rdname qtldeep-classes
validate_hsps_visitscores <- function(x) {
  check_fields(x, c("score", "residuals", "masked_residuals",
                    "contributions", "directions", "weight"),
               "hsps_visitscores")
  if (length(x$score) != nrow(x$contributions)) {
    stop("Invalid `hsps_visitscores`: scores and contributions differ ",
         "in length.", call. = FALSE)
  }
  x
}

#' @rdname qtldeep-classes
new_hsps_inspection <- function(x, class = character()) {
  stopifnot(is.list(x))
  structure(x, class = c(class, "hsps_inspection"))
}

#' @rdname qtldeep-classes
validate_hsps_inspection <- function(x) {
  check_fields(x, c("level", "id", "summary", "attributes",
                    if (identical(x$level, "site")) "patients" else "visits"),
               "hsps_inspection")
  x
}

#' @rdname qtldeep-classes
new_hsps <- function(x, class = character()) {
  stopifnot(is.list(x))
  structure(x, class = c(class, "hsps"))
}

#' @rdname qtldeep-classes
validate_hsps <- function(x) {
  check_fields(x, c("method", "flags", "directions", "attributes", "params",
                    "residuals", "data_ref", "counts"), "hsps")
  if (!inherits(x$data_ref, "hsps_dataref")) {
    stop("Invalid `hsps`: `data_ref` must be an hsps_dataref.",
         call. = FALSE)
  }
  x
}

#' @rdname qtldeep-classes
validate_hsps_funnel <- function(x) {
  validate_hsps(x)
  check_fields(x, c("site_funnel", "patient_funnel", "attribute_scores",
                    "patient_attribute_scores", "thresholds", "exposure",
                    "transform"), "hsps_funnel")
  x
}

#' @rdname qtldeep-classes
validate_hsps_ecdf <- function(x) {
  validate_hsps(x)
  check_fields(x, c("patient_scores", "site_scores", "threshold", "g1",
                    "g2", "trim"), "hsps_ecdf")
  if (!inherits(x$threshold, "hsps_threshold") ||
      !inherits(x$flags, "hsps_flags")) {
    stop("Invalid `hsps_ecdf`: `threshold` and `flags` must be ",
         "hsps_threshold and hsps_flags objects.", call. = FALSE)
  }
  x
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
