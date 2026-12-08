#' Shared parameters
#'
#' @param site_id,subject_id,visit Names of the identifier columns.
#' @param directions Per-attribute risk directions (`"two-sided"`, `"under"`
#'   or `"over"`); recycled.
#' @name shared-params
#' @keywords internal
NULL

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
