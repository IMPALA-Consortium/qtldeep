`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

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

#' Check that torch and its backend are installed
#'
#' The backend (lantern / libtorch) is installed separately via
#' `torch::install_torch()` and cannot load in the session that installed it,
#' the usual cause of the "Lantern is not loaded" error.
#'
#' @return `TRUE`, invisibly; errors otherwise.
#' @keywords internal
check_torch_backend <- function() {
  if (!requireNamespace("torch", quietly = TRUE)) {
    stop("Package 'torch' is required; install it with ",
         "install.packages('torch').", call. = FALSE)
  }
  if (!torch::torch_is_installed()) {
    stop("The torch backend (lantern/libtorch) is not installed. Run\n",
         "  torch::install_torch()\n",
         "and then RESTART the R session before fitting models. On ",
         "Databricks or other DBFS-backed systems, install to local disk ",
         "(DBFS cannot host shared libraries):\n",
         '  Sys.setenv(TORCH_HOME = "/local_disk0/torch-home")\n',
         "  torch::install_torch()",
         call. = FALSE)
  }
  invisible(TRUE)
}

directions_valid <- c("two-sided", "under", "over")

#' Validate and recycle risk directions
#'
#' @param directions Character vector of `"two-sided"`, `"under"`, `"over"`.
#' @param p Number of attributes to recycle to.
#' @return Character vector of length `p`.
#' @keywords internal
check_directions <- function(directions, p) {
  directions <- match.arg(directions, directions_valid, several.ok = TRUE)
  rep_len(directions, p)
}

#' Validate attribute names
#'
#' @param attributes Requested attributes, or `NULL` for all.
#' @param available Scored attributes.
#' @return The attributes to use.
#' @keywords internal
check_attributes <- function(attributes, available) {
  attributes <- attributes %||% available
  unknown <- setdiff(attributes, available)
  if (length(unknown) > 0L) {
    stop("Unknown attributes: ", paste(unknown, collapse = ", "),
         call. = FALSE)
  }
  attributes
}

#' Validate site identifiers
#'
#' @param site_id Requested sites.
#' @param available Known sites.
#' @return `site_id`, invisibly; errors on unknown sites.
#' @keywords internal
check_site_id <- function(site_id, available) {
  unknown <- setdiff(site_id, available)
  if (length(unknown) > 0L) {
    stop("Unknown sites: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  invisible(site_id)
}

#' Check for a funnel scoring result
#'
#' @param x Object to check.
#' @return `x`, invisibly; errors unless it is an `hsps_funnel` object.
#' @keywords internal
check_hsps <- function(x) {
  if (!inherits(x, "hsps_funnel")) {
    stop("`x` must come from hsps() or score() with method = \"funnel\".",
         call. = FALSE)
  }
  invisible(x)
}
