numeric_types <- c("continuous", "skewed", "count", "cumulative_count")
categorical_types <- c("binary", "nominal", "ordinal")

#' Data types of attributes
#'
#' Derives the data type of every attribute from its column and `types`:
#' numeric attributes are `"continuous"` unless `types` names them
#' `"skewed"`, `"count"` or `"cumulative_count"`; ordered factors are
#' `"ordinal"`; other factors, character and logical columns are `"binary"`
#' with two levels and `"nominal"` with more. An ordered factor typed
#' `"binary"` or `"nominal"` is treated as unordered.
#'
#' Levels are the factor levels, `FALSE` and `TRUE` for logical columns and
#' the sorted values of character columns. The second level of a binary
#' attribute is coded 1.
#'
#' @param data Data frame.
#' @param attributes Attribute columns.
#' @param types Optional data types named by attribute.
#' @return A list with `types`, the data type named by attribute, and
#'   `levels`, the levels of every categorical attribute.
#' @keywords internal
attribute_kinds <- function(data, attributes, types = NULL) {
  # See ADR-0009, ADR-0016 and ADR-0017.
  missing_cols <- setdiff(attributes, names(data))
  if (length(missing_cols) > 0L) {
    stop("`data` is missing columns: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  check_named_settings(types, attributes, "types",
                       c(numeric_types, categorical_types))
  out <- stats::setNames(character(length(attributes)), attributes)
  levels <- list()
  for (a in attributes) {
    x <- data[[a]]
    given <- if (a %in% names(types)) types[[a]] else NA_character_
    if (is.numeric(x)) {
      if (given %in% categorical_types) {
        stop("Categorical attributes must be factor, logical or character ",
             "columns: ", a, "; convert numeric codes to a factor.",
             call. = FALSE)
      }
      out[[a]] <- if (is.na(given)) "continuous" else given
      next
    }
    if (!is.factor(x) && !is.character(x) && !is.logical(x)) {
      stop("Attributes must be numeric, logical, factor or character: ", a,
           call. = FALSE)
    }
    if (given %in% numeric_types) {
      stop("Numeric types need a numeric column: ", a, call. = FALSE)
    }
    attribute_levels <- if (is.factor(x)) {
      base::levels(x)
    } else if (is.logical(x)) {
      c("FALSE", "TRUE")
    } else {
      sort(unique(x[!is.na(x)]))
    }
    if (length(attribute_levels) < 2L) {
      stop("Categorical attribute `", a, "` needs at least two levels.",
           call. = FALSE)
    }
    kind <- if (is.ordered(x) && given %in% c(NA, "ordinal")) {
      "ordinal"
    } else if (length(attribute_levels) == 2L) {
      "binary"
    } else {
      "nominal"
    }
    if (!is.na(given) && given != kind) {
      stop("`types` does not match the column of `", a, "`: ", given,
           " given, ", kind, " found.", call. = FALSE)
    }
    out[[a]] <- kind
    levels[[a]] <- attribute_levels
  }
  list(types = out, levels = levels)
}

#' Check a named settings vector
#'
#' @param x Character vector named by attribute, or `NULL`.
#' @param attributes Attribute names.
#' @param arg Argument name used in errors.
#' @param valid Allowed values.
#' @return `x`, invisibly; errors otherwise.
#' @keywords internal
check_named_settings <- function(x, attributes, arg, valid) {
  if (length(x) == 0L) {
    return(invisible(x))
  }
  if (!is.character(x) || is.null(names(x)) || any(names(x) == "")) {
    stop("`", arg, "` must be a character vector named by attribute.",
         call. = FALSE)
  }
  unknown <- setdiff(names(x), attributes)
  if (length(unknown) > 0L) {
    stop("`", arg, "` names attributes that are not modelled: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  unsupported <- setdiff(x, valid)
  if (length(unsupported) > 0L) {
    stop("Unsupported values in `", arg, "`: ",
         paste(unsupported, collapse = ", "), call. = FALSE)
  }
  invisible(x)
}

# Default transformation, loss and residuals per data type (ADR-0017).
setting_defaults <- rbind(
  continuous = c(transform = "none", loss = "huber", residuals = "sd"),
  skewed = c(transform = "log", loss = "huber", residuals = "sd"),
  count = c(transform = "none", loss = "poisson", residuals = "poisson"),
  cumulative_count = c(transform = "none", loss = "huber", residuals = "sd"),
  ordinal = c(transform = "rank", loss = "huber", residuals = "sd"),
  binary = c(transform = "indicator", loss = "bce", residuals = "brier"),
  nominal = c(transform = "indicator", loss = "cross_entropy",
              residuals = "brier")
)

numeric_settings <- list(transform = c("none", "log", "sqrt"),
                         loss = c("huber", "mse", "poisson"),
                         residuals = c("sd", "poisson", "deviance"))

# Settings allowed per data type.
setting_choices <- list(
  continuous = numeric_settings,
  skewed = numeric_settings,
  count = numeric_settings,
  cumulative_count = numeric_settings,
  ordinal = list(transform = "rank", loss = c("huber", "mse"),
                 residuals = "sd"),
  binary = list(transform = "indicator", loss = "bce",
                residuals = c("brier", "pearson")),
  nominal = list(transform = "indicator", loss = "cross_entropy",
                 residuals = "brier")
)

#' Loss of every attribute
#'
#' @param loss `NULL` for the defaults of the data types, one loss for all
#'   numeric and ordinal attributes, or a vector named by attribute.
#' @param types Data types named by attribute.
#' @return Named character vector with the loss of every attribute.
#' @keywords internal
resolve_loss <- function(loss, types) {
  out <- stats::setNames(setting_defaults[types, "loss"], names(types))
  if (is.null(loss)) {
    return(out)
  }
  if (is.null(names(loss))) {
    if (length(loss) != 1L) {
      stop("`loss` must be one loss or a vector named by attribute.",
           call. = FALSE)
    }
    out[types %in% c(numeric_types, "ordinal")] <- loss
  } else {
    unknown <- setdiff(names(loss), names(types))
    if (length(unknown) > 0L) {
      stop("`loss` names unknown attributes: ",
           paste(unknown, collapse = ", "), call. = FALSE)
    }
    out[names(loss)] <- loss
  }
  unsupported <- setdiff(loss, loss_valid)
  if (length(unsupported) > 0L) {
    stop("Unsupported losses: ", paste(unsupported, collapse = ", "),
         call. = FALSE)
  }
  out
}

#' Transformation, loss and scoring method of every attribute
#'
#' Starts from the defaults of each data type and applies the overrides.
#'
#' @param types Data types named by attribute.
#' @param transform,residuals Optional overrides named by attribute.
#' @param loss Optional loss override, see [resolve_loss()].
#' @param with_loss Include the loss; `FALSE` for scoring only.
#' @return A data frame with `attribute`, `type`, `transform`, `loss` (with
#'   `with_loss`), `residuals` and `overridden`, the settings that differ
#'   from the defaults of the type.
#' @keywords internal
resolve_settings <- function(types, transform = NULL, residuals = NULL,
                             loss = NULL, with_loss = TRUE) {
  attributes <- names(types)
  check_named_settings(transform, attributes, "transform",
                       numeric_settings$transform)
  check_named_settings(residuals, attributes, "residuals",
                       c("sd", "poisson", "deviance", "brier", "pearson"))
  defaults <- setting_defaults[types, , drop = FALSE]
  out <- data.frame(attribute = attributes, type = unname(types),
                    defaults, row.names = NULL, stringsAsFactors = FALSE)
  out$transform[match(names(transform), attributes)] <- transform
  out$residuals[match(names(residuals), attributes)] <- residuals
  out$loss <- unname(resolve_loss(loss, types))
  settings <- c("transform", if (with_loss) "loss", "residuals")
  problems <- character()
  for (i in seq_len(nrow(out))) {
    choices <- setting_choices[[out$type[i]]]
    for (s in settings) {
      if (!out[[s]][i] %in% choices[[s]]) {
        problems <- c(problems, sprintf("%s: %s %s for a %s attribute",
                                        out$attribute[i], s, out[[s]][i],
                                        out$type[i]))
      }
    }
    if (out$transform[i] %in% c("log", "sqrt") &&
        (out$residuals[i] %in% c("poisson", "deviance") ||
         (with_loss && out$loss[i] == "poisson"))) {
      problems <- c(problems, sprintf(
        "%s: Poisson loss and residuals need transform none", out$attribute[i]
      ))
    }
  }
  if (length(problems) > 0L) {
    stop("Settings that do not suit their attribute: ",
         paste(problems, collapse = "; "), call. = FALSE)
  }
  out$overridden <- vapply(seq_len(nrow(out)), function(i) {
    differs <- vapply(settings, function(s) {
      out[[s]][i] != defaults[i, s]
    }, logical(1L))
    paste(settings[differs], collapse = ", ")
  }, character(1L))
  out[c("attribute", "type", settings, "overridden")]
}

#' Attributes that must not be negative
#'
#' @param settings Settings of every attribute, see [resolve_settings()].
#' @return `TRUE` for counts, log or square root transformed attributes and
#'   attributes with Poisson loss or residuals.
#' @keywords internal
non_negative_settings <- function(settings) {
  poisson_loss <- if (is.null(settings$loss)) FALSE else
    settings$loss == "poisson"
  settings$type %in% c("count", "cumulative_count") |
    settings$transform %in% c("log", "sqrt") |
    settings$residuals %in% c("poisson", "deviance") | poisson_loss
}

#' Print attribute settings
#'
#' @param settings Settings of every attribute, see [resolve_settings()].
#' @return `settings`, invisibly.
#' @keywords internal
print_settings <- function(settings) {
  shown <- settings
  if (all(shown$overridden == "")) shown$overridden <- NULL
  lines <- utils::capture.output(print.data.frame(shown, row.names = FALSE))
  cat(paste0("  ", lines), sep = "\n")
  invisible(settings)
}

#' Columns of the encoded attributes
#'
#' @param types Data type named by attribute, see [attribute_kinds()].
#' @param levels Levels of the categorical attributes.
#' @return A character vector with the attribute of every column, named by
#'   column: the attribute name, or `<attribute>_<level>` for each level of
#'   a nominal attribute.
#' @keywords internal
attribute_columns <- function(types, levels) {
  columns <- lapply(names(types), function(a) {
    if (types[[a]] == "nominal") paste0(a, "_", levels[[a]]) else a
  })
  stats::setNames(rep(names(types), lengths(columns)), unlist(columns))
}

#' Encode attributes as numbers
#'
#' Numeric attributes are kept, ordinal attributes become their rank 1 to k,
#' binary attributes 0 and 1, and nominal attributes one indicator per
#' level. Missing values stay missing, in all indicators of a nominal
#' attribute.
#'
#' @param data Data frame.
#' @inheritParams attribute_columns
#' @return A numeric matrix with the columns of [attribute_columns()].
#' @keywords internal
encode_attributes <- function(data, types, levels) {
  columns <- attribute_columns(types, levels)
  out <- matrix(NA_real_, nrow(data), length(columns),
                dimnames = list(NULL, names(columns)))
  for (a in names(types)) {
    x <- data[[a]]
    if (types[[a]] %in% numeric_types) {
      out[, a] <- as.numeric(x)
      next
    }
    code <- match(as.character(x), levels[[a]])
    unknown <- !is.na(x) & is.na(code)
    if (any(unknown)) {
      stop("Attribute `", a, "` has unknown levels: ",
           paste(unique(as.character(x[unknown])), collapse = ", "),
           call. = FALSE)
    }
    if (types[[a]] == "ordinal") {
      out[, a] <- code
    } else if (types[[a]] == "binary") {
      out[, a] <- code - 1
    } else {
      level_columns <- names(columns)[columns == a]
      out[, level_columns] <- 1 * outer(code, seq_along(levels[[a]]), `==`)
    }
  }
  out
}
