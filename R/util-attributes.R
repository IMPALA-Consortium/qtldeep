#' Data types of attributes
#'
#' Derives the data type of every attribute from its column: numeric
#' attributes are `"continuous"`, or `"skewed"` when named in `skewed`;
#' ordered factors are `"ordinal"`; other factors, character and logical
#' columns are `"binary"` with two levels and `"nominal"` with more.
#'
#' Levels are the factor levels, `FALSE` and `TRUE` for logical columns and
#' the sorted values of character columns. The second level of a binary
#' attribute is coded 1.
#'
#' @param data Data frame.
#' @param attributes Attribute columns.
#' @param skewed Optional names of positive, skewed numeric attributes.
#' @return A list with `types`, the data type named by attribute, and
#'   `levels`, the levels of every categorical attribute.
#' @keywords internal
attribute_kinds <- function(data, attributes, skewed = NULL) {
  # See ADR-0009 and ADR-0016.
  missing_cols <- setdiff(attributes, names(data))
  if (length(missing_cols) > 0L) {
    stop("`data` is missing columns: ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  if (!is.null(skewed) && !is.character(skewed)) {
    stop("`skewed` must be a character vector of attribute names.",
         call. = FALSE)
  }
  unknown <- setdiff(skewed, attributes)
  if (length(unknown) > 0L) {
    stop("`skewed` names attributes that are not modelled: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  types <- stats::setNames(character(length(attributes)), attributes)
  levels <- list()
  for (a in attributes) {
    x <- data[[a]]
    if (is.numeric(x)) {
      types[[a]] <- if (a %in% skewed) "skewed" else "continuous"
      next
    }
    if (a %in% skewed) {
      stop("Skewed attributes must be numeric: ", a, call. = FALSE)
    }
    if (!is.factor(x) && !is.character(x) && !is.logical(x)) {
      stop("Attributes must be numeric, logical, factor or character: ", a,
           call. = FALSE)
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
    types[[a]] <- if (is.ordered(x)) {
      "ordinal"
    } else if (length(attribute_levels) == 2L) {
      "binary"
    } else {
      "nominal"
    }
    levels[[a]] <- attribute_levels
  }
  list(types = types, levels = levels)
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
    if (types[[a]] %in% c("continuous", "skewed")) {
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
