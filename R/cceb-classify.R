#' Classify the households of a survey
#'
#' Adds the CCEB score and economic class of each household to a survey. The
#' unit is the household, so `data` must have one row per household.
#'
#' @param data A data frame with one row per household and no columns named
#'   `cceb_score` or `cceb_class`.
#' @param mapping A named character vector that links every item of the edition
#'   to a different column. Names are item slugs and values are column names in
#'   `data`, as in `c(bathrooms = "v0211")`.
#' @param edition A whole-number CCEB edition identifier. Required.
#'
#' @return `data` with two more columns.
#'   * `cceb_score`: integer, the sum of the points of all items.
#'   * `cceb_class`: factor whose levels are all the classes of the edition,
#'     from highest to lowest.
#'
#' @details
#' Points decide the class. Income is not an input, and mapping it is an error.
#'
#' `cceb_get("points", edition = ...)` lists the items of an edition in the
#' column `variable`. The column `block` tells which values each item takes.
#'
#' * `count_item`: how many the household has, as non-negative whole numbers.
#'   Values above 4 earn the points of 4. Recode codes such as 9 or 99 for
#'   "not informed" to `NA` first.
#' * `binary_item` and `public_service`: `TRUE`/`FALSE` or 1/0. Other codings,
#'   such as 1 for yes and 2 for no, are errors. Recode them first.
#' * `education`: the slugs in the column `level`, as character or factor.
#'
#' The same item can change block between editions. For example,
#' `washing_machine` is a count in 2024 and binary in 2026. A 0/1 column that
#' only says whether the household has the item is not a count. The function
#' cannot detect it, and households with two or more would score too low.
#'
#' A household with a missing value (`NA`, `NaN`, or a missing code declared by
#' `haven::labelled_spss()`) in any item gets `NA` in both columns. The function
#' then gives a warning of class `criteriobrasil_missing_items` with the number
#' of households and the items.
#'
#' Counts of 8 or more are scored as published, with a warning of class
#' `criteriobrasil_large_counts`, because they are often codes for missing
#' answers.
#'
#' A score outside every published cutoff is kept, and its class is `NA`. The
#' function then gives a warning of class
#' `criteriobrasil_score_outside_cutoffs`. This happens to score 0 in the 2018
#' edition, whose lowest class starts at 1 point.
#'
#' In the 2013 and 2014 editions, the published income has the classes A and DE,
#' while the cutoffs have A1, A2, D, and E. Combine the classes before you join
#' the two, or the join drops those households. With
#' `class <- result$cceb_class`:
#'
#' ```r
#' levels(class)[levels(class) %in% c("A1", "A2")] <- "A"
#' levels(class)[levels(class) %in% c("D", "E")] <- "DE"
#' ```
#'
#' The published distribution of these editions keeps A1 and A2 and combines only
#' D and E, so skip the first line to join it.
#'
#' Classes are not comparable across regimes. The editions of 2003, 2008 to
#' 2014, 2015 to 2024, and 2026 use different items, points, and cutoffs.
#'
#' @seealso [cceb_score_table()] to see the points and cutoffs of an edition,
#'   and [cceb_get()] to download them.
#'
#' @examplesIf interactive()
#' survey <- data.frame(
#'   household = c("a", "b"),
#'   n_bathrooms = c(1, 3),
#'   n_cars = c(0, 2),
#'   n_fridges = c(1, 1),
#'   n_computers = c(0, 2),
#'   has_dishwasher = c(FALSE, TRUE),
#'   has_washer = c(FALSE, TRUE),
#'   has_microwave = c(TRUE, TRUE),
#'   has_piped_water = c(TRUE, TRUE),
#'   has_domestic_worker = c(FALSE, FALSE),
#'   education = c("incomplete_high_school", "higher_education_degree")
#' )
#'
#' mapping <- c(
#'   bathrooms = "n_bathrooms",
#'   automobiles = "n_cars",
#'   refrigerators = "n_fridges",
#'   personal_computers = "n_computers",
#'   dishwasher = "has_dishwasher",
#'   washing_machine = "has_washer",
#'   microwave = "has_microwave",
#'   piped_water = "has_piped_water",
#'   domestic_service = "has_domestic_worker",
#'   householder_education = "education"
#' )
#'
#' result <- cceb_classify(survey, mapping, edition = 2026)
#' result[c("household", "cceb_score", "cceb_class")]
#'
#' # Item slugs and education levels of the edition
#' cceb_get("points", edition = 2026)
#'
#' @export
cceb_classify <- function(data, mapping, edition) {
  edition <- cceb_validate_edition(edition, required = TRUE)
  cceb_validate_availability(c("points", "cutoffs"), edition)
  cceb_validate_survey(data)
  cceb_validate_mapping(mapping, data)

  points <- cceb_get_one("points", edition)
  cutoffs <- cceb_get_one("cutoffs", edition)
  items <- unique(points$variable)
  cceb_validate_mapped_items(names(mapping), items, edition)

  call <- rlang::current_env()
  item_points <- lapply(items, function(item) {
    column <- mapping[[item]]
    return(cceb_item_points(
      data[[column]],
      points = points[points$variable == item, ],
      column = column,
      call = call
    ))
  })
  score <- Reduce(`+`, item_points)
  class <- cceb_score_class(score, cutoffs)

  incomplete <- items[vapply(item_points, anyNA, logical(1))]
  if (length(incomplete) > 0L) {
    cli::cli_warn(
      c(
        "{sum(is.na(score))} household{?s} with missing items {?has/have} no
        score or class.",
        "i" = "Items with missing values: {.val {incomplete}}."
      ),
      class = "criteriobrasil_missing_items"
    )
  }

  cceb_warn_large_counts(data, mapping, points)

  outside <- score[!is.na(score) & is.na(class)]
  if (length(outside) > 0L) {
    cli::cli_warn(
      c(
        "{length(outside)} household{?s} {?has/have} a score outside the
        cutoffs of edition {edition} and no class.",
        "i" = "Scores outside the cutoffs: {sort(unique(outside))}."
      ),
      class = "criteriobrasil_score_outside_cutoffs"
    )
  }

  data$cceb_score <- score
  data$cceb_class <- class
  return(data)
}


# Argument validation ---------------------------------------------------------

cceb_validate_survey <- function(data, call = rlang::caller_env()) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}.",
      call = call
    )
  }

  reserved <- intersect(c("cceb_score", "cceb_class"), names(data))
  if (length(reserved) > 0L) {
    cli::cli_abort(
      c(
        "{.arg data} already has the column{?s} {.field {reserved}}.",
        "i" = "Rename or remove {cli::qty(reserved)}{?it/them} first."
      ),
      call = call
    )
  }

  return(invisible())
}

cceb_validate_mapping <- function(mapping, data, call = rlang::caller_env()) {
  valid <- is.character(mapping) &&
    rlang::is_named(mapping) &&
    !anyNA(mapping)

  if (!valid) {
    cli::cli_abort(
      c(
        "{.arg mapping} must be a named character vector without missing
        values.",
        "i" = "Names are items and values are columns, for example
        {.code c(bathrooms = \"v0211\")}."
      ),
      call = call
    )
  }

  items <- unique(names(mapping)[duplicated(names(mapping))])
  if (length(items) > 0L) {
    cli::cli_abort(
      "{.arg mapping} has more than one column for {.val {items}}.",
      call = call
    )
  }

  columns <- unique(mapping[duplicated(mapping)])
  if (length(columns) > 0L) {
    cli::cli_abort(
      "{.arg mapping} uses {.field {columns}} for more than one item.",
      call = call
    )
  }

  columns <- intersect(mapping, names(data)[duplicated(names(data))])
  if (length(columns) > 0L) {
    cli::cli_abort(
      "{.arg data} has more than one column named {.field {columns}}.",
      call = call
    )
  }

  columns <- setdiff(mapping, names(data))
  if (length(columns) > 0L) {
    cli::cli_abort(
      "{.arg mapping} uses columns absent from {.arg data}:
      {.field {columns}}.",
      call = call
    )
  }

  return(invisible())
}

cceb_validate_mapped_items <- function(
  mapped,
  items,
  edition,
  call = rlang::caller_env()
) {
  absent <- setdiff(items, mapped)
  unknown <- setdiff(mapped, items)

  if (length(absent) > 0L || length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "{.arg mapping} must name exactly the items of edition {edition}.",
        "x" = if (length(absent) > 0L) "Absent items: {.val {absent}}.",
        "x" = if (length(unknown) > 0L) {
          "Not items of this edition: {.val {unknown}}."
        },
        "i" = "See {.code cceb_get(\"points\", edition = {edition})}."
      ),
      call = call
    )
  }

  return(invisible())
}


# Scoring ---------------------------------------------------------------------

# Points of one item for each household, `NA` where the value is missing.
# `points` has the rows of that item in one edition.
cceb_item_points <- function(values, points, column, call) {
  # Without bit64 loaded, base R reads the bits of an integer64 as doubles.
  if (inherits(values, "integer64")) {
    cli::cli_abort(
      c(
        "Column {.field {column}} must not be {.cls integer64}.",
        "i" = "Load bit64 and convert it with {.code as.numeric()}."
      ),
      call = call
    )
  }

  # Before any conversion, which would drop missing codes declared by a class.
  missing <- cceb_is_missing(values)
  if (is.factor(values)) {
    values <- as.character(values)
  } else if (is.numeric(values)) {
    values <- as.numeric(unclass(values))
  } else if (is.character(values)) {
    values <- as.character(unclass(values))
  }

  if (all(missing)) {
    return(rep(NA_integer_, length(values)))
  }
  values[missing] <- NA

  block <- points$block[[1L]]
  valid <- switch(
    block,
    count_item = cceb_is_count(values),
    education = is.character(values) & values %in% points$level,
    (is.numeric(values) | is.logical(values)) & values %in% c(0, 1)
  )
  invalid <- unique(values[!missing & !valid])

  if (length(invalid) > 0L) {
    expected <- switch(
      block,
      count_item = "a non-negative whole number",
      education = "one of {.or {.val {points$level}}}",
      "{.code TRUE}/{.code FALSE} or 1/0, recoded if needed"
    )
    cli::cli_abort(
      c(
        paste0("Item {.val {points$variable[[1L]]}} must be ", expected, "."),
        "x" = "Column {.field {column}} has invalid values, such as
        {.val {utils::head(invalid, 5L)}}."
      ),
      call = call
    )
  }

  level <- switch(
    block,
    count_item = c("0", "1", "2", "3", "4_plus")[pmin(values, 4) + 1],
    education = values,
    c("does_not_have", "has")[values + 1]
  )
  return(points$points[match(level, points$level)])
}

# SPSS missing codes are attributes of haven::labelled_spss(). `is.na()` only
# sees them when haven is loaded.
cceb_is_missing <- function(values) {
  if (!inherits(values, "haven_labelled_spss")) {
    return(is.na(values))
  }

  range <- attr(values, "na_range", exact = TRUE)
  codes <- attr(values, "na_values", exact = TRUE)
  plain <- unclass(values)

  missing <- is.na(values) | plain %in% codes
  if (!is.null(range)) {
    missing <- missing | (plain >= range[[1L]] & plain <= range[[2L]])
  }
  return(missing)
}

# Surveys often store codes such as 9 or 99 for answers that are missing.
cceb_warn_large_counts <- function(data, mapping, points) {
  items <- unique(points$variable[points$block == "count_item"])
  large <- lapply(mapping[items], function(column) {
    values <- data[[column]]
    return(!cceb_is_missing(values) & as.numeric(unclass(values)) >= 8)
  })
  households <- sum(Reduce(`|`, large))

  if (households > 0L) {
    items <- items[vapply(large, any, logical(1))]
    cli::cli_warn(
      c(
        "{households} household{?s} {?has/have} counts of 8 or more, scored as
        4 or more.",
        "i" = "Items: {.val {items}}.",
        "i" = "If these are codes for missing answers, recode them to
        {.code NA}."
      ),
      class = "criteriobrasil_large_counts"
    )
  }

  return(invisible())
}

cceb_is_count <- function(values) {
  if (!is.numeric(values)) {
    return(rep(FALSE, length(values)))
  }

  return(is.finite(values) & values >= 0 & values == floor(values))
}

cceb_score_class <- function(score, cutoffs) {
  cutoffs <- cutoffs[order(cutoffs$class_order), ]
  class <- rep(NA_character_, length(score))

  for (row in seq_len(nrow(cutoffs))) {
    inside <- score >= cutoffs$points_min[[row]] &
      score <= cutoffs$points_max[[row]]
    class[which(inside)] <- cutoffs$class[[row]]
  }

  return(factor(class, levels = cutoffs$class))
}
