# Offline release -------------------------------------------------------------

.local_cceb_release <- function(env = parent.frame()) {
  cache <- criteriobrasil:::.cceb_asset_cache
  rm(list = ls(cache, all.names = TRUE), envir = cache)

  testthat::local_mocked_bindings(
    .cceb_download_file = function(url, destination) {
      file.copy(testthat::test_path("fixtures", basename(url)), destination)
    },
    .package = "criteriobrasil",
    .env = env
  )
}


# Expectation helpers ---------------------------------------------------------

# Checks a cli error raised on behalf of `fun` whose message has every `text`.
.expect_cli_error <- function(object, text, fun = "cceb_classify") {
  cnd <- expect_error(object, class = "rlang_error")
  if (!inherits(cnd, "rlang_error")) {
    return(invisible())
  }

  message <- gsub("\\s+", " ", conditionMessage(cnd))
  for (one in text) {
    expect_match(message, one, fixed = TRUE)
  }
  expect_identical(rlang::call_name(cnd$call), fun)
  return(invisible(message))
}

# Returns the value and every warning, so that tests can count them.
.collect_warnings <- function(expr) {
  warnings <- list()
  value <- withCallingHandlers(
    expr,
    warning = function(cnd) {
      warnings[[length(warnings) + 1L]] <<- cnd
      tryInvokeRestart("muffleWarning")
    }
  )
  return(list(value = value, warnings = warnings))
}

.expect_classified <- function(survey, mapping, edition, score, class) {
  run <- .collect_warnings(cceb_classify(survey, mapping, edition = edition))
  expect_length(run$warnings, 0L)
  expect_identical(run$value$cceb_score, score)
  expect_identical(as.character(run$value$cceb_class), class)
}

.count_present <- function(values, message) {
  return(sum(vapply(values, grepl, logical(1), x = message, fixed = TRUE)))
}


# Hand-worked households ------------------------------------------------------

# Columns are named after the items for readability; `.as_survey()` renames them
# to the survey codes used in the mapping.
.as_survey <- function(households, mapping) {
  names(households) <- unname(mapping[names(households)])
  return(households)
}

.mapping_2003 <- c(
  householder_education = "v11",
  color_televisions = "v01",
  radios = "v02",
  bathrooms = "v03",
  automobiles = "v04",
  domestic_service = "v05",
  vacuum_cleaners = "v06",
  washing_machine = "v07",
  video_players = "v08",
  refrigerators = "v09",
  freezer = "v10"
)

.mapping_2008 <- .mapping_2003[names(.mapping_2003) != "vacuum_cleaners"]

.mapping_2015 <- c(
  piped_water = "v14",
  paved_street = "v15",
  householder_education = "v13",
  bathrooms = "v01",
  domestic_service = "v02",
  automobiles = "v03",
  personal_computers = "v04",
  dishwasher = "v05",
  refrigerators = "v06",
  freezer = "v07",
  washing_machine = "v08",
  dvd = "v09",
  microwave = "v10",
  motorcycles = "v11",
  clothes_dryer = "v12"
)

.mapping_2026 <- c(
  bathrooms = "v04",
  automobiles = "v01",
  refrigerators = "v02",
  personal_computers = "v03",
  dishwasher = "v05",
  washing_machine = "v06",
  microwave = "v07",
  piped_water = "v08",
  domestic_service = "v09",
  householder_education = "v10"
)

# Education levels of the editions before 2026, from lowest to highest.
.education_old <- c(
  "no_schooling_or_incomplete_elementary_school",
  "elementary_school_diploma_or_incomplete_middle_school",
  "middle_school_diploma_or_incomplete_high_school",
  "high_school_diploma_or_incomplete_higher_education",
  "higher_education_degree"
)

.education_2026 <- c(
  "no_schooling",
  "incomplete_elementary_school",
  "elementary_school_diploma",
  "incomplete_high_school",
  "high_school_diploma",
  "incomplete_higher_education",
  "higher_education_degree"
)

.survey_2015 <- function() {
  # Rows: minimum, maximum, DE/C2 border (16 | 17), B1/A border (44 | 45).
  households <- data.frame(
    bathrooms = c(0, 4, 1, 1, 2, 2),
    domestic_service = c(0, 4, 0, 0, 0, 0),
    automobiles = c(0, 4, 0, 0, 2, 2),
    personal_computers = c(0, 5, 0, 0, 2, 2),
    dishwasher = c(0, 4, 0, 0, 1, 1),
    refrigerators = c(0, 4, 1, 1, 1, 1),
    freezer = c(0, 4, 0, 0, 2, 2),
    washing_machine = c(0, 4, 1, 1, 1, 1),
    dvd = c(0, 4, 0, 1, 1, 1),
    microwave = c(0, 4, 0, 0, 1, 1),
    motorcycles = c(0, 4, 1, 1, 0, 1),
    clothes_dryer = c(0, 4, 0, 0, 1, 1),
    householder_education = .education_old[c(1, 5, 3, 3, 4, 4)],
    piped_water = c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE),
    paved_street = c(0, 1, 1, 1, 1, 1)
  )
  return(.as_survey(households, .mapping_2015))
}

.survey_2026 <- function() {
  # Rows: minimum, maximum, DE/C2 border (34 | 35), B1/A border (72 | 73).
  households <- data.frame(
    automobiles = c(0L, 4L, 0L, 0L, 1L, 1L),
    refrigerators = c(0, 7, 1, 1, 2, 2),
    personal_computers = c(0, 4, 0, 0, 2, 2),
    bathrooms = c(0, 4, 1, 1, 2, 2),
    dishwasher = c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE),
    washing_machine = c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE),
    microwave = c(0L, 1L, 0L, 0L, 1L, 1L),
    piped_water = c(0, 1, 1, 1, 1, 1),
    domestic_service = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE),
    householder_education = .education_2026[c(1, 7, 2, 3, 3, 4)]
  )
  return(.as_survey(households, .mapping_2026))
}

.score_2026 <- c(0L, 100L, 34L, 35L, 72L, 73L)
.class_2026 <- c("DE", "A", "DE", "C2", "B1", "A")


# Scores and classes ----------------------------------------------------------

test_that("households are classified under the 2003 edition", {
  .local_cceb_release()
  # Rows: minimum, maximum, A2/A1 border (29 | 30), E/D border (5 | 6),
  # B2/B1 border (20 | 21).
  households <- data.frame(
    color_televisions = c(0, 4, 4, 4, 1, 1, 2, 2),
    radios = c(0, 4, 4, 0, 1, 1, 3, 3),
    bathrooms = c(0, 4, 4, 4, 0, 0, 2, 2),
    automobiles = c(0, 4, 4, 4, 0, 0, 1, 1),
    domestic_service = c(0, 4, 4, 4, 0, 0, 0, 0),
    vacuum_cleaners = c(0, 4, 4, 4, 0, 0, 1, 1),
    washing_machine = c(0, 4, 4, 4, 0, 0, 1, 1),
    video_players = c(0, 4, 4, 4, 0, 0, 1, 1),
    refrigerators = c(0, 4, 4, 4, 1, 1, 1, 1),
    freezer = c(0, 4, 4, 4, 0, 0, 0, 1),
    householder_education = .education_old[c(1, 5, 1, 5, 1, 2, 4, 4)]
  )

  .expect_classified(
    .as_survey(households, .mapping_2003),
    .mapping_2003,
    edition = 2003,
    score = c(0L, 34L, 29L, 30L, 5L, 6L, 20L, 21L),
    class = c("E", "A1", "A2", "A1", "E", "D", "B2", "B1")
  )
})

test_that("households are classified under the 2008 edition", {
  .local_cceb_release()
  # Rows: minimum, maximum, A2/A1 border (41 | 42), E/D border (7 | 8),
  # C2/C1 border (17 | 18).
  households <- data.frame(
    color_televisions = c(0, 4, 0, 0, 1, 1, 2, 3),
    radios = c(0, 4, 4, 4, 2, 3, 1, 1),
    bathrooms = c(0, 4, 4, 4, 0, 0, 1, 1),
    automobiles = c(0, 4, 4, 4, 0, 0, 0, 0),
    domestic_service = c(0, 4, 1, 4, 0, 0, 0, 0),
    washing_machine = c(0, 4, 4, 4, 0, 0, 1, 1),
    video_players = c(0, 4, 4, 4, 0, 0, 1, 1),
    refrigerators = c(0, 4, 4, 4, 1, 1, 1, 1),
    freezer = c(0, 4, 4, 4, 0, 0, 0, 0),
    householder_education = .education_old[c(1, 5, 5, 5, 1, 1, 3, 3)]
  )

  .expect_classified(
    .as_survey(households, .mapping_2008),
    .mapping_2008,
    edition = 2008,
    score = c(0L, 46L, 41L, 42L, 7L, 8L, 17L, 18L),
    class = c("E", "A1", "A2", "A1", "E", "D", "C2", "C1")
  )
})

test_that("households are classified under the 2015 edition", {
  .local_cceb_release()

  .expect_classified(
    .survey_2015(),
    .mapping_2015,
    edition = 2015,
    score = c(0L, 100L, 16L, 17L, 44L, 45L),
    class = c("DE", "A", "DE", "C2", "B1", "A")
  )
})

test_that("households are classified under the 2026 edition", {
  .local_cceb_release()

  .expect_classified(
    .survey_2026(),
    .mapping_2026,
    edition = 2026,
    score = .score_2026,
    class = .class_2026
  )
})

test_that("every level adds its published points in every edition", {
  .local_cceb_release()
  all_points <- readRDS(test_path("fixtures", "cceb_points.rds"))

  for (edition in unique(all_points$edition_id)) {
    points <- all_points[all_points$edition_id == edition, ]
    items <- unique(points$variable)

    # One household per published level. Every other item stays at its lowest
    # level, which is worth zero points in all editions.
    survey <- lapply(items, function(item) {
      rows <- points$variable == item
      level <- rep(points$level[rows][[1L]], nrow(points))
      level[rows] <- points$level[rows]
      if (item == "householder_education") {
        return(level)
      }
      values <- c("0" = 0, "1" = 1, "2" = 2, "3" = 3, "4_plus" = 4)
      return(unname(c(values, does_not_have = 0, has = 1)[level]))
    })
    names(survey) <- items

    result <- suppressWarnings(
      cceb_classify(
        as.data.frame(survey),
        stats::setNames(items, items),
        edition = edition
      ),
      classes = "criteriobrasil_score_outside_cutoffs"
    )
    expect_identical(result$cceb_score, points$points, label = edition)
  }
})

test_that("every class follows the published cutoffs in every edition", {
  .local_cceb_release()
  all_points <- readRDS(test_path("fixtures", "cceb_points.rds"))
  all_cutoffs <- readRDS(test_path("fixtures", "cceb_cutoffs.rds"))

  for (edition in unique(all_points$edition_id)) {
    points <- all_points[all_points$edition_id == edition, ]
    cutoffs <- all_cutoffs[all_cutoffs$edition_id == edition, ]
    items <- unique(points$variable)
    top <- table(factor(points$variable, items)) - 1L

    # Households climb from the lowest to the highest level of every item, one
    # step at a time, first item by item and then across items.
    steps <- unlist(lapply(items, \(item) rep(item, top[[item]])))
    climb <- function(steps) {
      counts <- vapply(
        items,
        \(item) cumsum(c(0, steps == item)),
        numeric(length(steps) + 1)
      )
      return(as.data.frame(counts))
    }
    across <- order(sequence(as.integer(top)))
    survey <- rbind(climb(steps), climb(steps[across]), climb(rev(steps)))
    slugs <- points$level[points$block == "education"]
    survey$householder_education <- slugs[survey$householder_education + 1]

    result <- suppressWarnings(
      cceb_classify(survey, stats::setNames(items, items), edition = edition),
      classes = "criteriobrasil_score_outside_cutoffs"
    )

    expected <- vapply(
      result$cceb_score,
      function(score) {
        inside <- score >= cutoffs$points_min & score <= cutoffs$points_max
        return(if (any(inside)) cutoffs$class[inside] else NA_character_)
      },
      character(1)
    )
    expect_identical(as.character(result$cceb_class), expected, label = edition)
    expect_setequal(stats::na.omit(expected), cutoffs$class)
  }
})


# Shape of the result ---------------------------------------------------------

test_that("the result keeps the input and appends the two columns", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey <- cbind(id = 6:1, survey, points = letters[1:6])
  rownames(survey) <- paste0("household_", 1:6)

  for (data in list(survey, tibble::as_tibble(survey))) {
    result <- cceb_classify(data, .mapping_2026, edition = 2026)

    expect_identical(class(result), class(data))
    expect_named(result, c(names(data), "cceb_score", "cceb_class"))
    expect_identical(result[names(data)], data)
    expect_type(result$cceb_score, "integer")
    expect_s3_class(result$cceb_class, "factor")
  }
})

test_that("a grouped data frame stays grouped", {
  skip_if_not_installed("dplyr")
  .local_cceb_release()
  survey <- dplyr::group_by(.survey_2026(), v08)

  result <- cceb_classify(survey, .mapping_2026, edition = 2026)

  expect_identical(dplyr::group_vars(result), "v08")
  expect_identical(result$cceb_score, .score_2026)
})

test_that("a data frame that keeps extra columns when subset is classified", {
  .local_cceb_release()
  # Like the geometry column of an sf data frame.
  registerS3method(
    "[",
    "test_sticky",
    \(x, i, ...) {
      class(x) <- "data.frame"
      return(x[union(i, "geometry")])
    },
    envir = asNamespace("base")
  )
  survey <- .survey_2026()
  survey$geometry <- rep(list(c(-46.6, -23.5)), nrow(survey))
  class(survey) <- c("test_sticky", "data.frame")

  result <- cceb_classify(survey, .mapping_2026, edition = 2026)

  expect_identical(result$cceb_score, .score_2026)
  expect_identical(result$geometry, survey$geometry)
})

test_that("class levels are all the classes of the edition, in order", {
  .local_cceb_release()
  levels_2015 <- c("A", "B1", "B2", "C1", "C2", "DE")
  levels_2003 <- c("A1", "A2", "B1", "B2", "C", "D", "E")

  result <- cceb_classify(.survey_2015()[1, ], .mapping_2015, edition = 2015)
  expect_identical(levels(result$cceb_class), levels_2015)

  household <- as.data.frame(as.list(
    stats::setNames(rep(0, 11), .mapping_2003)
  ))
  household$v11 <- .education_old[[1]]
  result <- cceb_classify(household, .mapping_2003, edition = 2003)
  expect_identical(levels(result$cceb_class), levels_2003)
})

test_that("data without rows gives a result without rows", {
  .local_cceb_release()
  survey <- .survey_2026()[0, ]

  run <- .collect_warnings(
    cceb_classify(survey, .mapping_2026, edition = 2026)
  )

  expect_length(run$warnings, 0L)
  expect_named(run$value, c(names(survey), "cceb_score", "cceb_class"))
  expect_identical(run$value$cceb_score, integer())
  expect_identical(
    levels(run$value$cceb_class),
    c("A", "B1", "B2", "C1", "C2", "DE")
  )
  expect_length(run$value$cceb_class, 0L)
})


# Item values -----------------------------------------------------------------

test_that("count items reject anything but non-negative whole numbers", {
  .local_cceb_release()
  bad_values <- list(
    logical = c(TRUE, FALSE, NA, TRUE, TRUE, TRUE),
    character = c("0", "4", "1", "1", "2", "2"),
    factor = factor(c(0, 4, 1, 1, 2, 2)),
    negative = c(0, 4, 1, 1, 2, -1),
    fractional = c(0, 4, 1, 1, 2, 1.5),
    infinite = c(0, 4, 1, 1, 2, Inf)
  )

  for (values in bad_values) {
    survey <- .survey_2026()
    survey$v04 <- values
    .expect_cli_error(
      cceb_classify(survey, .mapping_2026, edition = 2026),
      c("bathrooms", "v04")
    )
  }
})

test_that("an item that is a count in 2015 rejects TRUE/FALSE", {
  .local_cceb_release()
  survey <- .survey_2015()
  survey$v08 <- survey$v08 > 0

  .expect_cli_error(
    cceb_classify(survey, .mapping_2015, edition = 2015),
    c("washing_machine", "v08")
  )
})

test_that("binary items and public services reject other codings", {
  .local_cceb_release()
  bad_values <- list(
    one_two = c(2, 1, 2, 2, 1, 1),
    character = c("0", "1", "0", "0", "1", "1"),
    slug = c("does_not_have", rep("has", 5)),
    factor = factor(c(0, 1, 0, 0, 1, 1)),
    fractional = c(0, 1, 0, 0, 1, 0.5),
    negative = c(0, 1, 0, 0, 1, -1)
  )

  for (values in bad_values) {
    survey <- .survey_2026()
    survey$v07 <- values
    .expect_cli_error(
      cceb_classify(survey, .mapping_2026, edition = 2026),
      c("microwave", "v07")
    )

    survey <- .survey_2015()
    survey$v15 <- values
    .expect_cli_error(
      cceb_classify(survey, .mapping_2015, edition = 2015),
      c("paved_street", "v15")
    )
  }
})

# Without bit64 loaded, base R reads the bits of an integer64 as doubles, and
# its missing value as a negative zero.
test_that("integer64 columns are an error that names the column", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey$v07 <- structure(rep(-0, nrow(survey)), class = "integer64")

  .expect_cli_error(
    cceb_classify(survey, .mapping_2026, edition = 2026),
    c("v07", "integer64", "as.numeric()")
  )
})

test_that("education accepts a factor whatever the order of its levels", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey$v10 <- factor(survey$v10, levels = rev(.education_2026))

  .expect_classified(
    survey,
    .mapping_2026,
    edition = 2026,
    score = .score_2026,
    class = .class_2026
  )
})

test_that("education rejects anything but the slugs of the edition", {
  .local_cceb_release()
  slugs <- .survey_2026()$v10
  bad_values <- list(
    empty = replace(slugs, 2, ""),
    other_regime = replace(slugs, 2, .education_old[[4]]),
    label = replace(slugs, 2, "Ensino Superior Completo"),
    codes = c(1, 7, 2, 3, 3, 4),
    code_strings = c("1", "7", "2", "3", "3", "4"),
    factor = factor(replace(slugs, 2, "unknown"))
  )

  for (values in bad_values) {
    survey <- .survey_2026()
    survey$v10 <- values
    .expect_cli_error(
      cceb_classify(survey, .mapping_2026, edition = 2026),
      c("householder_education", "v10", .education_2026)
    )
  }
})

test_that("value errors show at most five offending values", {
  .local_cceb_release()
  survey <- .survey_2026()[rep(1, 7), ]

  counts <- survey
  counts$v04 <- -(101:107)
  message <- .expect_cli_error(
    cceb_classify(counts, .mapping_2026, edition = 2026),
    c("bathrooms", "v04")
  )
  expect_identical(.count_present(101:107, message), 5L)

  binary <- survey
  binary$v07 <- 201:207
  message <- .expect_cli_error(
    cceb_classify(binary, .mapping_2026, edition = 2026),
    c("microwave", "v07")
  )
  expect_identical(.count_present(201:207, message), 5L)

  education <- survey
  education$v10 <- paste0("bad_", 1:7)
  message <- .expect_cli_error(
    cceb_classify(education, .mapping_2026, edition = 2026),
    c("householder_education", "v10")
  )
  expect_identical(.count_present(paste0("bad_", 1:7), message), 5L)
})


# Missing values and scores outside the cutoffs -------------------------------

test_that("households with a missing item get no score and one warning", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey$v04[c(1, 3)] <- NA
  survey$v10[c(3, 5)] <- NA

  run <- .collect_warnings(
    cceb_classify(survey, .mapping_2026, edition = 2026)
  )

  expect_identical(run$value$cceb_score, c(NA, 100L, NA, 35L, NA, 73L))
  expect_identical(
    as.character(run$value$cceb_class),
    c(NA, "A", NA, "C2", NA, "A")
  )

  expect_length(run$warnings, 1L)
  expect_s3_class(run$warnings[[1]], "criteriobrasil_missing_items")
  message <- conditionMessage(run$warnings[[1]])
  expect_match(message, "\\b3\\b")
  expect_match(message, "bathrooms")
  expect_match(message, "householder_education")
  expect_no_match(message, "microwave")
})

test_that("an all-NA logical column counts as missing for every item type", {
  .local_cceb_release()
  columns <- c(
    bathrooms = "v04",
    microwave = "v07",
    householder_education = "v10"
  )

  for (item in names(columns)) {
    survey <- .survey_2026()
    survey[[columns[[item]]]] <- NA

    run <- .collect_warnings(
      cceb_classify(survey, .mapping_2026, edition = 2026)
    )

    expect_identical(run$value$cceb_score, rep(NA_integer_, 6))
    expect_true(all(is.na(run$value$cceb_class)))
    expect_length(run$warnings, 1L)
    expect_s3_class(run$warnings[[1]], "criteriobrasil_missing_items")
    expect_match(conditionMessage(run$warnings[[1]]), item)
  }
})

test_that("NaN counts as missing", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey$v04[[2]] <- NaN

  expect_warning(
    result <- cceb_classify(survey, .mapping_2026, edition = 2026),
    class = "criteriobrasil_missing_items"
  )
  expect_identical(result$cceb_score, replace(.score_2026, 2, NA))
})

test_that("values that their class declares missing count as missing", {
  .local_cceb_release()
  # Like haven::labelled_spss(), where is.na() is TRUE for declared codes.
  registerS3method(
    "is.na",
    "test_declared_missing",
    \(x) unclass(x) == 9,
    envir = asNamespace("base")
  )
  survey <- .survey_2026()
  survey$v04 <- structure(
    replace(survey$v04, 2, 9),
    class = "test_declared_missing"
  )

  run <- .collect_warnings(cceb_classify(survey, .mapping_2026, edition = 2026))

  expect_identical(run$value$cceb_score, replace(.score_2026, 2, NA))
  expect_length(run$warnings, 1L)
  expect_s3_class(run$warnings[[1]], "criteriobrasil_missing_items")
})

test_that("SPSS missing codes count as missing without haven loaded", {
  .local_cceb_release()
  survey <- .survey_2026()
  # What readRDS() gives for haven::labelled_spss() in a session without haven.
  survey$v04 <- structure(
    replace(survey$v04, 2:3, c(9, 98)),
    na_values = 9,
    na_range = c(97, 99),
    class = c("haven_labelled_spss", "haven_labelled", "vctrs_vctr", "double")
  )
  survey$v10 <- structure(
    replace(as.character(survey$v10), 4, "refused"),
    na_values = "refused",
    class = c(
      "haven_labelled_spss",
      "haven_labelled",
      "vctrs_vctr",
      "character"
    )
  )

  run <- .collect_warnings(cceb_classify(survey, .mapping_2026, edition = 2026))

  expect_identical(run$value$cceb_score, replace(.score_2026, 2:4, NA))
  expect_length(run$warnings, 1L)
  expect_s3_class(run$warnings[[1]], "criteriobrasil_missing_items")
})

test_that("counts that look like missing codes give one warning", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey$v04[2:3] <- c(99, 8)
  survey$v01[2] <- 9L

  run <- .collect_warnings(cceb_classify(survey, .mapping_2026, edition = 2026))

  expect_identical(run$value$cceb_score[2:3], c(100L, 45L))
  expect_length(run$warnings, 1L)
  expect_s3_class(run$warnings[[1]], "criteriobrasil_large_counts")
  message <- conditionMessage(run$warnings[[1]])
  expect_match(message, "\\b2 households\\b")
  expect_match(message, "bathrooms")
  expect_match(message, "automobiles")
  expect_no_match(message, "refrigerators")
})

test_that("a missing value does not hide an invalid one", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey$v04[1:2] <- c(NA, -1)

  .expect_cli_error(
    cceb_classify(survey, .mapping_2026, edition = 2026),
    c("bathrooms", "v04", "-1")
  )
})

test_that("score 0 falls outside the 2018 cutoffs", {
  .local_cceb_release()
  # Scores 0, 0, 1 (one motorcycle) and 16.
  survey <- .survey_2015()[c(1, 1, 1, 3), ]
  survey$v11[[3]] <- 1

  run <- .collect_warnings(
    cceb_classify(survey, .mapping_2015, edition = 2018)
  )

  expect_identical(run$value$cceb_score, c(0L, 0L, 1L, 16L))
  expect_identical(as.character(run$value$cceb_class), c(NA, NA, "DE", "DE"))
  expect_length(run$warnings, 1L)
  expect_s3_class(
    run$warnings[[1]],
    "criteriobrasil_score_outside_cutoffs"
  )
})

test_that("missing items and scores outside the cutoffs warn separately", {
  .local_cceb_release()
  survey <- .survey_2015()[c(1, 3), ]
  survey$v01[[2]] <- NA

  run <- .collect_warnings(
    cceb_classify(survey, .mapping_2015, edition = 2018)
  )

  expect_identical(run$value$cceb_score, c(0L, NA))
  expect_length(run$warnings, 2L)
  for (class in c(
    "criteriobrasil_missing_items",
    "criteriobrasil_score_outside_cutoffs"
  )) {
    expect_identical(
      sum(vapply(run$warnings, inherits, logical(1), what = class)),
      1L
    )
  }
})


# Mapping ---------------------------------------------------------------------

test_that("an item absent from the mapping is an error naming all of them", {
  .local_cceb_release()
  absent <- c("bathrooms", "microwave", "householder_education")
  mapping <- .mapping_2026[!names(.mapping_2026) %in% absent]

  .expect_cli_error(
    cceb_classify(.survey_2026(), mapping, edition = 2026),
    absent
  )
})

test_that("a mapping name that is not an item of the edition is an error", {
  .local_cceb_release()
  survey <- .survey_2026()
  survey$income <- 1000

  .expect_cli_error(
    cceb_classify(survey, c(.mapping_2026, income = "income"), edition = 2026),
    "income"
  )
  # A mapping written for another regime.
  .expect_cli_error(
    cceb_classify(.survey_2015(), .mapping_2015, edition = 2026),
    "motorcycles"
  )
})


# Checks that need no data ----------------------------------------------------

.local_no_download <- function(env = parent.frame()) {
  cache <- criteriobrasil:::.cceb_asset_cache
  rm(list = ls(cache, all.names = TRUE), envir = cache)
  downloads <- 0L

  testthat::local_mocked_bindings(
    .cceb_download_file = function(...) {
      downloads <<- downloads + 1L
      stop("no download expected")
    },
    .package = "criteriobrasil",
    .env = env
  )
  return(function() downloads)
}

test_that("a malformed mapping is an error before any download", {
  downloads <- .local_no_download()
  survey <- .survey_2026()
  malformed <- list(
    null = NULL,
    unnamed = unname(.mapping_2026),
    partly_named = c(.mapping_2026[-1], "v04"),
    list = as.list(.mapping_2026),
    numeric = stats::setNames(1:10, names(.mapping_2026)),
    missing = replace(.mapping_2026, 1, NA)
  )

  for (mapping in malformed) {
    .expect_cli_error(cceb_classify(survey, mapping, edition = 2026), "mapping")
  }
  # Duplicated name, column used twice, and column absent from the data.
  .expect_cli_error(
    cceb_classify(survey, c(.mapping_2026, bathrooms = "v01"), edition = 2026),
    "bathrooms"
  )
  .expect_cli_error(
    cceb_classify(survey, replace(.mapping_2026, 1, "v01"), edition = 2026),
    "v01"
  )
  .expect_cli_error(
    cceb_classify(survey, replace(.mapping_2026, 1, "v99"), edition = 2026),
    "v99"
  )
  expect_identical(downloads(), 0L)
})

test_that("a mapped column name that repeats in the data is an error", {
  downloads <- .local_no_download()
  survey <- cbind(.survey_2026(), v04 = 4)

  .expect_cli_error(
    cceb_classify(survey, .mapping_2026, edition = 2026),
    "v04"
  )
  expect_identical(downloads(), 0L)
})

test_that("data must be a data frame without the result columns", {
  downloads <- .local_no_download()
  survey <- .survey_2026()

  for (data in list(NULL, as.list(survey), as.matrix(survey))) {
    .expect_cli_error(
      cceb_classify(data, .mapping_2026, edition = 2026),
      "data"
    )
  }
  for (column in c("cceb_score", "cceb_class")) {
    data <- survey
    data[[column]] <- 1L
    .expect_cli_error(
      cceb_classify(data, .mapping_2026, edition = 2026),
      column
    )
  }
  expect_identical(downloads(), 0L)
})

test_that("edition must be one published edition", {
  downloads <- .local_no_download()
  survey <- .survey_2026()
  invalid <- list(
    NULL,
    "all",
    "2026",
    c(2024, 2026),
    numeric(),
    NA_real_,
    Inf,
    2026.5,
    2017,
    2025
  )

  .expect_cli_error(cceb_classify(survey, .mapping_2026), "edition")
  for (edition in invalid) {
    message <- .expect_cli_error(
      cceb_classify(survey, .mapping_2026, edition = edition),
      character()
    )
    expect_match(message, "edition", ignore.case = TRUE)
  }
  expect_identical(downloads(), 0L)
})
