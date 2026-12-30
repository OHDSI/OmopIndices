test_that("measurement definitions select and score eligible records", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:9, gender_concept_id = 0L, year_of_birth = 1990L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:9, person_id = 1:9,
        observation_period_start_date = start - 10,
        observation_period_end_date = start + 100,
        period_type_concept_id = 0L
      ),
      measurement = dplyr::tibble(
        measurement_id = 1:11,
        person_id = c(1L, 1L, 2L, 2L, 3L, 4L, 5L, 5L, 6L, 7L, 8L),
        measurement_concept_id = 1L,
        measurement_date = start + c(0, 9, 5, 9, 10, 9, 9, 9, -1, 2, 11),
        value_as_number = c(20, 100, 30, 10, 25, 18.5, 22, 28, 30, 20, 30),
        value_as_concept_id = c(100L, 200L, 200L, 200L, 200L, 100L,
                                100L, 200L, 200L, 100L, 200L),
        value_source_value = NA_character_,
        unit_concept_id = c(1L, 4L, 1L, 1L, 3L, rep(1L, 6)),
        measurement_type_concept_id = 0L
      ),
      observation = dplyr::tibble(
        observation_id = 1L, person_id = 7L, observation_concept_id = 2L,
        observation_date = start + 10, value_as_number = 27,
        value_as_concept_id = 200L, value_source_value = NA_character_,
        unit_concept_id = 1L,
        observation_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = c(1L, 2L, 3L, 4L, 100L, 200L),
        concept_name = c("Measurement", "Observation", "Unit 3", "Unit 4", "Normal", "Raised"),
        domain_id = c("Measurement", "Observation", "Unit", "Unit", "Meas Value", "Meas Value"),
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 100,
        invalid_reason = NA_character_
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1:9,
      cohort_start_date = start + 10, cohort_end_date = start + 10
    )),
    cdmName = "measurement_test"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)
  originalTables <- omopgenerics::listSourceTables(cdm)

  conceptSet <- list(
    measure = c(1L, 2L), normal = 100L, raised = 200L,
    common_units = c(1L, 3L), other_units = c(2L, 4L)
  )
  definition <- list(list(
    type = "measurement", concept_set = "measure", lookback_days = 10,
    values = list(
      list(label = "normal", value_as_number = c(18.5, 25),
           unit_concept_id = "common_units", score = 1),
      list(label = "raised", value_as_number = c(25, Inf),
           unit_concept_id = "common_units", score = 2)
    )
  ))
  scores <- function(definition) {
    addIndex(
      x = cdm$cohort, definition = definition, indexDate = "cohort_start_date",
      conceptSet = conceptSet, categories = NULL, nameStyle = "score",
      name = "measurement_score"
    ) |>
      dplyr::collect() |>
      dplyr::arrange(.data$subject_id) |>
      dplyr::pull("score")
  }

  # Reject invalid units before choosing the latest date; retain unmatched values
  # as zero. Both lookback endpoints count, but expired/future records do not.
  # Both measurement bounds are inclusive; the first matching band wins at 25.
  expect_equal(scores(definition), c(1, 0, 1, 1, 1, 0, 2, 0, 0))
  missingUnits <- definition
  missingUnits[[1]]$values[[1]]$unit_concept_id <- "missing_units"
  expect_error(scores(missingUnits), "missing_units.*not found")
  equalScores <- definition
  equalScores[[1]]$values[[1]]$score <- 2
  expect_equal(scores(equalScores), c(2, 0, 2, 2, 2, 0, 2, 0, 0))
  reversedBands <- definition
  reversedBands[[1]]$values <- rev(reversedBands[[1]]$values)
  expect_equal(scores(reversedBands), c(1, 0, 2, 1, 2, 0, 2, 0, 0))

  # Without a unit restriction, person 1's more recent value is eligible.
  definition[[1]]$values <- purrr::map(
    definition[[1]]$values,
    \(band) { band$unit_concept_id <- NULL; band }
  )
  expect_equal(scores(definition), c(2, 0, 1, 1, 1, 0, 2, 0, 0))

  # Root units filter records before selecting the latest date for scored values.
  definition[[1]]$unit_concept_id <- "common_units"
  expect_equal(scores(definition), c(1, 0, 1, 1, 1, 0, 2, 0, 0))
  missingUnits <- definition
  missingUnits[[1]]$unit_concept_id <- "missing_units"
  expect_error(scores(missingUnits), "missing_units.*not found")

  # An ineligible later record does not end an eligible measurement episode.
  comp <- definition[[1]]
  comp$tmp_name <- omopgenerics::uniqueTableName()
  episodes <- getMeasurementEpisodes(
    cdm$person, comp, omopgenerics::newCodelist(conceptSet), getScoreTable(definition)
  ) |>
    dplyr::filter(.data$person_id == 1L) |>
    dplyr::collect()
  expect_equal(episodes$score, 1)
  expect_equal(episodes$start_date, start)
  expect_equal(episodes$end_date, start + 10)
  omopgenerics::dropSourceTable(cdm = cdm, name = comp$tmp_name)

  # Root and band units both apply.
  definition[[1]]$values[[2]]$unit_concept_id <- "other_units"
  expect_equal(scores(definition), c(1, 0, 1, 1, 1, 0, 0, 0, 0))
  definition[[1]]$unit_concept_id <- NULL

  # Units apply to each band as well as determining eligible records.
  definition[[1]]$values[[1]]$unit_concept_id <- "common_units"
  definition[[1]]$values[[2]]$unit_concept_id <- "other_units"
  expect_equal(scores(definition), c(2, 0, 1, 1, 1, 0, 0, 0, 0))
  definition[[1]]$values[[2]]$unit_concept_id <- NULL
  expect_equal(scores(definition), c(2, 0, 1, 1, 1, 0, 2, 0, 0))

  definition[[1]]$values <- list(
    list(label = "normal", value_as_concept_id = "normal", unit_concept_id = "common_units", score = 1),
    list(label = "raised", value_as_concept_id = "raised", unit_concept_id = "common_units", score = 2)
  )
  expect_equal(scores(definition), c(1, 2, 2, 1, 1, 0, 2, 0, 0))
  conceptSet$empty <- integer()
  emptyConcept <- definition
  emptyConcept[[1]]$values[[1]]$value_as_concept_id <- "empty"
  expect_equal(scores(emptyConcept), c(0, 2, 2, 0, 2, 0, 2, 0, 0))

  # A band specifying both constraints requires both to match.
  definition[[1]]$values[[2]]$value_as_number <- c(25, Inf)
  expect_equal(scores(definition), c(1, 0, 2, 1, 1, 0, 2, 0, 0))

  # Source concepts with no measurement/observation domain give missing raw values.
  definition <- list(list(
    type = "measurement", concept_set = "normal", lookback_days = Inf,
    score = "value", zero_if_missing = FALSE
  ))
  expect_equal(scores(definition), rep(NA_real_, 9))
  definition[[1]]$zero_if_missing <- TRUE
  expect_equal(scores(definition), rep(0, 9))
  definition <- list(list(
    type = "measurement", concept_set = "normal", lookback_days = Inf,
    values = list(list(label = "any", value_as_number = c(-Inf, Inf), score = 1))
  ))
  expect_equal(scores(definition), rep(0, 9))

  # A raw value's unit concept set is applied before selecting the latest date.
  definition <- list(list(
    type = "measurement", concept_set = "measure", lookback_days = 10,
    unit_concept_id = "common_units", score = "value", tie = "min",
    zero_if_missing = FALSE
  ))
  expect_equal(scores(definition), c(20, 10, 25, 18.5, 22, NA_real_, 27, NA_real_, NA_real_))
  definition[[1]]$tie <- NULL
  expect_equal(scores(definition), c(20, 10, 25, 18.5, 28, NA_real_, 27, NA_real_, NA_real_))
  definition[[1]]$unit_concept_id <- "missing_units"
  expect_error(scores(definition), "missing_units.*not found")

  cdm$measurement <- cdm$measurement |>
    dplyr::mutate(value_as_number = dplyr::if_else(
      .data$measurement_id == 6L, NA_real_, .data$value_as_number
    ))

  # An unbounded numeric range excludes missing values, and a label may be
  # named "no_matching" without assigning that score to unmatched values.
  definition <- list(list(
    type = "measurement", concept_set = "measure", lookback_days = 10,
    values = list(list(label = "no_matching", value_as_number = c(-Inf, Inf), score = 1))
  ))
  expect_equal(scores(definition), c(1, 1, 1, 0, 1, 0, 1, 0, 0))

  # Raw numeric values can use the minimum for measurements on the same day.
  definition <- list(list(
    type = "measurement", concept_set = "measure", lookback_days = 10,
    score = "value", tie = "min", zero_if_missing = FALSE
  ))
  expect_equal(scores(definition), c(100, 10, 25, NA_real_, 22, NA_real_, 27, NA_real_, NA_real_))

  addedTables <- setdiff(omopgenerics::listSourceTables(cdm), originalTables)
  expect_true(all(grepl("measurement_score$", addedTables)))
})
