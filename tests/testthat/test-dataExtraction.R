test_that("measurement observation setting controls eligible records", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:3, gender_concept_id = 0L, year_of_birth = 1990L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:4, person_id = c(1L, 1L, 2L, 3L),
        observation_period_start_date = start + c(-20, 0, 0, 0),
        observation_period_end_date = start + c(-5, 20, 20, 20),
        period_type_concept_id = 0L
      ),
      measurement = dplyr::tibble(
        measurement_id = 1:5, person_id = c(1L, 1L, 2L, 2L, 3L),
        measurement_concept_id = 1L,
        measurement_date = start + c(-10, -1, -1, 0, 5),
        value_as_number = c(10, 20, 20, 10, 20),
        value_as_concept_id = NA_integer_,
        value_source_value = NA_character_,
        unit_concept_id = 0L,
        measurement_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = 1L, concept_name = "Measurement", domain_id = "Measurement",
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = "1",
        valid_start_date = start - 100, valid_end_date = start + 100
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1:3,
      cohort_start_date = start + 10, cohort_end_date = start + 10,
      index_date = start + c(10, 10, 30)
    )),
    cdmName = "measurement_observation"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  definition <- list(list(
    type = "measurement", concept_set = "measure", lookback_days = Inf,
    values = list(
      list(label = "lower", value_as_number = c(0, 15), score = 1),
      list(label = "higher", value_as_number = c(16, Inf), score = 2)
    )
  ))
  scores <- function(inObservation) {
    addIndex(
      x = cdm$cohort, definition = definition, indexDate = "index_date",
      conceptSet = list(measure = 1L), categories = NULL,
      nameStyle = "score", name = omopgenerics::uniqueTableName(),
      inObservation = inObservation
    ) |>
      dplyr::collect() |>
      dplyr::arrange(.data$subject_id) |>
      dplyr::pull("score")
  }

  # Only the observation period containing the index date is used.
  expect_equal(scores(TRUE), c(0, 1, NA_real_))

  # The latest record in the gap is eligible when filtering is disabled.
  # A score is still missing if the index date itself is outside observation.
  expect_equal(scores(FALSE), c(2, 1, NA_real_))
})

test_that("measurement episodes apply named unit concept sets", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:5, gender_concept_id = 0L, year_of_birth = 1990L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:5, person_id = 1:5,
        observation_period_start_date = start - 10,
        observation_period_end_date = start + 100,
        period_type_concept_id = 0L
      ),
      measurement = dplyr::tibble(
        measurement_id = 1:5, person_id = 1:5,
        measurement_concept_id = 1L, measurement_date = start,
        value_as_number = c(20, 20, 20, 3, 20),
        value_as_concept_id = c(100L, 100L, 100L, 999L, 100L),
        value_source_value = NA_character_,
        unit_concept_id = c(10L, 11L, NA_integer_, 10L, 10L),
        measurement_type_concept_id = 0L
      ),
      observation = dplyr::tibble(
        observation_id = 1L, person_id = 4L, observation_concept_id = 4L,
        observation_date = start, value_as_number = 20,
        value_as_concept_id = 100L, value_source_value = NA_character_,
        unit_concept_id = 11L,
        observation_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = c(1L, 2L, 3L, 4L),
        concept_name = c("Measurement", "Condition", "Other measurement", "Observation"),
        domain_id = c("Measurement", "Condition", "Measurement", "Observation"),
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 100
      )
    ),
    cdmName = "measurement_episodes"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- list(
    measure = c(1L, 4L), condition = 2L, other_measure = 3L,
    normal = 100L, common_units = 10L, other_units = 11L
  ) |>
    omopgenerics::newCodelist()
  comp <- list(
    concept_set = "measure", lookback_days = Inf,
    values = list(
      list(label = "common", value_as_number = c(19, 21),
           value_as_concept_id = "normal", unit_concept_id = "common_units"),
      list(label = "other", value_as_concept_id = "normal",
           unit_concept_id = "other_units"),
      list(label = "no_unit", value_as_number = c(19, 21)),
      list(label = "unit_only", unit_concept_id = "common_units")
    )
  )
  scoreTable <- dplyr::tibble(
    concept_set = c("common", "other", "no_unit", "unit_only"),
    group_name = "measure", group_hierarchy = 1:4, score = 1:4
  )
  episodes <- function(comp) {
    comp$tmp_name <- omopgenerics::uniqueTableName()
    getMeasurementEpisodes(cdm$person, comp, conceptSet, scoreTable) |>
      dplyr::collect() |>
      dplyr::arrange(.data$person_id)
  }

  # All conditions must match; an unrestricted band accepts missing units.
  # The first matching band wins, and a unit alone does not define a value.
  result <- episodes(comp)
  expect_equal(result$person_id, 1:5)
  expect_equal(result$score, c(1L, 2L, 3L, 2L, 1L))
  expect_false("unit_concept_id" %in% names(result))

  # Both a measurement with no records and an unsupported domain return no episodes.
  comp$concept_set <- "other_measure"
  expect_equal(nrow(episodes(comp)), 0L)
  comp$concept_set <- "condition"
  expect_equal(nrow(episodes(comp)), 0L)

  cdm$measurement <- cdm$measurement |>
    dplyr::mutate(value_as_number = dplyr::if_else(
      .data$person_id == 5L, NA_real_, .data$value_as_number
    ))
  comp$concept_set <- "measure"
  comp$values <- list(list(label = "no_matching", value_as_number = c(-Inf, Inf)))
  scoreTable <- dplyr::tibble(
    concept_set = "no_matching", group_name = "measure", group_hierarchy = 1L, score = 1
  )

  # An unbounded numeric range excludes records with only a categorical value.
  result <- episodes(comp)
  expect_equal(result$person_id, c(1L, 2L, 3L, 4L, 4L))

  # An unmatched value must not receive the score for a band named "no_matching".
  comp$values[[1]]$value_as_number <- c(19, 21)
  result <- episodes(comp)
  expect_equal(result$person_id, 1:4)
})

test_that("concept records remove repeated events without losing distinct scores or dates", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1L, gender_concept_id = 0L, year_of_birth = 1990L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1L, person_id = 1L,
        observation_period_start_date = start,
        observation_period_end_date = start + 10,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:3, person_id = 1L,
        condition_concept_id = c(1L, 1L, 2L),
        condition_start_date = start + c(1, 2, 2),
        condition_end_date = start + c(1, 2, 2),
        condition_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = 1:2, concept_name = c("First", "Second"), domain_id = "Condition",
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 100
      )
    ),
    cdmName = "concept_records"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  index <- cdm$person |>
    dplyr::mutate(index_date = !!(start + 3)) |>
    dplyr::select("person_id", "index_date")
  comp <- list(concept_set = c("first", "second"), lookback_days = Inf)
  conceptSet <- list(first = 1L, second = 2L) |>
    omopgenerics::newCodelist()
  scoreTable <- dplyr::tibble(
    concept_set = c("first", "second"), group_name = "condition",
    group_hierarchy = 1:2, score = c(1, 2)
  )
  records <- function(eventDate) {
    comp$tmp_name <- omopgenerics::uniqueTableName()
    getConceptRecords(index, comp, conceptSet, scoreTable,
                      inObservation = FALSE, eventDate = eventDate) |>
      dplyr::collect()
  }

  result <- records(FALSE) |> dplyr::arrange(.data$score)
  expect_equal(nrow(result), 2L)
  expect_equal(result$score, c(1, 2))

  result <- records(TRUE) |> dplyr::arrange(.data$event_date, .data$score)
  expect_equal(nrow(result), 3L)
  expect_equal(result$event_date, start + c(1, 2, 2))
})

test_that("measurement values match value_source_value", {
  values <- list(
    list(label = "smoker_yes", value_source_value = "yes"),
    list(label = "smoker_ex", value_source_value = "ex")
  )
  query <- getMeasurementQuery(values, conceptSet = list())
  result <- dplyr::tibble(value_source_value = c("yes", "ex", "no")) |>
    dplyr::mutate(!!!query)

  expect_equal(result$concept_set, c("smoker_yes", "smoker_ex", NA_character_))
})
