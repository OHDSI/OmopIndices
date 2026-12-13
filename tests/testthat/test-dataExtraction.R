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
  scores <- function(definition) {
    addIndex(
      x = cdm$cohort, definition = definition, indexDate = "index_date",
      conceptSet = list(measure = 1L), categories = NULL,
      nameStyle = "score", name = omopgenerics::uniqueTableName()
    ) |>
      dplyr::collect() |>
      dplyr::arrange(.data$subject_id) |>
      dplyr::pull("score")
  }

  # Only the observation period containing the index date is used by default.
  expect_equal(scores(definition), c(0, 1, NA_real_))
  definition[[1]]$in_observation <- TRUE
  expect_equal(scores(definition), c(0, 1, NA_real_))

  # The latest record in the gap is eligible when filtering is disabled.
  # A score is still missing if the index date itself is outside observation.
  definition[[1]]$in_observation <- FALSE
  expect_equal(scores(definition), c(2, 1, NA_real_))
})
