test_that("hospital frailty risk score cohorts use the index categories and lookback", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:2, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:2, person_id = 1:2,
        observation_period_start_date = start,
        observation_period_end_date = start + 733,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1L, person_id = 1L,
        condition_concept_id = 1L, condition_start_date = start + 1,
        condition_end_date = start + 1, condition_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = c(1L, 9999L), concept_name = c("Condition", "Unused"),
        domain_id = "Condition", vocabulary_id = "SNOMED",
        concept_class_id = "Clinical Finding", standard_concept = "S",
        concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 1000
      )
    ),
    cohortTables = list(
      subset_cohort = dplyr::tibble(
        cohort_definition_id = 1:2, subject_id = 1:2,
        cohort_start_date = start + 10, cohort_end_date = start + 10
      )
    ),
    cdmName = "hfrs_cohort"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- getNeededConcepts(indexDefinitions$hospital_frailty_risk_score) |>
    rlang::set_names() |>
    purrr::map(\(x) 9999L)
  conceptSet$abnormal_results_of_function_studies <- 1L
  conceptSet$abnormalities_of_gait_and_mobility <- 1L
  conceptSet$artificial_opening_status <- 1L

  result <- hospitalFrailtyRiskScoreCohort(
    cdm, name = "hfrs_cohort", conceptSet = conceptSet
  )
  expect_identical(
    result |>
      omopgenerics::settings() |>
      dplyr::arrange(.data$cohort_definition_id) |>
      dplyr::pull("cohort_name"),
    c("intermediate", "low", "high")
  )
  result <- result |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id, .data$cohort_start_date)
  expect_equal(result$subject_id, c(1L, 1L, 1L, 2L))
  expect_equal(result$cohort_definition_id, c(2L, 1L, 2L, 2L))
  expect_equal(result$cohort_start_date, start + c(0, 1, 732, 0))
  expect_equal(result$cohort_end_date, start + c(0, 731, 733, 733))

  result <- hospitalFrailtyRiskScoreCohort(
    cdm, name = "hfrs_subset", conceptSet = conceptSet,
    categories = list(any = c(0, Inf)),
    subsetCohort = "subset_cohort", subsetCohortId = 2L
  ) |>
    dplyr::collect()
  expect_equal(result$subject_id, 2L)
  expect_equal(result$cohort_definition_id, 1L)
  expect_equal(result$cohort_start_date, start)
  expect_equal(result$cohort_end_date, start + 733)
})
