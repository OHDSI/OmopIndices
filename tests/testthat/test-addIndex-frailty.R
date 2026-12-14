test_that("hospital frailty risk score uses addIndex", {
  cdm <- omock::mockCdmFromDataset() |>
    omock::mockCohort()

  expect_warning(
    result <- cdm$cohort |>
      addHospitalFrailtyRiskScore(),
    "unique codelist concept IDs are not present"
  )
  expect_true("hfrs" %in% names(result))

  CDMConnector::cdmDisconnect(cdm)
})

test_that("hospital frailty scores preserve rows and use the inclusive lookback", {
  indexDate <- as.Date("2024-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:5, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:5, person_id = 1:5,
        observation_period_start_date = indexDate - 1000,
        observation_period_end_date = indexDate + 10,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:15,
        person_id = c(1L, 1L, 1L, 2L, 2L, 3L, 4L, 4L, rep(5L, 7)),
        condition_concept_id = c(1L, 1L, 3L, 1L, 2L, 1L, 1L, 3L, 1L, 4:9),
        condition_start_date = indexDate + c(-730, -730, 1, -731, 0, 1, 0, -730, rep(0, 7)),
        condition_end_date = condition_start_date,
        condition_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = c(1:9, 9999L),
        concept_name = as.character(concept_id),
        domain_id = "Condition", vocabulary_id = "SNOMED",
        concept_class_id = "Clinical Finding", standard_concept = "S",
        concept_code = as.character(concept_id),
        valid_start_date = indexDate - 2000,
        valid_end_date = indexDate + 2000,
        invalid_reason = NA_character_
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = c(1L, 2L, 1L, 1L, 1L, 1L),
      subject_id = c(1L, 1L, 2L, 3L, 4L, 5L),
      cohort_start_date = indexDate,
      cohort_end_date = indexDate,
      row_id = 1:6
    )),
    cdmName = "hfrs_test"
  ) |>
    copyCdm()
  on.exit({
    dropCreatedTables(cdm)
    CDMConnector::cdmDisconnect(cdm)
  }, add = TRUE)

  conceptSet <- getNeededConcepts(indexDefinitions$hospital_frailty_risk_score) |>
    rlang::set_names() |>
    purrr::map(\(x) 9999L)
  conceptSet$abnormal_results_of_function_studies <- 1L
  conceptSet$abnormalities_of_gait_and_mobility <- 1L
  conceptSet$abnormalities_of_heart_beat <- 2L
  conceptSet$acute_renal_failure <- 3L
  conceptSet$artificial_opening_status <- 1L
  conceptSet$cellulitis <- 4L
  conceptSet$problems_related_to_medical_facilities_and_other_health_care <- 5L
  conceptSet$superficial_injury_of_lower_leg <- 6L
  conceptSet$vascular_dementia <- 7L
  conceptSet$gangrene_not_elsewhere_classified <- 8L
  conceptSet$pneumonitis_due_to_solids_and_liquids <- 9L
  originalTables <- omopgenerics::listSourceTables(cdm)

  result <- cdm$cohort |>
    addHospitalFrailtyRiskScore(conceptSet = conceptSet, name = "hfrs_result") |>
    dplyr::collect() |>
    dplyr::arrange(.data$row_id)

  # One diagnosis can belong to multiple independent codelists. Repeated events
  # count once, and records outside the 730-day window do not contribute.
  expect_equal(result$hfrs, c(5, 5, 0.7, 0, 6.8, 15))
  expect_identical(
    result$hfrs_categories,
    c("intermediate", "intermediate", "low", "low", "intermediate", "intermediate")
  )
  expect_identical(result$row_id, 1:6)
  expectedTables <- originalTables
  if (dbToTest != "local-omopgenerics") {
    expectedTables <- c(expectedTables, "hfrs_result")
  }
  expect_setequal(omopgenerics::listSourceTables(cdm), expectedTables)

  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = "index_table",
    table = dplyr::tibble(
      person_id = c(1L, 1L),
      index_date = as.Date(c("2024-01-01", NA)),
      row_id = 1:2
    )
  )
  result <- cdm$index_table |>
    addHospitalFrailtyRiskScore(
      indexDate = "index_date", conceptSet = conceptSet, name = "missing_date_result"
    ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$row_id)
  expect_identical(result$row_id, 1:2)
  expect_equal(result$hfrs, c(5, NA_real_))

  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = "category_input",
    table = dplyr::tibble(
      row_id = 1:11,
      score = c(0, 0.12, 0.24, 0.36, 1, 4.99, 5, 14.99, 15, NA, -1)
    )
  )
  nameStyle <- "score"
  categories <- list(
    exact_zero = c(0, 0), negative = c(-Inf, 0),
    low = c(0, 5), intermediate = c(5, 15), high = c(15, Inf)
  )
  categoryQuery <- rlang::parse_expr(qCategories(categories))
  reversedCategoryQuery <- rlang::parse_expr(qCategories(rev(categories)))
  efiCategories <- eval(formals(addElectronicFrailtyIndex)$categories)
  efiCategoryQuery <- rlang::parse_expr(qCategories(efiCategories))
  result <- cdm$category_input |>
    dplyr::mutate(
      category = !!categoryQuery,
      reversed_category = !!reversedCategoryQuery,
      efi_category = !!efiCategoryQuery
    ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$row_id)
  expect_identical(
    result$category,
    c("exact_zero", "low", "low", "low", "low", "low", "low",
      "intermediate", "intermediate", "missing", "negative")
  )
  expect_identical(
    result$reversed_category,
    c("low", "low", "low", "low", "low", "low", "intermediate",
      "intermediate", "high", "missing", "negative")
  )
  expect_identical(
    result$efi_category[1:5],
    c("fit", "fit", "mild", "moderate", "severe")
  )
})

# eFI2 is out of scope until its index definition is restored.
# test_that("electronic frailty index 2 uses addIndex", {
#   cdm <- omock::mockCdmFromDataset() |>
#     omock::mockCohort()
#   conceptSet <- getIndexCodelist("electronic_frailty_index_2")
#   missing <- setdiff(
#     getNeededConcepts(indexDefinitions$electronic_frailty_index_2),
#     names(conceptSet)
#   )
#   conceptSet[missing] <- 0L
#
#   expect_warning(
#     result <- cdm$cohort |>
#       addElectronicFrailtyIndex2(conceptSet = conceptSet),
#     "unique codelist concept IDs are not present"
#   )
#   expect_true("efi2" %in% names(result))
#
#   CDMConnector::cdmDisconnect(cdm)
# })
