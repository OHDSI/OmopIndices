test_that("efi works", {

  conceptSet <- list(
    "activity_limitation" = 763723L,
    "anemia" = 439777L,
    "arthritis" = 4291025L,
    "atrial_fibrillation" = 313217L,
    "chronic_kidney_disease" = 46271022L,
    "cerebrovascular_disease" = 381591L,
    "dizziness" = 4223938L,
    "dyspnea" = 312437L,
    "falls" = 4059015L,
    "foot_problem" = 4101512L,
    "fragility_fracture" = 3170964L,
    "hearing_impairment" = 4234647L,
    "heart_failure" = 316139L,
    "heart_valve_disorder"  = 4281749L,
    "housebound" = 4052962L,
    "hypertension" = 319826L,
    "hypotension_syncope" = 316447L,
    "ischemic_heart_disease"  = 4185932L,
    "memory_cognitive_disorder" = 4304008L,
    "mobility_problems" =  4053076L,
    "osteoporosis" = 80502L,
    "parkinsonism_tremor" = 4140090L,
    "peptic_ulcer" = 4027663L,
    "peripheral_vascular_disease" = 321052L,
    "care_requirement" = 3661927L,
    "respiratory_disease" = 317009L,
    "skin_ulcer" = 4262920L,
    "sleep_disturbance" = 435524L,
    "social_vulnerability" = 4026161L,
    "diabetes" = 201820L,
    "thyroid_disease" = 4017052L,
    "urinary_incontinence" = 197672L,
    "urinary_system_disease" = 75865L,
    "visual_impairment" = 4265433L,
    "weight_loss_anorexia" = 436675L)

  person <- dplyr::tibble(
    "person_id" = c(1L, 2L, 3L, 4L),
    "gender_concept_id" = rep(8532L, 4),
    "year_of_birth" = c(1963L, 1973L, 1993L, 2000L),
    "month_of_birth" = rep(1L, 4),
    "day_of_birth" = rep(1L, 4),
    "race_concept_id" = NA_integer_,
    "ethnicity_concept_id" = NA_integer_
  )

  condition_occurrence <- dplyr::tibble(
    "condition_occurrence_id" = seq(1L, 46L, 1L),
    "person_id" = c(rep(1L, 3), rep(2L, 35), rep(3L, 7), rep(4L, 1)),
    "condition_concept_id" = c(unlist(conceptSet[c("foot_problem",
                                                   "mobility_problems",
                                                   "urinary_incontinence")]),
                               unlist(conceptSet),
                               unlist(conceptSet[c("weight_loss_anorexia",
                                                   "diabetes",
                                                   "urinary_incontinence",
                                                   "social_vulnerability",
                                                   "care_requirement",
                                                   "hypertension",
                                                   "hypotension_syncope")]),
                               unlist(conceptSet[c("skin_ulcer")])),
    "condition_start_date" = rep(as.Date("2020-01-01"), 46),
    "condition_end_date" = rep(as.Date("2020-01-01"), 46),
    "condition_type_concept_id" = NA_integer_)

  cohort <- dplyr::tibble(
    "cohort_definition_id" = rep(1L, 4),
    "subject_id" = c(1L, 2L, 3L, 4L),
    "cohort_start_date" = c(rep(as.Date("2024-01-01"), 3), as.Date("2019-01-01")),
    "cohort_end_date" = c(rep(as.Date("2024-01-01"), 3), as.Date("2019-01-01"))
  )

  observation_period = dplyr::tibble(
    "observation_period_id" = c(1L, 2L, 3L, 4L),
    "person_id" = c(1L, 2L, 3L, 4L),
    "observation_period_start_date" = as.Date(c("2023-07-01", rep("2001-01-01", 3))),
    "observation_period_end_date" = rep(as.Date("2025-01-01"),4),
    "period_type_concept_id" = NA_integer_
  )

  concept <- dplyr::tibble(
    "concept_id" = c(unlist(conceptSet), 9001:9005),
    "concept_name" = c(names(conceptSet), paste0("drug_", 1:5)),
    "domain_id" = c(rep("Condition", length(conceptSet)), rep("Drug", 5)),
    "vocabulary_id" = "SNOMED",
    "concept_class_id" = c(rep("Clinical Finding", length(conceptSet)), rep("Ingredient", 5)),
    "standard_concept" = "S",
    "concept_code" = NA_character_,
    "valid_start_date" = as.Date("1950-01-01"),
    "valid_end_date" = as.Date("2099-01-01")
  )

  drug_era <- dplyr::tibble(
    "drug_era_id" = 1:15,
    "person_id" = c(rep(1L, 6), rep(2L, 5), rep(3L, 4)),
    "drug_concept_id" = c(9001:9005, 9002L, 9001:9005, 9001:9004),
    "drug_era_start_date" = as.Date(c(
      "2023-03-01", rep("2023-12-01", 5), rep("2022-12-01", 5),
      rep("2023-12-01", 4)
    )),
    "drug_era_end_date" = drug_era_start_date
  )

  cdm <- omopgenerics::cdmFromTables("tables" = list("person" = person,
                                                     "observation_period" = observation_period,
                                                     "condition_occurrence" = condition_occurrence,
                                                     "concept" = concept,
                                                     "drug_era" = drug_era),
                                     "cohort" = list("cohort" = cohort),
                                     cdmName = "mock") |>
    copyCdm()
  on.exit({
    dropCreatedTables(cdm)
    CDMConnector::cdmDisconnect(cdm)
  }, add = TRUE)


  expect_no_error(
    result <- cdm[["cohort"]] |>
      addElectronicFrailtyIndex(indexDate = "cohort_start_date",
                                conceptSet = conceptSet,
                                nameStyle = "efi",
                                categories = NULL,
                                name = "efi_observed")
  )

  expect_equal(result |>
                 dplyr::collect() |>
                 dplyr::arrange(.data$subject_id) |>
                 dplyr::pull("efi"),
               c(0, 35/36, 7/36, 0))

  expect_warning(
    result <- result |>
      addElectronicFrailtyIndex(
        conceptSet = conceptSet,
        inObservation = FALSE,
        name = "efi_all_records"
      ),
    "overwritten"
  )
  result <- result |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id)
  expect_equal(result$efi, c(4/36, 35/36, 7/36, 0))
  expect_identical(result$efi_categories, c("fit", "severe", "mild", "fit"))

  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = "outside_observation",
    table = dplyr::tibble(person_id = 1L, index_date = as.Date("2023-01-01"))
  )
  for (inObservation in c(TRUE, FALSE)) {
    result <- cdm$outside_observation |>
      addElectronicFrailtyIndex(
        indexDate = "index_date", conceptSet = conceptSet,
        inObservation = inObservation,
        name = paste0("efi_observation_", tolower(inObservation))
      ) |>
      dplyr::collect()
    expect_true(is.na(result$efi))
    expect_identical(result$efi_categories, "missing")
  }

})
