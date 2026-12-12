test_that("CCI works", {

  conceptSet <- list(
    "myocardial_infarction" = 134438L,
    "congestive_heart_failure" = 81151L,
    "peripheral_vascular_disease" = 321052L,
    "cerebrovascular_disease" = 381591L,
    "dementia" = 4182210L,
    "chronic_pulmonary_disease" = 255573L,
    "connective_tissue_disease" = 4134537L,
    "peptic_ulcer_disease" = 4027663L,
    "mild_liver_disease" = 194984L,
    "moderate_or_severe_liver_disease" = 4212540L,
    "diabetes_without_complication" = 28060L,
    "diabetes_with_complication" = 40481087L,
    "hemiplegia" = 374022L,
    "severe_chronic_kidney_disease" = 46271022L,
    "any_malignancy" = 80180L,
    "metastatic_solid_tumor" = 28060L,
    "aids" = 4267414L)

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
    "condition_occurrence_id" = seq(1L, 28L, 1L),
    "person_id" = c(rep(1L, 3), rep(2L, 17), rep(3L, 7), rep(4L, 1)),
    "condition_concept_id" = c(unlist(conceptSet[c("myocardial_infarction",
                                              "congestive_heart_failure",
                                              "peripheral_vascular_disease")]),
                                 unlist(conceptSet),
                                 unlist(conceptSet[c("diabetes_without_complication",
                                                     "diabetes_with_complication",
                                                     "any_malignancy",
                                                     "metastatic_solid_tumor",
                                                     "mild_liver_disease",
                                                     "moderate_or_severe_liver_disease",
                                                     "hemiplegia")]),
                                 unlist(conceptSet[c("aids")])),
    "condition_start_date" = rep(as.Date("2020-01-01"), 28),
    "condition_end_date" = rep(as.Date("2020-01-01"), 28),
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
    "observation_period_start_date" = rep(as.Date("2001-01-01"),4),
    "observation_period_end_date" = rep(as.Date("2025-01-01"),4),
    "period_type_concept_id" = NA_integer_
  )

  concept <- dplyr::tibble(
    "concept_id" = unlist(conceptSet),
    "concept_name" = names(conceptSet),
    "domain_id" = "Condition",
    "vocabulary_id" = "SNOMED",
    "concept_class_id" = "Clinical Finding",
    "standard_concept" = "S",
    "concept_code" = NA_character_,
    "valid_start_date" = as.Date("1950-01-01"),
    "valid_end_date" = as.Date("2099-01-01")
  )

  cdm <- omopgenerics::cdmFromTables("tables" = list("person" = person,
                                              "observation_period" = observation_period,
                                              "condition_occurrence" = condition_occurrence,
                                              "concept" = concept),
                              "cohort" = list("cohort" = cohort),
                              cdmName = "mock") |>
    copyCdm()
  on.exit({
    dropCreatedTables(cdm)
    CDMConnector::cdmDisconnect(cdm)
  }, add = TRUE)


  expect_no_error(cdm[["cohort"]] <- cdm[["cohort"]] |>
                    addCharlsonIndex(indexDate = "cohort_start_date",
                                     ageAdjusted = FALSE,
                                     conceptSet = conceptSet,
                                     nameStyle = "cci",
                                     categories = NULL))

  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::arrange(.data$subject_id) |>
                     dplyr::pull("cci"),
                   c(3, 29, 13, 0))

  expect_no_error(cdm[["cohort"]] <- cdm[["cohort"]] |>
                    addCharlsonIndex(indexDate = "cohort_start_date",
                                     ageAdjusted = TRUE,
                                     conceptSet = conceptSet,
                                     nameStyle = "cci_aa",
                                     categories = NULL))

  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::arrange(.data$subject_id) |>
                     dplyr::pull("cci_aa"),
                   c(5, 30, 13, 0))

  expect_no_error(cdm[["cohort"]] <- cdm[["cohort"]] |>
                    addCharlsonIndex(indexDate = "cohort_start_date",
                                     ageAdjusted = FALSE,
                                     conceptSet = conceptSet,
                                     nameStyle = "cci_w",
                                     categories = list("low" = c(0,1), "high" = c(1,Inf))))
  expect_identical(cdm[["cohort"]] |>
                     colnames(),
                     c("cohort_definition_id", "subject_id",  "cohort_start_date", "cohort_end_date",
                     "cci", "cci_aa", "cci_w", "cci_w_categories"))
  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::arrange(.data$subject_id) |>
                     dplyr::pull("cci_w_categories"),
                   c("high", "high", "high", "low"))

})
