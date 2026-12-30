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
    "person_id" = c(1L, 2L, 3L, 4L, 5L),
    "gender_concept_id" = rep(8532L, 5),
    "year_of_birth" = c(1963L, 1973L, 1993L, 2000L, 1980L),
    "month_of_birth" = rep(1L, 5),
    "day_of_birth" = rep(1L, 5),
    "race_concept_id" = NA_integer_,
    "ethnicity_concept_id" = NA_integer_
  )

  condition_occurrence <- dplyr::tibble(
    "condition_occurrence_id" = seq(1L, 32L, 1L),
    "person_id" = c(rep(1L, 3), rep(2L, 17), rep(3L, 7), rep(4L, 1), 1L, rep(5L, 3)),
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
                                 unlist(conceptSet[c("aids")]),
                                 unlist(conceptSet[c("myocardial_infarction")]),
                                 unlist(conceptSet[c("congestive_heart_failure",
                                                     "mild_liver_disease",
                                                     "peripheral_vascular_disease")])),
    "condition_start_date" = as.Date(c(rep("2020-01-01", 29),
                                      "1999-01-01", "2000-01-01", "2004-01-01")),
    "condition_end_date" = as.Date(c(rep("2020-01-01", 29),
                                    "2000-01-01", "2001-01-01", "2004-01-01")),
    "condition_type_concept_id" = NA_integer_)

  cohort <- dplyr::tibble(
    "cohort_definition_id" = c(rep(1L, 4), 2L, 2L, 3L, 4L, 5L, 6L),
    "subject_id" = c(1L, 2L, 3L, 4L, 1L, 1L, 1L, 5L, 5L, 5L),
    "cohort_start_date" = as.Date(c(rep("2024-01-01", 3), "2019-01-01",
                                    "2019-01-01", "2020-01-01", "2020-01-01",
                                    "2002-01-01", "2002-01-01", "2009-01-01")),
    "cohort_end_date" = as.Date(c(rep("2024-01-01", 3), "2019-01-01",
                                  "2019-01-01", "2020-01-01", "2020-01-01",
                                  "2002-01-01", "2002-01-01", "2009-01-01"))
  ) |>
    dplyr::mutate(index_date = dplyr::if_else(
      .data$cohort_definition_id == 4L, as.Date("2000-01-01"), .data$cohort_start_date
    ))

  observation_period = dplyr::tibble(
    "observation_period_id" = c(1L, 2L, 3L, 4L, 5L, 6L),
    "person_id" = c(1L, 2L, 3L, 4L, 5L, 5L),
    "observation_period_start_date" = as.Date(c(rep("2001-01-01", 5), "2008-01-01")),
    "observation_period_end_date" = as.Date(c(rep("2025-01-01", 4), "2003-01-01", "2025-01-01")),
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
                    addCharlsonIndex(indexDate = "index_date",
                                     ageAdjusted = FALSE,
                                     conceptSet = conceptSet,
                                     nameStyle = "cci",
                                     categories = NULL))

  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::filter(.data$cohort_definition_id == 1L) |>
                     dplyr::arrange(.data$subject_id) |>
                     dplyr::pull("cci"),
                   c(3, 29, 13, 0))

  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::filter(.data$cohort_definition_id %in% c(2L, 3L)) |>
                     dplyr::arrange(.data$cohort_definition_id, .data$cohort_start_date) |>
                     dplyr::pull("cci"),
                   c(0, 3, 3))

  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::filter(.data$cohort_definition_id %in% c(4L, 5L, 6L)) |>
                     dplyr::arrange(.data$cohort_definition_id) |>
                     dplyr::pull("cci"),
                   c(NA_real_, 1, 0))

  expect_no_error(cdm[["cohort"]] <- cdm[["cohort"]] |>
                    addCharlsonIndex(indexDate = "index_date",
                                     ageAdjusted = FALSE,
                                     conceptSet = conceptSet,
                                     inObservation = FALSE,
                                     nameStyle = "cci_all_records",
                                     categories = NULL))

  # Records outside the observation period qualify, but the index date must
  # still be within an observation period.
  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::filter(.data$cohort_definition_id %in% c(4L, 5L, 6L)) |>
                     dplyr::arrange(.data$cohort_definition_id) |>
                     dplyr::pull("cci_all_records"),
                   c(NA_real_, 2, 3))

  expect_no_error(cdm[["cohort"]] <- cdm[["cohort"]] |>
                    addCharlsonIndex(indexDate = "index_date",
                                     ageAdjusted = FALSE,
                                     conceptSet = conceptSet,
                                     inObservation = TRUE,
                                     nameStyle = "cci_observed_records",
                                     categories = NULL))
  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::pull("cci_observed_records"),
                   cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::pull("cci"))
  expect_error(
    addCharlsonIndex(cdm[["cohort"]], conceptSet = conceptSet, inObservation = NA),
    "inObservation"
  )

  expect_no_error(cdm[["cohort"]] <- cdm[["cohort"]] |>
                    addCharlsonIndex(indexDate = "index_date",
                                     ageAdjusted = TRUE,
                                     conceptSet = conceptSet,
                                     nameStyle = "cci_aa",
                                     categories = NULL))

  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::filter(.data$cohort_definition_id == 1L) |>
                     dplyr::arrange(.data$subject_id) |>
                     dplyr::pull("cci_aa"),
                   c(5, 30, 13, 0))

  expect_true(is.na(cdm[["cohort"]] |>
                      dplyr::filter(.data$cohort_definition_id == 4L) |>
                      dplyr::collect() |>
                      dplyr::pull("cci_aa")))

  expect_no_error(cdm[["cohort"]] <- cdm[["cohort"]] |>
                    addCharlsonIndex(indexDate = "index_date",
                                     ageAdjusted = FALSE,
                                     conceptSet = conceptSet,
                                     nameStyle = "cci_w",
                                     categories = list("low" = c(0,1), "high" = c(1,Inf))))
  expect_identical(cdm[["cohort"]] |>
                     colnames(),
                     c("cohort_definition_id", "subject_id",  "cohort_start_date", "cohort_end_date", "index_date",
                     "cci", "cci_all_records", "cci_observed_records", "cci_aa", "cci_w", "cci_w_categories"))
  expect_identical(cdm[["cohort"]] |>
                     dplyr::collect() |>
                     dplyr::filter(.data$cohort_definition_id == 1L) |>
                     dplyr::arrange(.data$subject_id) |>
                     dplyr::pull("cci_w_categories"),
                   c("high", "high", "high", "low"))

  expect_identical(cdm[["cohort"]] |>
                     dplyr::filter(.data$cohort_definition_id == 4L) |>
                     dplyr::collect() |>
                     dplyr::pull("cci_w_categories"),
                   "missing")

})
