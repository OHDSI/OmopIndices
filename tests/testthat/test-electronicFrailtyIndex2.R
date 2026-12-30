test_that("EFI2 combined deficits use either eligible source once", {
  start <- as.Date("2000-01-01")
  deficitNames <- c("activity_limitation", "copd", "skin_ulcer", "peripheral_vascular")
  measurementNames <- c(
    "barthel_measurement", "copd_measurement", "skin_ulcer_measurement",
    "peripheral_vascular_measurement"
  )
  scores <- c(0.018, 0.014, 0.026, 0.003)
  lower <- c(0, 1, 1, 0)
  upper <- c(90, Inf, Inf, 0.9499)

  measurements <- purrr::map_dfr(seq_along(deficitNames), \(i) {
    ids <- (i - 1L) * 8L + seq_len(8L)
    dplyr::tibble(
      person_id = ids[c(1:7, 6)],
      measurement_concept_id = as.integer(100 + i),
      measurement_date = start + c(0, 0, 0, 0, 0, 0, 11, 5),
      value_as_number = c(
        lower[i], if (is.infinite(upper[i])) lower[i] + 10 else upper[i],
        lower[i] - 0.0001, if (is.infinite(upper[i])) NA_real_ else upper[i] + 0.0001,
        lower[i], lower[i], lower[i], lower[i] - 0.0001
      )
    )
  }) |>
    dplyr::mutate(
      measurement_id = dplyr::row_number(), value_as_concept_id = NA_integer_,
      value_source_value = NA_character_,
      unit_concept_id = 0L, measurement_type_concept_id = 0L
    )
  conditions <- purrr::map_dfr(seq_along(deficitNames), \(i) {
    ids <- (i - 1L) * 8L + seq_len(8L)
    dplyr::tibble(person_id = ids[c(5, 8)], condition_concept_id = as.integer(i))
  }) |>
    dplyr::mutate(
      condition_occurrence_id = dplyr::row_number(),
      condition_start_date = start, condition_end_date = start,
      condition_type_concept_id = 0L
    )
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:32, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:32, person_id = 1:32,
        observation_period_start_date = start - 100,
        observation_period_end_date = start + 100,
        period_type_concept_id = 0L
      ),
      condition_occurrence = conditions,
      measurement = measurements,
      concept = dplyr::tibble(
        concept_id = c(1:4, 101:104),
        concept_name = c(deficitNames, measurementNames),
        domain_id = c(rep("Condition", 4), rep("Measurement", 4)),
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 100
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1:32,
      cohort_start_date = start + 10, cohort_end_date = start + 10
    )),
    cdmName = "efi2_combined"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- c(
    rlang::set_names(as.list(1:4), deficitNames),
    rlang::set_names(as.list(101:104), measurementNames)
  )
  definition <- indexDefinitions$electronic_frailty_index_2 |>
    purrr::keep(\(x) length(x$concept_set) == 1 &&
                  x$concept_set %in% c(deficitNames, measurementNames))
  expect_length(definition, 8)
  expect_setequal(getNeededConcepts(definition), names(conceptSet))

  expected <- purrr::map(scores, \(score) {
    c(score, score, 0, 0, score, 0, 0, score)
  }) |>
    purrr::flatten_dbl()
  result <- addIndex(
    x = cdm$cohort, definition = definition, indexDate = "cohort_start_date",
    conceptSet = conceptSet, categories = NULL, nameStyle = "score",
    name = "efi2_combined_score"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id)
  expect_equal(result$score, expected)

  cohorts <- indexCohort(
    cdm = cdm, definition = definition,
    categories = list(none = c(0, 0), active = c(0.001, Inf)),
    name = "efi2_combined_cohort", conceptSet = conceptSet,
    subsetCohort = NULL, subsetCohortId = NULL
  )
  cohortNames <- cohorts |>
    omopgenerics::settings() |>
    dplyr::select("cohort_definition_id", "cohort_name")
  atIndex <- cohorts |>
    dplyr::filter(.data$cohort_start_date <= !!(start + 10),
                  .data$cohort_end_date >= !!(start + 10)) |>
    dplyr::collect() |>
    dplyr::left_join(cohortNames, by = "cohort_definition_id") |>
    dplyr::arrange(.data$subject_id)
  expect_equal(atIndex$subject_id, 1:32)
  expect_equal(atIndex$cohort_name, ifelse(expected > 0, "active", "none"))
})

test_that("the full EFI2 wrapper scores a measurement with complete codelists", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1L, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1L, person_id = 1L,
        observation_period_start_date = start - 100,
        observation_period_end_date = start + 100,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = integer(), person_id = integer(),
        condition_concept_id = integer(), condition_start_date = as.Date(character()),
        condition_end_date = as.Date(character()), condition_type_concept_id = integer()
      ),
      drug_era = dplyr::tibble(
        drug_era_id = 1L, person_id = 1L, drug_concept_id = 3L,
        drug_era_start_date = start, drug_era_end_date = start,
        drug_exposure_count = 1L, gap_days = 0L
      ),
      measurement = dplyr::tibble(
        measurement_id = 1:2, person_id = 1L, measurement_concept_id = c(2L, 4L),
        measurement_date = start, value_as_number = c(1, -1),
        value_as_concept_id = NA_integer_, value_source_value = NA_character_,
        unit_concept_id = 0L,
        measurement_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = 1:4, concept_name = c("Condition", "COPD measurement", "Drug", "Other measurement"),
        domain_id = c("Condition", "Measurement", "Drug", "Measurement"), vocabulary_id = "SNOMED",
        concept_class_id = "Clinical Finding", standard_concept = "S",
        concept_code = as.character(concept_id), valid_start_date = start - 100,
        valid_end_date = start + 100
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1L,
      cohort_start_date = start + 10, cohort_end_date = start + 10
    )),
    cdmName = "efi2_wrapper"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- getNeededConcepts(indexDefinitions$electronic_frailty_index_2) |>
    rlang::set_names() |>
    purrr::map(\(x) 1L)
  measurementNames <- indexDefinitions$electronic_frailty_index_2 |>
    purrr::keep(\(x) x$type == "measurement") |>
    purrr::map_chr("concept_set")
  conceptSet[measurementNames] <- list(4L)
  conceptSet$copd_measurement <- 2L

  result <- cdm$cohort |>
    addElectronicFrailtyIndex2(conceptSet = conceptSet, name = "efi2_full") |>
    dplyr::collect()
  expect_equal(result$efi2, 0.060)
  expect_equal(result$efi2_categories, "robust")
})

test_that("additional EFI2 deficits have the expected component rules", {
  definition <- indexDefinitions$electronic_frailty_index_2
  expected <- dplyr::tribble(
    ~concept_set, ~type, ~lookback_days, ~score, ~group_name, ~require_age,
    "cognitive_impairment", "concept", Inf, 0.013, "cognition", FALSE,
    "cognitive_impairment_measurement", "measurement", Inf, 0.013, "cognition", FALSE,
    "respiratory_disease_long", "concept", Inf, 0.001, "respiratory_disease", FALSE,
    "respiratory_disease_short", "concept", 5 * 365, 0.001, "respiratory_disease", FALSE,
    "social_vulnerability_long", "concept", Inf, 0.028, "social_vulnerability", FALSE,
    "social_vulnerability_short", "concept", 5 * 365, 0.028, "social_vulnerability", FALSE,
    "weight_loss_long", "concept", Inf, 0.023, "weight_loss", FALSE,
    "weight_loss_short", "concept", 5 * 365, 0.023, "weight_loss", FALSE,
    "falls_long", "concept_with_requirements", Inf, 0.074, "falls", TRUE,
    "falls_short", "concept_with_requirements", 5 * 365, 0.074, "falls", TRUE,
    "falls_measurement", "measurement", Inf, 0.074, "falls", FALSE,
    "atrial_fibrilation", "concept", Inf, 0.015, "atrial_fibrilation", FALSE,
    "atrial_fibrilation_old", "concept_with_requirements", Inf, 0.015, "atrial_fibrilation", TRUE,
    "atrial_fibrilation_measurement", "measurement", Inf, 0.015, "atrial_fibrilation", FALSE,
    "housebound_long", "concept", Inf, 0.039, "housebound", FALSE,
    "housebound_short", "concept_with_requirements", 5 * 365, 0.039, "housebound", TRUE
  )

  purrr::walk(seq_len(nrow(expected)), \(i) {
    components <- purrr::keep(definition, \(x) {
      length(x$concept_set) == 1 && x$concept_set == expected$concept_set[i]
    })
    expect_equal(length(components), 1L, info = expected$concept_set[i])
    if (length(components) != 1) return(invisible(NULL))
    component <- components[[1]]
    expect_equal(component$type, expected$type[i], info = expected$concept_set[i])
    expect_equal(component$lookback_days, expected$lookback_days[i], info = expected$concept_set[i])
    expect_equal(component$group_name, expected$group_name[i], info = expected$concept_set[i])
    score <- if (component$type == "measurement") component$values[[1]]$score else component$score
    expect_equal(score, expected$score[i], info = expected$concept_set[i])
    if (expected$require_age[i]) {
      expect_equal(component$require_age, c(55, Inf), info = expected$concept_set[i])
    } else {
      expect_null(component$require_age, info = expected$concept_set[i])
    }
  })

  measurementRanges <- list(
    cognitive_impairment_measurement = c(8, Inf),
    falls_measurement = c(1, Inf),
    atrial_fibrilation_measurement = c(1, Inf)
  )
  purrr::iwalk(measurementRanges, \(range, name) {
    component <- purrr::keep(definition, \(x) identical(x$concept_set, name))
    if (length(component) == 1) {
      expect_equal(component[[1]]$values[[1]]$value_as_number, range)
    }
  })

  cognitiveOrder <- purrr::map_chr(definition, \(x) {
    if (identical(x$group_name, "cognition")) x$concept_set else ""
  })
  expect_equal(
    cognitiveOrder[cognitiveOrder != ""],
    c("dementia", "cognitive_impairment", "cognitive_impairment_measurement", "memory_concerns")
  )
})

test_that("EFI2 cognition uses dementia then cognitive impairment then memory concerns", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:8, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:8, person_id = 1:8,
        observation_period_start_date = start - 100,
        observation_period_end_date = start + 100,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:11,
        person_id = c(1L, 1L, 1L, 2L, 2L, 3L, 4L, 5L, 7L, 8L, 8L),
        condition_concept_id = c(1L, 2L, 3L, 2L, 3L, 3L, 3L, 2L, 3L, 1L, 3L),
        condition_start_date = start, condition_end_date = start,
        condition_type_concept_id = 0L
      ),
      measurement = dplyr::tibble(
        measurement_id = 1:4, person_id = c(1L, 3L, 5L, 7L),
        measurement_concept_id = 4L, measurement_date = start,
        value_as_number = c(8, 8, 8, 7.99), value_as_concept_id = NA_integer_,
        value_source_value = NA_character_, unit_concept_id = 0L,
        measurement_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = 1:4,
        concept_name = c("Dementia", "Cognitive impairment", "Memory concerns", "Cognition measurement"),
        domain_id = c("Condition", "Condition", "Condition", "Measurement"),
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 100
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1:8,
      cohort_start_date = start + 10, cohort_end_date = start + 10
    )),
    cdmName = "efi2_cognition"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- list(
    dementia = 1L, cognitive_impairment = 2L, memory_concerns = 3L,
    cognitive_impairment_measurement = 4L
  )
  definition <- indexDefinitions$electronic_frailty_index_2 |>
    purrr::keep(\(x) identical(x$group_name, "cognition"))
  expected <- c(0.049, 0.013, 0.013, 0.014, 0.013, 0, 0.014, 0.049)
  result <- addIndex(
    x = cdm$cohort, definition = definition, indexDate = "cohort_start_date",
    conceptSet = conceptSet, categories = NULL, nameStyle = "score",
    name = "efi2_cognition_score"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id)
  expect_equal(result$score, expected)

  cohorts <- indexCohort(
    cdm = cdm, definition = definition,
    categories = list(none = c(0, 0), cognitive = c(0.013, 0.013),
                      memory = c(0.014, 0.014), dementia = c(0.049, 0.049)),
    name = "efi2_cognition_cohort", conceptSet = conceptSet,
    subsetCohort = NULL, subsetCohortId = NULL
  )
  cohortNames <- cohorts |>
    omopgenerics::settings() |>
    dplyr::select("cohort_definition_id", "cohort_name")
  atIndex <- cohorts |>
    dplyr::filter(.data$cohort_start_date <= !!(start + 10),
                  .data$cohort_end_date >= !!(start + 10)) |>
    dplyr::collect() |>
    dplyr::left_join(cohortNames, by = "cohort_definition_id") |>
    dplyr::arrange(.data$subject_id)
  expect_equal(atIndex$subject_id, 1:8)
  expect_equal(atIndex$cohort_name, c(
    "dementia", "cognitive", "cognitive", "memory",
    "cognitive", "none", "memory", "dementia"
  ))
})

test_that("EFI2 BMI distinguishes underweight, other BMI and missing records", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:11, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:11, person_id = 1:11,
        observation_period_start_date = start - 100,
        observation_period_end_date = start + 100,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:5, person_id = c(2L, 3L, 7L, 7L, 8L),
        condition_concept_id = c(1L, 2L, 1L, 2L, 2L),
        condition_start_date = start, condition_end_date = start,
        condition_type_concept_id = 0L
      ),
      measurement = dplyr::tibble(
        measurement_id = 1:6, person_id = c(4L, 5L, 6L, 8L, 9L, 10L),
        measurement_concept_id = 3L,
        measurement_date = start + c(0, 0, 0, 0, 11, 0),
        value_as_number = c(18.4, 18.5, 18.6, 18.4, 17, 0),
        value_as_concept_id = NA_integer_, value_source_value = NA_character_,
        unit_concept_id = 0L,
        measurement_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = 1:3,
        concept_name = c("Underweight", "Not underweight", "BMI"),
        domain_id = c("Condition", "Condition", "Measurement"),
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 100
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1:11,
      cohort_start_date = start + 10, cohort_end_date = start + 10
    )),
    cdmName = "efi2_bmi"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- list(underweight = 1L, not_underweight = 2L, bmi_measurement = 3L)
  definition <- indexDefinitions$electronic_frailty_index_2 |>
    purrr::keep(\(x) identical(x$group_name, "bmi"))
  expected <- c(0.030, 0.052, 0, 0.052, 0.052, 0, 0.052, 0.052, 0.030, 0.052, 0.030)
  result <- addIndex(
    x = cdm$cohort, definition = definition, indexDate = "cohort_start_date",
    conceptSet = conceptSet, categories = NULL, nameStyle = "score",
    name = "efi2_bmi_score"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id)
  expect_equal(result$score, expected)

  cohorts <- indexCohort(
    cdm = cdm, definition = definition,
    categories = list(other = c(0, 0), missing = c(0.030, 0.030),
                      underweight = c(0.052, 0.052)),
    name = "efi2_bmi_cohort", conceptSet = conceptSet,
    subsetCohort = NULL, subsetCohortId = NULL
  )
  cohortNames <- cohorts |>
    omopgenerics::settings() |>
    dplyr::select("cohort_definition_id", "cohort_name")
  atIndex <- cohorts |>
    dplyr::filter(.data$cohort_start_date <= !!(start + 10),
                  .data$cohort_end_date >= !!(start + 10)) |>
    dplyr::collect() |>
    dplyr::left_join(cohortNames, by = "cohort_definition_id") |>
    dplyr::arrange(.data$subject_id)
  expect_equal(atIndex$subject_id, 1:11)
  expect_equal(atIndex$cohort_name, c(
    "missing", "underweight", "other", "underweight", "underweight", "other",
    "underweight", "underweight", "missing", "underweight", "missing"
  ))
})

test_that("repeated measurements respect a finite lookback", {
  start <- as.Date("2000-01-01")
  definition <- indexDefinitions$electronic_frailty_index_2 |>
    purrr::keep(\(x) identical(x$concept_set, "diastolic_presure"))
  expect_length(definition, 1)
  expect_equal(definition[[1]]$number_repetitions, 3L)
  expect_equal(definition[[1]]$lookback_days, 5 * 365)

  measurements <- dplyr::tibble(
    person_id = c(rep(1L, 8), rep(2L, 3), rep(3L, 3), rep(4L, 3), rep(5L, 3)),
    measurement_date = start + c(0, 10, 20, 20, 22, 2000, 2001, 2002,
                                 0, 0, 1, 0, 10, 20, 0, 10, 20, 1, 2, 3),
    value_as_number = c(0, 60, 50, 30, 80, 40, 40, 40,
                        40, 40, 40, 40, 40, 61, 40, 40, 40, 40, 40, 40)
  ) |>
    dplyr::mutate(
      measurement_id = dplyr::row_number(), measurement_concept_id = 1L,
      value_as_concept_id = NA_integer_, value_source_value = NA_character_,
      unit_concept_id = 0L,
      measurement_type_concept_id = 0L
    )
  index <- dplyr::tibble(
    subject_id = c(1L, 1L, 1L, 1L, 1L, 2L, 3L, 4L, 5L, 5L, 6L),
    cohort_start_date = start + c(19, 20, 1825, 1826, 2002, 20, 20, 1826, 1826, 1827, 20)
  ) |>
    dplyr::mutate(cohort_definition_id = 1L, cohort_end_date = .data$cohort_start_date)
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:6, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:6, person_id = 1:6,
        observation_period_start_date = start, observation_period_end_date = start + 4000,
        period_type_concept_id = 0L
      ),
      measurement = measurements,
      concept = dplyr::tibble(
        concept_id = 1L, concept_name = "Blood pressure", domain_id = "Measurement",
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = "1",
        valid_start_date = start - 100, valid_end_date = start + 5000
      )
    ),
    cohortTables = list(cohort = index),
    cdmName = "efi2_hypotension"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- list(diastolic_presure = 1L)
  expected <- c(0, 0.022, 0.022, 0, 0.022, 0, 0, 0, 0.022, 0, 0)
  result <- addIndex(
    x = cdm$cohort, definition = definition, indexDate = "cohort_start_date",
    conceptSet = conceptSet, categories = NULL, nameStyle = "score", name = "hypotension_score"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id, .data$cohort_start_date)
  expect_equal(result$score, expected)

  cohorts <- indexCohort(
    cdm = cdm, definition = definition,
    categories = list(none = c(0, 0), active = c(0.022, 0.022)),
    name = "hypotension_cohort", conceptSet = conceptSet,
    subsetCohort = NULL, subsetCohortId = NULL
  )
  cohortNames <- cohorts |>
    omopgenerics::settings() |>
    dplyr::select("cohort_definition_id", "cohort_name")
  atIndex <- index |>
    dplyr::left_join(
      cohorts |>
        dplyr::collect() |>
        dplyr::left_join(cohortNames, by = "cohort_definition_id"),
      by = dplyr::join_by(
        subject_id, x$cohort_start_date >= y$cohort_start_date,
        x$cohort_start_date <= y$cohort_end_date
      )
    ) |>
    dplyr::arrange(.data$subject_id, .data$cohort_start_date.x)
  expect_equal(atIndex$cohort_name, ifelse(expected > 0, "active", "none"))
})

test_that("EFI2 hypotension scores any of its four sources once", {
  start <- as.Date("2000-01-01")
  definition <- indexDefinitions$electronic_frailty_index_2 |>
    purrr::keep(\(x) identical(x$group_name, "hypotension"))
  expect_equal(purrr::map_chr(definition, "concept_set"),
               c("hypotension_long", "hypotension_short", "diastolic_presure", "systolic_presure"))
  expect_equal(purrr::map_dbl(definition, "lookback_days"), c(Inf, 5 * 365, 5 * 365, 5 * 365))
  expect_equal(purrr::map_int(definition[3:4], "number_repetitions"), c(3L, 3L))
  expect_equal(definition[[3]]$values[[1]]$value_as_number, c(0, 60))
  expect_equal(definition[[4]]$values[[1]]$value_as_number, c(0, 90))

  measurements <- dplyr::tribble(
    ~person_id, ~measurement_concept_id, ~day, ~value_as_number,
    3L, 1L, 0, 0, 3L, 1L, 1, 60, 3L, 1L, 2, 59,
    4L, 2L, 0, 0, 4L, 2L, 1, 90, 4L, 2L, 2, 89,
    5L, 1L, 0, 40, 5L, 1L, 1, 40, 5L, 1L, 2, 40,
    5L, 2L, 0, 80, 5L, 2L, 1, 80, 5L, 2L, 2, 80,
    6L, 1L, 0, 40, 6L, 1L, 0, 40, 6L, 1L, 1, 40, 6L, 2L, 2, 80,
    7L, 1L, 0, 61, 7L, 1L, 1, 61, 7L, 1L, 2, 61,
    7L, 2L, 0, 91, 7L, 2L, 1, 91, 7L, 2L, 2, 91,
    9L, 2L, 0, 90, 9L, 2L, 1, 0, 9L, 2L, 2, 89, 9L, 2L, 3, 91
  ) |>
    dplyr::mutate(
      measurement_id = dplyr::row_number(), measurement_date = start + .data$day,
      value_as_concept_id = NA_integer_, value_source_value = NA_character_,
      unit_concept_id = 0L,
      measurement_type_concept_id = 0L
    ) |>
    dplyr::select(-"day")
  index <- dplyr::tibble(
    subject_id = c(1L, 2L, 2L, 3L, 3L, 3L, 4L, 5L, 6L, 7L, 8L, 9L),
    cohort_start_date = start + c(2000, 1825, 1826, 1, 2, 2000, 2000, 2, 2, 2, 2, 3),
    cohort_definition_id = 1L
  ) |>
    dplyr::mutate(cohort_end_date = .data$cohort_start_date)
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:9, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:9, person_id = 1:9,
        observation_period_start_date = start, observation_period_end_date = start + 4000,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:3, person_id = c(1L, 2L, 5L),
        condition_concept_id = c(3L, 4L, 3L),
        condition_start_date = start, condition_end_date = start,
        condition_type_concept_id = 0L
      ),
      measurement = measurements,
      concept = dplyr::tibble(
        concept_id = 1:4, concept_name = c("Diastolic", "Systolic", "Hypotension", "Short"),
        domain_id = c("Measurement", "Measurement", "Condition", "Condition"),
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 5000
      )
    ),
    cohortTables = list(cohort = index),
    cdmName = "efi2_hypotension_sources"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- list(
    hypotension_long = 3L, hypotension_short = 4L,
    diastolic_presure = 1L, systolic_presure = 2L
  )
  expected <- c(0.022, 0.022, 0, 0, 0.022, 0, 0, 0.022, 0, 0, 0, 0.022)
  result <- addIndex(
    x = cdm$cohort, definition = definition, indexDate = "cohort_start_date",
    conceptSet = conceptSet, categories = NULL, nameStyle = "score", name = "hypotension_score"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id, .data$cohort_start_date)
  expect_equal(result$score, expected)

  cohorts <- indexCohort(
    cdm = cdm, definition = definition,
    categories = list(none = c(0, 0), active = c(0.022, 0.022)),
    name = "hypotension_cohort", conceptSet = conceptSet,
    subsetCohort = NULL, subsetCohortId = NULL
  )
  cohortNames <- cohorts |>
    omopgenerics::settings() |>
    dplyr::select("cohort_definition_id", "cohort_name")
  atIndex <- index |>
    dplyr::left_join(
      cohorts |>
        dplyr::collect() |>
        dplyr::left_join(cohortNames, by = "cohort_definition_id"),
      by = dplyr::join_by(
        subject_id, x$cohort_start_date >= y$cohort_start_date,
        x$cohort_start_date <= y$cohort_end_date
      )
    ) |>
    dplyr::arrange(.data$subject_id, .data$cohort_start_date.x)
  expect_equal(atIndex$cohort_name, ifelse(expected > 0, "active", "none"))
})

test_that("EFI2 alcohol uses separate weekly and daily measurement codelists", {
  start <- as.Date("2000-01-01")
  definition <- indexDefinitions$electronic_frailty_index_2 |>
    purrr::keep(\(x) identical(x$group_name, "alcohol"))
  components <- getComponents(definition)
  expect_equal(
    components |>
      purrr::keep(\(x) x$type == "measurement") |>
      purrr::map_chr("concept_set"),
    c("alcohol_intake_week", "alcohol_intake_day")
  )
  expect_setequal(
    getNeededConcepts(definition),
    c(
      "alcohol_intake_week", "alcohol_intake_day", "harmful_alcohol",
      "previous_harmful_or_high_alcohol", "zero_or_low_alcohol"
    )
  )
  expect_equal(
    getScoreTable(definition) |>
      dplyr::arrange(.data$group_hierarchy) |>
      dplyr::pull("concept_set"),
    c("harmful_alcohol", "weekly_harmful", "daily_harmful",
      "previous_harmful_or_high_alcohol", "weekly_high", "daily_high",
      "zero_or_low_alcohol", "weekly_zero_or_low", "daily_zero_or_low",
      "alcohol_missing")
  )

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:8, gender_concept_id = 0L, year_of_birth = 1950L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:8, person_id = 1:8,
        observation_period_start_date = start - 100,
        observation_period_end_date = start + 100,
        period_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:3, person_id = c(1L, 4L, 5L),
        condition_concept_id = c(3L, 4L, 5L),
        condition_start_date = start, condition_end_date = start,
        condition_type_concept_id = 0L
      ),
      measurement = dplyr::tibble(
        measurement_id = 1:5, person_id = c(2L, 3L, 6L, 7L, 7L),
        measurement_concept_id = c(1L, 2L, 1L, 1L, 2L),
        measurement_date = start,
        value_as_number = c(50, 400, 30, 10, 200),
        value_as_concept_id = NA_integer_,
        value_source_value = NA_character_,
        unit_concept_id = c(10L, 11L, 10L, 10L, 11L),
        measurement_type_concept_id = 0L
      ),
      concept = dplyr::tibble(
        concept_id = c(1:5, 10L, 11L),
        concept_name = c(
          "Weekly alcohol intake", "Daily alcohol intake", "Harmful alcohol",
          "Previous harmful alcohol", "Zero or low alcohol", "Weekly units", "Daily units"
        ),
        domain_id = c(
          "Measurement", "Measurement", "Condition", "Condition", "Condition", "Unit", "Unit"
        ),
        vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
        standard_concept = "S", concept_code = as.character(concept_id),
        valid_start_date = start - 100, valid_end_date = start + 100
      )
    ),
    cohortTables = list(cohort = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1:8,
      cohort_start_date = start + 10, cohort_end_date = start + 10
    )),
    cdmName = "efi2_alcohol"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  conceptSet <- list(
    alcohol_intake_week = 1L, alcohol_intake_day = 2L,
    harmful_alcohol = 3L, previous_harmful_or_high_alcohol = 4L,
    zero_or_low_alcohol = 5L,
    alcohol_units_per_week = 10L, alcohol_units_per_day = 11L
  )
  result <- addIndex(
    x = cdm$cohort, definition = definition, indexDate = "cohort_start_date",
    conceptSet = conceptSet, categories = NULL, nameStyle = "score",
    name = "alcohol_score"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id)
  expect_equal(result$score, c(0.027, 0.027, 0.027, 0.162, 0, 0.162, 0.162, 0.016))

  cohorts <- indexCohort(
    cdm = cdm, definition = definition,
    categories = list(low = c(0, 0), missing = c(0.016, 0.016),
                      harmful = c(0.027, 0.027), high = c(0.162, 0.162)),
    name = "alcohol_cohort", conceptSet = conceptSet,
    subsetCohort = NULL, subsetCohortId = NULL
  )
  cohortNames <- cohorts |>
    omopgenerics::settings() |>
    dplyr::select("cohort_definition_id", "cohort_name")
  atIndex <- cohorts |>
    dplyr::filter(.data$cohort_start_date <= !!(start + 10),
                  .data$cohort_end_date >= !!(start + 10)) |>
    dplyr::collect() |>
    dplyr::left_join(cohortNames, by = "cohort_definition_id") |>
    dplyr::arrange(.data$subject_id)
  expect_equal(atIndex$subject_id, 1:8)
  expect_equal(atIndex$cohort_name, c(
    "harmful", "harmful", "harmful", "high", "low", "high", "high", "missing"
  ))
})
