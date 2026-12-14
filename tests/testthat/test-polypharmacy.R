test_that("polypharmacy counts distinct drugs in the lookback window", {
  start <- as.Date("2000-01-01")
  cdm <- suppressWarnings(
    omock::mockCdmReference(vocabularySet = "GiBleed") |>
      omock::mockCdmFromTables(tables = list(
        observation_period = dplyr::tibble(
          observation_period_id = 1L, person_id = 1L,
          observation_period_start_date = start,
          observation_period_end_date = start + 30,
          period_type_concept_id = 0L
        ),
        drug_era = dplyr::tibble(
          drug_era_id = 1:4, person_id = 1L,
          drug_concept_id = c(1L, 2L, 3L, 2L),
          drug_era_start_date = start + c(-5, 1, 3, 2),
          drug_era_end_date = start + c(-1, 3, 7, 5),
          drug_exposure_count = 1L, gap_days = 0L
        )
      )) |>
      copyCdm()
  )
  on.exit(dropCreatedTables(cdm = cdm), add = TRUE)
  cdm <- omopgenerics::insertTable(
    cdm, name = "index_dates",
    table = dplyr::tibble(person_id = 1L, index_date = start + c(3, 10, 30, 40))
  )

  result <- cdm$index_dates |>
    addPolypharmacy(
      indexDate = "index_date", lookbackDays = 15, overlap = TRUE,
      categories = list(none = c(0, 0), multiple = c(2, Inf)),
      name = "concurrent"
    ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$index_date)
  expect_equal(result$polypharmacy, c(2, 2, 0, NA))
  expect_identical(result$polypharmacy_categories, c("multiple", "multiple", "none", "missing"))

  result <- cdm$index_dates |>
    addPolypharmacy(
      indexDate = "index_date", lookbackDays = 15, overlap = FALSE,
      inObservation = FALSE, name = "distinct_drugs"
    ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$index_date)
  expect_equal(result$polypharmacy, c(3, 3, 0, NA))

  result <- cdm$index_dates |>
    addPolypharmacy(indexDate = "index_date", name = "on_date") |>
    dplyr::collect() |>
    dplyr::arrange(.data$index_date)
  expect_equal(result$polypharmacy, c(2, 0, 0, NA))

  result <- cdm$index_dates |>
    addPolypharmacy(
      indexDate = "index_date", lookbackDays = Inf, overlap = FALSE,
      name = "all_history"
    ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$index_date)
  expect_equal(result$polypharmacy, c(2, 2, 2, NA))
  expect_error(addPolypharmacy(cdm$index_dates, indexDate = "index_date", lookbackDays = -1))
})

test_that("polypharmacy bands include people with no drug records", {
  start <- as.Date("2000-01-01")
  cdm <- suppressWarnings(
    omock::mockCdmReference(vocabularySet = "GiBleed") |>
      omock::mockCdmFromTables(tables = list(
        observation_period = dplyr::tibble(
          observation_period_id = 1L, person_id = 1L,
          observation_period_start_date = start,
          observation_period_end_date = start + 30,
          period_type_concept_id = 0L
        ),
        drug_era = dplyr::tibble(
          drug_era_id = 1:2, person_id = 1L, drug_concept_id = 1:2,
          drug_era_start_date = start + c(1, 3),
          drug_era_end_date = start + c(3, 7),
          drug_exposure_count = 1L, gap_days = 0L
        )
      )) |>
      copyCdm()
  )
  on.exit(dropCreatedTables(cdm = cdm), add = TRUE)
  cdm <- omopgenerics::insertTable(
    cdm, name = "index_dates",
    table = dplyr::tibble(person_id = 1L, index_date = start + c(10, 30, 40))
  )
  definition <- list(list(
    type = "polypharmacy", lookback_days = 15, overlap = FALSE,
    drug_group = "ingredient drug_era",
    values = list(
      list(label = "none", drug_range = c(0, 0), score = 0.25),
      list(label = "multiple", drug_range = c(2, Inf), score = 0.5)
    )
  ))
  result <- addIndex(
    cdm$index_dates, definition, "index_date", NULL, NULL,
    "drug_score", name = "drug_scores"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$index_date)
  expect_equal(result$drug_score, c(0.5, 0.25, NA))
})

test_that("polypharmacy groups drug records and handles empty tables", {
  cdm <- suppressWarnings(
    omock::mockCdmReference(vocabularySet = "GiBleed") |>
      omock::mockCdmFromTables(tables = list(
        observation_period = dplyr::tibble(
          observation_period_id = 1:2, person_id = 1:2,
          observation_period_start_date = as.Date("2000-01-01"),
          observation_period_end_date = as.Date("2001-01-01"),
          period_type_concept_id = 0L
        ),
        drug_era = dplyr::tibble(
          drug_era_start_date = as.Date("2000-01-01") + c(0, 100, 60, 111, 0, 100, 60, 110),
          drug_era_end_date = as.Date("2000-01-01") + c(80, 120, 110, 130, 80, 120, 110, 130),
          drug_concept_id = c(1557272L, 1557272L, 708298L, 701322L, 1557272L, 1557272L, 708298L, 701322L),
          person_id = c(rep(1L, 4), rep(2L, 4)),
          drug_era_id = 1:8L,
          drug_exposure_count = c(1L, 2L, 3L, 2L, 1L, 1L, 3L, 3L),
          gap_days = 0L
        ),
        drug_exposure = dplyr::tibble(
          drug_exposure_id = 1:8L,
          person_id = c(rep(1L, 4), rep(2L, 4)),
          drug_concept_id = c(
            1557272L, 1557272L, 708298L, 701322L,
            1557272L, 1557272L, 708298L, 701322L
          ),
          drug_exposure_start_date = as.Date("2000-01-01") + c(0, 100, 60, 111, 0, 100, 60, 110),
          drug_exposure_end_date = as.Date("2000-01-01") + c(80, 120, 110, 130, 80, 120, 110, 130)
        ),
        concept = dplyr::tibble(
          concept_id = c(
            1557272L, 708298L, 701322L, 9001L, 9002L, 9003L,
            9101L, 9102L, 9103L
          ),
          concept_name = as.character(concept_id),
          domain_id = "Drug",
          vocabulary_id = c(rep("SNOMED", 3), rep("SNOMED", 3), rep("ATC", 3)),
          concept_class_id = c(rep("Clinical Drug", 3), rep("Ingredient", 3), rep("ATC 1st", 3)),
          standard_concept = c(rep("S", 3), rep("S", 3), rep(NA_character_, 3)),
          concept_code = as.character(concept_id),
          valid_start_date = as.Date("2000-01-01"),
          valid_end_date = as.Date("2099-12-31"),
          invalid_reason = NA_character_
        ),
        concept_ancestor = dplyr::tibble(
          ancestor_concept_id = c(9001L, 9001L, 9002L, 9101L, 9101L, 9102L),
          descendant_concept_id = c(
            1557272L, 708298L, 701322L,
            1557272L, 708298L, 701322L
          ),
          min_levels_of_separation = 1L,
          max_levels_of_separation = 1L
        )
      )) |>
      copyCdm()
  )
  on.exit(dropCreatedTables(cdm = cdm), add = TRUE)


  cdm <- omopgenerics::insertTable(
    cdm = cdm, name = "my_cohort",
    table = dplyr::tibble(
      cohort_definition_id = 1L, subject_id = 1:2,
      cohort_start_date = as.Date("2000-01-01") + 130,
      cohort_end_date = cohort_start_date
    )
  )
  cdm$my_cohort <- omopgenerics::newCohortTable(cdm$my_cohort)

  for (group in c("ingredient drug_era", "ingredient drug_exposure", "ATC 1st")) {
    result <- cdm$my_cohort |>
      addPolypharmacy(
        lookbackDays = 100, overlap = FALSE, group = group,
        name = "grouped_drugs"
      ) |>
      dplyr::collect() |>
      dplyr::arrange(.data$subject_id)
    expected <- if (group == "ingredient drug_era") c(3, 3) else c(2, 2)
    expect_equal(result$polypharmacy, expected)
  }

  result <- cdm$my_cohort |>
    addPolypharmacy(lookbackDays = 100, name = "concurrent_drugs") |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id)
  expect_equal(result$polypharmacy, c(2, 3))

  cdm$marked <- cdm$my_cohort |>
    addPolypharmacy(name = "marked")
  expect_warning(
    result <- cdm$marked |>
      addPolypharmacy(lookbackDays = 100, name = "remarked"),
    "overwritten"
  )
  expect_equal(
    result |> dplyr::collect() |> dplyr::arrange(.data$subject_id) |>
      dplyr::pull("polypharmacy"),
    c(2, 3)
  )

  cdm$drug_era <- cdm$drug_era |> dplyr::filter(.data$person_id == 0)
  expect_warning(
    result <- addPolypharmacy(
      cdm$my_cohort, categories = list(none = c(0, 0)), name = "empty_drugs"
    ),
    "table is empty"
  )
  result <- result |> dplyr::collect()
  expect_equal(result$polypharmacy, c(0, 0))
  expect_identical(result$polypharmacy_categories, c("none", "none"))
})

test_that("polypharmacy cohorts match counts throughout observation", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:2, gender_concept_id = 0L, year_of_birth = 1970L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:3, person_id = c(1L, 1L, 2L),
        observation_period_start_date = start + c(0, 12, 0),
        observation_period_end_date = start + c(8, 15, 8),
        period_type_concept_id = 0L
      ),
      drug_era = dplyr::tibble(
        drug_era_id = 1:3, person_id = 1L, drug_concept_id = c(1L, 1L, 2L),
        drug_era_start_date = start + c(1, 2, 4),
        drug_era_end_date = start + c(2, 3, 4),
        drug_exposure_count = 1L, gap_days = 0L
      ),
      drug_exposure = dplyr::tibble(
        drug_exposure_id = 1:2, person_id = 1L, drug_concept_id = 1:2,
        drug_exposure_start_date = start + c(1, 1),
        drug_exposure_end_date = start + c(1, 1),
        drug_type_concept_id = 0L
      )
    ),
    cdmName = "polypharmacy_cohort"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  categories <- list(none = c(0, 0), one = c(1, 1), multiple = c(2, Inf))
  result <- polypharmacyCohort(cdm, categories, "default_polypharmacy")
  expect_identical(
    omopgenerics::settings(result) |>
      dplyr::arrange(.data$cohort_definition_id) |>
      dplyr::pull("cohort_name"),
    names(categories)
  )
  expected <- dplyr::tibble(
    subject_id = c(1L, 1L, 1L, 1L, 2L),
    cohort_definition_id = c(1L, 2L, 1L, 1L, 1L),
    cohort_start_date = start + c(0, 1, 5, 12, 0),
    cohort_end_date = start + c(0, 4, 8, 15, 8)
  )
  result <- result |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id, .data$cohort_start_date)
  for (column in names(expected)) {
    expect_equal(result[[column]], expected[[column]])
  }

  days <- dplyr::bind_rows(
    dplyr::tibble(person_id = 1L, index_date = start + c(0:8, 12:15)),
    dplyr::tibble(person_id = 2L, index_date = start + 0:8)
  )
  cdm <- omopgenerics::insertTable(cdm, name = "index_dates", table = days)

  # The missing one-drug band must leave those days out of the cohort.
  categories <- list(none = c(0, 0), multiple = c(2, Inf))
  for (overlap in c(TRUE, FALSE)) {
    result <- polypharmacyCohort(
      cdm, categories, name = paste0("cohort_", tolower(overlap)),
      lookbackDays = 2, overlap = overlap
    ) |>
      dplyr::collect() |>
      as.data.frame()
    counts <- addPolypharmacy(
      cdm$index_dates, indexDate = "index_date", lookbackDays = 2,
      overlap = overlap, name = paste0("counts_", tolower(overlap))
    ) |>
      dplyr::collect() |>
      dplyr::mutate(expected = dplyr::case_when(
        .data$polypharmacy == 0 ~ 1L,
        .data$polypharmacy >= 2 ~ 2L,
        .default = NA_integer_
      ))
    matched <- days |>
      dplyr::left_join(
        result,
        by = dplyr::join_by(
          person_id == subject_id,
          index_date >= cohort_start_date,
          index_date <= cohort_end_date
        )
      ) |>
      dplyr::arrange(.data$person_id, .data$index_date)
    expect_equal(nrow(matched), nrow(days))
    expect_equal(
      matched$cohort_definition_id,
      counts |>
        dplyr::arrange(.data$person_id, .data$index_date) |>
        dplyr::pull("expected")
    )
  }

  # Drug exposure has two distinct concepts on day 1; drug era has only one.
  result <- polypharmacyCohort(
    cdm, list(multiple = c(2, Inf)), "concept_polypharmacy", group = "concept_id"
  ) |>
    dplyr::collect()
  expect_equal(result$subject_id, 1L)
  expect_equal(result$cohort_start_date, start + 1)
  expect_equal(result$cohort_end_date, start + 1)

  cdm <- omopgenerics::insertTable(
    cdm, name = "subset_cohort",
    table = dplyr::tibble(
      cohort_definition_id = 1:2, subject_id = 1:2,
      cohort_start_date = start + 2, cohort_end_date = start + 2
    )
  )
  cdm$subset_cohort <- omopgenerics::newCohortTable(cdm$subset_cohort)
  result <- polypharmacyCohort(
    cdm, list(all = c(0, Inf)), "subset_all", subsetCohort = "subset_cohort"
  ) |>
    dplyr::collect() |>
    dplyr::arrange(.data$subject_id, .data$cohort_start_date)
  expect_equal(unique(result$subject_id), 1:2)
  expect_equal(result$cohort_start_date, start + c(0, 12, 0))

  result <- polypharmacyCohort(
    cdm, list(all = c(0, Inf)), "subset_one", subsetCohort = "subset_cohort",
    subsetCohortId = 2L
  ) |>
    dplyr::collect()
  expect_equal(result$subject_id, 2L)
  expect_equal(result$cohort_start_date, start)
  expect_equal(result$cohort_end_date, start + 8)

  expect_error(polypharmacyCohort(cdm, categories, "bad", lookbackDays = -1))
  expect_error(polypharmacyCohort(cdm, categories, "bad", overlap = NA))
  expect_error(polypharmacyCohort(cdm, categories, "bad", group = "invalid"))
  expect_error(polypharmacyCohort(cdm, list(c(0, 1)), "bad"))
})
