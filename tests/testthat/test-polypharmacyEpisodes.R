test_that("polypharmacy episodes count drugs over the lookback window", {
  start <- as.Date("2000-01-01")
  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:3, gender_concept_id = 0L, year_of_birth = 1990L,
        race_concept_id = 0L, ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = 1:4, person_id = c(1L, 1L, 2L, 3L),
        observation_period_start_date = start + c(0, 12, 0, 0),
        observation_period_end_date = start + c(8, 15, 8, 8),
        period_type_concept_id = 0L
      ),
      drug_era = dplyr::tibble(
        drug_era_id = 1:4, person_id = c(1L, 1L, 1L, 3L),
        drug_concept_id = c(1L, 1L, 2L, 3L),
        drug_era_start_date = start + c(1, 2, 4, 4),
        drug_era_end_date = start + c(2, 3, 4, NA),
        drug_exposure_count = 1L, gap_days = 0L
      ),
      drug_exposure = dplyr::tibble(
        drug_exposure_id = 1:4, person_id = c(1L, 1L, 1L, 3L),
        drug_concept_id = c(1L, 1L, 2L, 3L),
        drug_exposure_start_date = start + c(1, 2, 4, 4),
        drug_exposure_end_date = start + c(2, 3, 4, NA),
        drug_type_concept_id = 0L
      )
    ),
    cdmName = "polypharmacy_episodes"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  comp <- list(
    drug_group = "ingredient drug_era", lookback_days = 2,
    overlap = FALSE, score = "value"
  )
  scoreTable <- dplyr::tibble(
    concept_set = c("none", "one", "multiple"),
    group_name = "drugs", group_hierarchy = 1:3, score = c(0.5, 1, 2)
  )
  days <- dplyr::bind_rows(
    dplyr::tibble(person_id = 1L, date = start + c(0:8, 12:15)),
    dplyr::tibble(person_id = 2L, date = start + 0:8),
    dplyr::tibble(person_id = 3L, date = start + 0:8)
  )
  cdm <- omopgenerics::insertTable(
    cdm, name = "index_dates",
    table = days |>
      dplyr::mutate(
        index_date = .data$date,
        obs_start = dplyr::if_else(.data$date >= start + 12, start + 12, start),
        obs_end = dplyr::if_else(.data$date >= start + 12, start + 15, start + 8)
      ) |>
      dplyr::select(!"date")
  )
  scores <- function(comp) {
    comp$tmp_name <- omopgenerics::uniqueTableName()
    result <- getPolypharmacyEpisodes(cdm$person, comp, scoreTable) |>
      dplyr::collect() |>
      dplyr::mutate(end_date = dplyr::coalesce(.data$end_date, start + 15))
    days |>
      dplyr::left_join(
        result,
        by = dplyr::join_by("person_id", x$date >= y$start_date, x$date <= y$end_date)
      ) |>
      dplyr::arrange(.data$person_id, .data$date)
  }
  recordScores <- function(comp) {
    comp$tmp_name <- omopgenerics::uniqueTableName()
    getPolypharmacyRecords(cdm$index_dates, comp, scoreTable, inObservation = TRUE) |>
      dplyr::collect() |>
      dplyr::arrange(.data$person_id, .data$index_date) |>
      dplyr::pull("score")
  }

  # The two overlapping records for drug 1 count as one drug.
  result <- scores(comp)
  expect_equal(nrow(result), nrow(days))
  expect_equal(result$score, c(
    0, 1, 1, 1, 2, 2, 1, 0, 0, rep(0, 13), 0, 0, 0, 0, 1, 1, 1, 0, 0
  ))
  expect_equal(result$score, recordScores(comp))

  # Drugs 1 and 2 are never concurrent, although both are in the lookback.
  comp$overlap <- TRUE
  result <- scores(comp)
  expect_equal(nrow(result), nrow(days))
  expect_equal(result$score, c(
    0, 1, 1, 1, 1, 1, 1, 0, 0, rep(0, 13), 0, 0, 0, 0, 1, 1, 1, 0, 0
  ))
  expect_equal(result$score, recordScores(comp))

  # A zero-drug band can contribute a nonzero score.
  comp$overlap <- FALSE
  comp$score <- NULL
  comp$values <- list(
    list(label = "none", drug_range = c(0, 0)),
    list(label = "one", drug_range = c(1, 1)),
    list(label = "multiple", drug_range = c(2, Inf))
  )
  result <- scores(comp)
  expect_equal(nrow(result), nrow(days))
  expect_equal(result$score, c(
    0.5, 1, 1, 1, 2, 2, 1, 0.5, 0.5, rep(0.5, 13),
    0.5, 0.5, 0.5, 0.5, 1, 1, 1, 0.5, 0.5
  ))
  expect_equal(result$score, recordScores(comp))

  # An infinite lookback retains drugs after their last exposure, but does not
  # carry drugs from a previous observation period into a later one.
  comp$score <- "value"
  comp$lookback_days <- Inf
  result <- scores(comp)
  expect_equal(nrow(result), nrow(days))
  expect_equal(result$score, c(
    0, 1, 1, 1, 2, 2, 2, 2, 2, rep(0, 13), 0, 0, 0, 0, 1, 1, 1, 1, 1
  ))
  expect_equal(result$score, recordScores(comp))

  comp$overlap <- TRUE
  result <- scores(comp)
  expect_equal(result$score, recordScores(comp))

  # Counting drug concepts uses drug_exposure and agrees with record scores.
  comp$drug_group <- "concept_id"
  comp$lookback_days <- 2
  result <- scores(comp)
  expect_equal(result$score, recordScores(comp))
  comp$drug_group <- "ingredient drug_era"

  comp$tmp_name <- omopgenerics::uniqueTableName()
  result <- getPolypharmacyEpisodes(
    cdm$person |> dplyr::filter(.data$person_id < 0), comp, scoreTable
  ) |>
    dplyr::collect()
  expect_equal(nrow(result), 0L)
  expect_setequal(
    names(result), c("person_id", "start_date", "end_date", "group_name", "group_hierarchy", "score")
  )

  # Intermediate tables are removed for both counting and scoring paths.
  for (overlap in c(FALSE, TRUE)) {
    comp$overlap <- overlap
    comp$score <- if (overlap) NULL else "value"
    comp$tmp_name <- omopgenerics::uniqueTableName()
    tables <- omopgenerics::listSourceTables(cdm)
    getPolypharmacyEpisodes(cdm$person, comp, scoreTable) |>
      dplyr::collect()
    expect_true(all(
      setdiff(omopgenerics::listSourceTables(cdm), tables) %in% comp$tmp_name
    ))
    omopgenerics::dropSourceTable(cdm, name = comp$tmp_name)
  }

  cdm$drug_era <- cdm$drug_era |> dplyr::filter(.data$person_id < 0)
  comp$score <- NULL
  result <- scores(comp)
  expect_equal(result$score, rep(0.5, nrow(days)))
})

test_that("distinct drug intervals are extended before collapsing", {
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
        observation_period_end_date = start + 9,
        period_type_concept_id = 0L
      ),
      drug_era = dplyr::tibble(
        drug_era_id = 1:4, person_id = 1L, drug_concept_id = c(1L, 1L, 1L, 2L),
        drug_era_start_date = start + c(1, 3, 7, 4),
        drug_era_end_date = start + c(1, 3, 7, 5),
        drug_exposure_count = 1L, gap_days = 0L
      )
    ),
    cdmName = "polypharmacy_intervals"
  ) |>
    copyCdm()
  on.exit(dropCreatedTables(cdm), add = TRUE)

  days <- dplyr::tibble(person_id = 1L, date = start + 0:9)
  comp <- list(drug_group = "ingredient drug_era", overlap = FALSE, score = "value")
  expected <- list(
    c(0, 1, 0, 1, 1, 1, 0, 1, 0, 0),
    c(0, 1, 1, 1, 2, 2, 1, 2, 1, 1),
    c(0, 1, 1, 1, 2, 2, 2, 2, 2, 2)
  )
  for (i in seq_along(expected)) {
    comp$lookback_days <- c(0, 2, Inf)[i]
    comp$tmp_name <- omopgenerics::uniqueTableName()
    result <- getPolypharmacyEpisodes(cdm$person, comp, NULL) |>
      dplyr::collect()
    result <- days |>
      dplyr::left_join(
        result,
        by = dplyr::join_by("person_id", x$date >= y$start_date, x$date <= y$end_date)
      ) |>
      dplyr::arrange(.data$date)
    expect_equal(result$score, expected[[i]])
  }
})
