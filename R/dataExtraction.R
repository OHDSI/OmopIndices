
# extraction utilities ----
addDbIndex <- function(table, column, type) {
  srcType <- omopgenerics::sourceType(table)
  if (srcType == "postgresql") {
    cdm <- omopgenerics::cdmReference(table)
    con <- attr(cdm, "dbcon")
    schema <- attr(cdm, "write_schema")
    name <- omopgenerics::tableName(table)
    if (length(schema) > 1) {
      prefix <- schema["prefix"]
      schema <- schema["schema"]
    } else {
      prefix <- ""
    }

    tbl <- paste0(schema, ".", prefix, name)
    cols <- paste0(column, collapse = ",")

    if (type == "index") {
      query <- paste0("CREATE INDEX ON ", tbl, " (", cols, ");")
    } else if (type == "unique") {
      query <- paste0("CREATE UNIQUE INDEX ON ", tbl, " (", cols, ");")
    } else if (type == "primary") {
      query <- paste0("ALTER TABLE ", tbl, " ADD PRIMARY KEY (", cols, ");")
    }
    suppressMessages(DBI::dbExecute(con, query))

    query <- paste0("ANALYZE ", tbl)
    suppressMessages(DBI::dbExecute(con, query))
  }
  return(table)
}
domainsData <- dplyr::tribble(
  ~"domain_id",    ~"table",               ~"concept",                ~"source",                         ~"start",                     ~"end",
  "drug",          "drug_exposure",        "drug_concept_id",         "drug_source_concept_id",         "drug_exposure_start_date",   "drug_exposure_end_date",
  "condition",     "condition_occurrence", "condition_concept_id",    "condition_source_concept_id",    "condition_start_date",       "condition_end_date",
  "procedure",     "procedure_occurrence", "procedure_concept_id",    "procedure_source_concept_id",    "procedure_date",             "procedure_date",
  "observation",   "observation",          "observation_concept_id",  "observation_source_concept_id",  "observation_date",           "observation_date",
  "measurement",   "measurement",          "measurement_concept_id",  "measurement_source_concept_id",  "measurement_date",           "measurement_date",
  "visit",         "visit_occurrence",     "visit_concept_id",        "visit_source_concept_id",        "visit_start_date",           "visit_end_date",
  "device",        "device_exposure",      "device_concept_id",       "device_source_concept_id",       "device_exposure_start_date", "device_exposure_end_date",
  "visit_detail",  "visit_detail",         "visit_detail_concept_id", "visit_detail_source_concept_id", "visit_detail_start_date",    "visit_detail_end_date",
  "drug_era",      "drug_era",             "drug_concept_id",         NA,                               "drug_era_start_date",        "drug_era_end_date",
  "condition_era", "condition_era",        "condition_concept_id",    NA,                               "condition_era_start_date",   "condition_era_end_date"
)
# concepts ----
getConceptDomains <- function(cdm, concepts, conceptSet, scoreTable, measurement) {
  # insert concepts in the database
  conceptSet <- conceptSet[concepts] |>
    dplyr::as_tibble() |>
    dplyr::rename("concept_set" = "codelist_name")
  if (!is.null(scoreTable)) {
    conceptSet <- conceptSet |>
      dplyr::inner_join(scoreTable, by = "concept_set")
  }
  conceptSet <- conceptSet |>
    dplyr::select(!"concept_set")
  nm <- omopgenerics::uniqueTableName()
  cdm <- omopgenerics::insertTable(cdm = cdm, name = nm, table = conceptSet)

  # get domains
  nm2 <- omopgenerics::uniqueTableName()
  cdm[[nm2]] <- cdm[[nm]] |>
    dplyr::left_join(
      cdm$concept |>
        dplyr::select("concept_id", "domain_id"),
      by = "concept_id"
    ) |>
    dplyr::compute(name = nm2) |>
    addDbIndex("concept_id", "index")
  omopgenerics::dropSourceTable(cdm = cdm, name = nm)

  # concepts with not supported domain
  notSupported <- cdm[[nm2]] |>
    dplyr::filter(
      is.na(.data$domain_id) |
        !tolower(.data$domain_id) %in% !!domainsData$domain_id
    ) |>
    omopgenerics::numberRecords()
  if (notSupported > 0) {
    cli::cli_inform(c("!" = "{notSupported} concept{?s} ignored as they are not present in `concept` table or they have unsupported domains."))
  }

  # get domains
  domains <- cdm[[nm2]] |>
    dplyr::distinct(.data$domain_id) |>
    dplyr::pull() |>
    tolower() |>
    intersect(domainsData$domain_id)
  if (measurement) {
    domains <- intersect(domains, c("measurement", "observation"))
  }

  return(list(cdm = cdm, name = nm2, domains = domains))
}
getConceptRecords <- function(index,
                              comp,
                              conceptSet,
                              scoreTable,
                              inObservation = TRUE,
                              eventDate = FALSE,
                              measurement = FALSE) {
  cdm <- omopgenerics::cdmReference(table = index)

  # parameters
  tmpName <- comp$tmp_name
  lookbackDays <- comp$lookback_days
  concepts <- comp$concept_set

  conceptData <- getConceptDomains(cdm, concepts, conceptSet, scoreTable, measurement)
  cdm <- conceptData$cdm
  nm2 <- conceptData$name
  domains <- conceptData$domains

  if (length(domains) == 0) {
    x <- emptyRecords(cdm = cdm, eventDate = eventDate, measurement = measurement)
  } else {
    x <- domains |>
      purrr::map(\(dom) {
        table <- domainsData$table[domainsData$domain_id == dom]
        concept <- domainsData$concept[domainsData$domain_id == dom]
        date <- domainsData$start[domainsData$domain_id == dom]
        endDate <- domainsData$end[domainsData$domain_id == dom]
        res <- cdm[[table]] |>
          dplyr::inner_join(
            cdm[[nm2]],
            by = rlang::set_names("concept_id", concept)
          ) |>
          dplyr::inner_join(index, by = "person_id")
        if (inObservation) {
          res <- res |>
            dplyr::filter(
              .data$obs_start <= dplyr::coalesce(.data[[endDate]], .data[[date]]),
              .data[[date]] <= .data$obs_end
            )
        }
        if (is.infinite(lookbackDays)) {
          res <- res |>
            dplyr::filter(.data[[date]] <= .data$index_date)
        } else {
          res <- res |>
            dplyr::filter(
              .data[[date]] <= .data$index_date &
                clock::date_count_between(
                  start = .data[[date]],
                  end = .data$index_date,
                  precision = "day"
                ) <= !!lookbackDays
            )
        }
        if (measurement) {
          res <- res |>
            dplyr::filter(
              (!is.na(.data$value_as_concept_id) & .data$value_as_concept_id != 0) |
                !is.na(.data$value_as_number) |
                !is.na(.data$value_source_value)
            )
        }
        res |>
          dplyr::select(dplyr::any_of(c(
            "person_id", "index_date", "group_name", "group_hierarchy", "score",
            if (eventDate || measurement) c("event_date" = date),
            if (measurement) c(
              "value_as_concept_id", "value_as_number", "value_source_value", "unit_concept_id"
            )
          )))
      }) |>
      purrr::reduce(dplyr::union_all)
  }
  if (!eventDate && !measurement) {
    x <- x |>
      dplyr::distinct()
  }
  x <- x |>
    dplyr::compute(name = tmpName)
  omopgenerics::dropSourceTable(cdm = cdm, name = nm2)
  return(x)
}
getConceptEpisodes <- function(subset,
                               comp,
                               conceptSet,
                               scoreTable,
                               measurement = FALSE,
                               eventDate = FALSE) {
  cdm <- omopgenerics::cdmReference(table = subset)

  # parameters
  tmpName <- comp$tmp_name
  lookbackDays <- comp$lookback_days
  concepts <- comp$concept_set

  conceptData <- getConceptDomains(cdm, concepts, conceptSet, scoreTable, measurement)
  cdm <- conceptData$cdm
  nm2 <- conceptData$name
  domains <- conceptData$domains

  if (length(domains) == 0) {
    x <- emptyEpisodes(cdm = cdm, measurement = measurement)
    if (eventDate) {
      x <- x |>
        dplyr::mutate(event_date = as.Date(NA_character_))
    }
  } else {
    x <- domains |>
      purrr::map(\(dom) {
        table <- domainsData$table[domainsData$domain_id == dom]
        concept <- domainsData$concept[domainsData$domain_id == dom]
        date <- domainsData$start[domainsData$domain_id == dom]
        endDate <- domainsData$end[domainsData$domain_id == dom]
        res <- cdm[[table]] |>
          dplyr::inner_join(
            cdm[[nm2]],
            by = rlang::set_names("concept_id", concept)
          ) |>
          dplyr::inner_join(subset, by = "person_id")
        if (measurement) {
          res <- res |>
            dplyr::filter(
              (!is.na(.data$value_as_concept_id) & .data$value_as_concept_id != 0) |
                !is.na(.data$value_as_number) |
                !is.na(.data$value_source_value)
            )
        } else {
          res <- res |>
            dplyr::inner_join(
              cdm$observation_period |>
                dplyr::select(
                  "person_id", "obs_start" = "observation_period_start_date",
                  "obs_end" = "observation_period_end_date"
                ),
              by = "person_id"
            ) |>
            dplyr::filter(
              .data$obs_start <= dplyr::coalesce(.data[[endDate]], .data[[date]]),
              .data[[date]] <= .data$obs_end
            )
        }
        if (is.infinite(lookbackDays)) {
          res <- res |>
            dplyr::mutate(end_date = as.Date(NA_character_))
        } else {
          res <- res |>
            dplyr::mutate(end_date = as.Date(clock::add_days(
              .data[[date]], n = !!as.integer(lookbackDays)
            )))
        }
        if (!measurement) {
          res <- res |>
            dplyr::mutate(
              start_date = dplyr::if_else(
                .data[[date]] < .data$obs_start, .data$obs_start, .data[[date]]
              ),
              end_date = dplyr::case_when(
                is.na(.data$end_date) | .data$end_date > .data$obs_end ~ .data$obs_end,
                .default = .data$end_date
              )
            ) |>
            dplyr::filter(.data$start_date <= .data$end_date)
        }
        res |>
          dplyr::select(dplyr::any_of(c(
            "person_id", "group_name", "group_hierarchy", "score",
            if (measurement) c("start_date" = date) else "start_date", "end_date",
            if (eventDate) c("event_date" = date),
            if (measurement) "value_as_concept_id",
            if (measurement) "value_as_number",
            if (measurement) "value_source_value",
            if (measurement) "unit_concept_id"
          )))
      }) |>
      purrr::reduce(dplyr::union_all)
  }
  x <- x |>
    dplyr::compute(name = tmpName)
  omopgenerics::dropSourceTable(cdm = cdm, name = nm2)
  return(x)
}
# concepts with requirements ----
getConceptWithRequirementRecords <- function(index, comp, conceptSet, scoreTable, inObservation) {
  # prepare names
  cdm <- omopgenerics::cdmReference(table = index)
  tmpName <- comp$tmp_name
  nm <- omopgenerics::uniqueTableName()
  comp$tmp_name <- nm

  # extract records
  x <- getConceptRecords(
    index, comp, conceptSet, scoreTable, inObservation,
    eventDate = TRUE
  )
  on.exit(omopgenerics::dropSourceTable(cdm = cdm, name = nm), add = TRUE)

  # filter age
  ageRange <- comp$require_age
  x <- x |>
    PatientProfiles::addAgeQuery(indexDate = "event_date") |>
    filterWindow("age", ageRange) |>
    dplyr::select(-"event_date", -"age") |>
    dplyr::compute(name = tmpName)

  return(x)
}
getConceptWithRequirementEpisodes <- function(subset, comp, conceptSet, scoreTable) {
  # prepare names
  cdm <- omopgenerics::cdmReference(table = subset)
  tmpName <- comp$tmp_name
  nm <- omopgenerics::uniqueTableName()
  comp$tmp_name <- nm

  # extract records
  x <- getConceptEpisodes(subset, comp, conceptSet, scoreTable, eventDate = TRUE)

  # filter age
  ageRange <- comp$require_age
  x <- x |>
    PatientProfiles::addAgeQuery(indexDate = "event_date") |>
    filterWindow("age", ageRange) |>
    dplyr::select(-"age", -"event_date") |>
    dplyr::compute(name = tmpName)

  omopgenerics::dropSourceTable(cdm = cdm, name = nm)

  return(x)
}
# measurements ----
getMeasurementRecords <- function(index, comp, conceptSet, scoreTable, inObservation) {
  # prepare names
  cdm <- omopgenerics::cdmReference(table = index)
  tmpName <- comp$tmp_name
  nm <- omopgenerics::uniqueTableName()
  comp$tmp_name <- nm

  # extract measurements
  x <- getConceptRecords(
    index, comp, conceptSet, NULL, inObservation,
    measurement = TRUE
  )
  if (!is.null(comp$unit_concept_id)) {
    x <- x |>
      dplyr::filter(.data$unit_concept_id %in% !!conceptSet[[comp$unit_concept_id]])
  }

  if (identical(comp$score, "value")) {
    x <- x |>
      dplyr::filter(!is.na(.data$value_as_number))
    x <- x |>
      dplyr::group_by(.data$person_id, .data$index_date) |>
      dplyr::filter(.data$event_date == max(.data$event_date, na.rm = TRUE))
    if (identical(comp$tie, "min")) {
      x <- x |>
        dplyr::summarise(
          score = min(.data$value_as_number, na.rm = TRUE),
          .groups = "drop"
        )
    } else {
      x <- x |>
        dplyr::summarise(
          score = max(.data$value_as_number, na.rm = TRUE),
          .groups = "drop"
        )
    }
    x <- x |>
      # using tmpName as group_name as it should be unique
      dplyr::mutate(group_name = !!tmpName, group_hierarchy = 1L) |>
      dplyr::compute(name = tmpName)
    omopgenerics::dropSourceTable(cdm = cdm, name = nm)
    return(x)
  }

  q <- getMeasurementQuery(comp$values, conceptSet)
  x <- x |>
    filterMeasurementUnits(comp$values, conceptSet)
  if (is.null(comp$number_repetitions)) {
    # Select the latest record with an accepted unit before assigning a band.
    x <- x |>
      dplyr::group_by(.data$person_id, .data$index_date) |>
      dplyr::filter(.data$event_date == max(.data$event_date, na.rm = TRUE)) |>
      dplyr::ungroup() |>
      dplyr::mutate(!!!q)
  } else {
    # Count qualifying dates for each band, not repeated records on one day.
    x <- x |>
      dplyr::mutate(!!!q) |>
      dplyr::filter(!is.na(.data$concept_set)) |>
      dplyr::group_by(.data$person_id, .data$index_date, .data$concept_set) |>
      dplyr::summarise(count = dplyr::n_distinct(.data$event_date), .groups = "drop") |>
      dplyr::filter(.data$count >= !!comp$number_repetitions)
  }

  # join with scores
  nm2 <- omopgenerics::uniqueTableName()
  scoreTable <- scoreTable |>
    dplyr::filter(.data$concept_set %in% !!purrr::map_chr(comp$values, "label"))
  cdm <- omopgenerics::insertTable(cdm = cdm, name = nm2, table = scoreTable)
  cdm[[nm2]] <- addDbIndex(cdm[[nm2]], "concept_set", "index")
  x <- x |>
    dplyr::inner_join(cdm[[nm2]], by = "concept_set") |>
    dplyr::select("person_id", "index_date", "group_name", "group_hierarchy", "score") |>
    dplyr::distinct() |>
    dplyr::compute(name = tmpName)

  omopgenerics::dropSourceTable(cdm = cdm, name = c(nm, nm2))

  return(x)
}
getMeasurementEpisodes <- function(subset, comp, conceptSet, scoreTable) {
  # prepare names
  cdm <- omopgenerics::cdmReference(table = subset)
  tmpName <- comp$tmp_name
  nm <- omopgenerics::uniqueTableName()
  comp$tmp_name <- nm

  # extract measurements
  x <- getConceptEpisodes(subset, comp, conceptSet, scoreTable = NULL, measurement = TRUE)
  if (!is.null(comp$unit_concept_id)) {
    x <- x |>
      dplyr::filter(.data$unit_concept_id %in% !!conceptSet[[comp$unit_concept_id]])
  }

  if (identical(comp$score, "value")) {
    x <- x |>
      dplyr::filter(!is.na(.data$value_as_number))
  } else {
    x <- x |>
      filterMeasurementUnits(comp$values, conceptSet)
  }

  # Measurements only contribute within the observation period containing them.
  nm2 <- omopgenerics::uniqueTableName()
  x <- x |>
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id", "obs_start" = "observation_period_start_date",
          "obs_end" = "observation_period_end_date"
        ),
      by = "person_id"
    ) |>
    dplyr::filter(.data$obs_start <= .data$start_date, .data$start_date <= .data$obs_end) |>
    dplyr::mutate(end_date = dplyr::case_when(
      is.na(.data$end_date) | .data$obs_end <= .data$end_date ~ .data$obs_end,
      .default = .data$end_date
    )) |>
    dplyr::compute(name = nm2)
  omopgenerics::dropSourceTable(cdm = cdm, name = nm)

  if (!is.null(comp$number_repetitions) && !identical(comp$score, "value")) {
    # Each qualifying day starts an interval lasting until the oldest of the
    # required distinct dates leaves the lookback window.
    q <- getMeasurementQuery(comp$values, conceptSet)
    x <- x |>
      dplyr::mutate(!!!q) |>
      dplyr::filter(!is.na(.data$concept_set)) |>
      dplyr::distinct(
        .data$person_id, .data$obs_start, .data$obs_end,
        .data$start_date, .data$end_date, .data$concept_set
      ) |>
      dplyr::group_by(.data$person_id, .data$obs_start, .data$obs_end, .data$concept_set) |>
      dplyr::arrange(.data$start_date) |>
      dplyr::mutate(first_date = dplyr::lag(.data$start_date, n = !!(comp$number_repetitions - 1L))) |>
      dplyr::ungroup() |>
      dplyr::filter(!is.na(.data$first_date))
    if (!is.infinite(comp$lookback_days)) {
      x <- x |>
        dplyr::mutate(
          first_end = as.Date(clock::add_days(.data$first_date, n = !!as.integer(comp$lookback_days))),
          end_date = dplyr::if_else(.data$first_end < .data$end_date, .data$first_end, .data$end_date)
        ) |>
        dplyr::filter(.data$start_date <= .data$end_date)
    }
    nm3 <- omopgenerics::uniqueTableName()
    scoreTable <- scoreTable |>
      dplyr::filter(.data$concept_set %in% !!purrr::map_chr(comp$values, "label"))
    cdm <- omopgenerics::insertTable(cdm = cdm, name = nm3, table = scoreTable)
    x <- x |>
      dplyr::inner_join(cdm[[nm3]], by = "concept_set") |>
      dplyr::select("person_id", "start_date", "end_date", "group_name", "group_hierarchy", "score") |>
      dplyr::compute(name = tmpName)
    omopgenerics::dropSourceTable(cdm = cdm, name = c(nm2, nm3))
    return(x)
  }

  # A later measurement replaces the previous one, including an unmatched value.
  nm3 <- omopgenerics::uniqueTableName()
  dates <- x |>
    dplyr::distinct(.data$person_id, .data$obs_start, .data$obs_end, .data$start_date) |>
    dplyr::group_by(.data$person_id, .data$obs_start, .data$obs_end) |>
    dplyr::arrange(.data$start_date) |>
    dplyr::mutate(next_date = dplyr::lead(.data$start_date)) |>
    dplyr::ungroup() |>
    dplyr::compute(name = nm3)
  x <- x |>
    dplyr::inner_join(dates, by = c("person_id", "obs_start", "obs_end", "start_date")) |>
    dplyr::mutate(end_date = dplyr::case_when(
      is.na(.data$next_date) ~ .data$end_date,
      is.na(.data$end_date) | .data$next_date <= .data$end_date ~
        as.Date(clock::add_days(.data$next_date, -1L)),
      .default = .data$end_date
    )) |>
    dplyr::select(-"next_date", -"obs_start", -"obs_end")

  if (identical(comp$score, "value")) {
    x <- x |>
      dplyr::group_by(.data$person_id, .data$start_date, .data$end_date)
    if (identical(comp$tie, "min")) {
      x <- x |>
        dplyr::summarise(score = min(.data$value_as_number, na.rm = TRUE), .groups = "drop")
    } else {
      x <- x |>
        dplyr::summarise(score = max(.data$value_as_number, na.rm = TRUE), .groups = "drop")
    }
    x <- x |>
      dplyr::mutate(group_name = !!tmpName, group_hierarchy = 1L) |>
      dplyr::compute(name = tmpName)
    omopgenerics::dropSourceTable(cdm = cdm, name = c(nm2, nm3))
    return(x)
  }

  # filter to values of interest
  q <- getMeasurementQuery(comp$values, conceptSet)
  x <- x |>
    dplyr::mutate(!!!q) |>
    dplyr::select(!c("value_as_number", "value_as_concept_id", "unit_concept_id"))

  # join with scores
  nm4 <- omopgenerics::uniqueTableName()
  scoreTable <- scoreTable |>
    dplyr::filter(.data$concept_set %in% !!purrr::map_chr(comp$values, "label"))
  cdm <- omopgenerics::insertTable(cdm = cdm, name = nm4, table = scoreTable)
  x <- x |>
    dplyr::inner_join(cdm[[nm4]], by = "concept_set") |>
    dplyr::select(
      "person_id", "start_date", "end_date", "group_name", "group_hierarchy", "score"
    ) |>
    dplyr::compute(name = tmpName)

  omopgenerics::dropSourceTable(cdm = cdm, name = c(nm2, nm3, nm4))

  return(x)
}
filterMeasurementUnits <- function(x, values, conceptSet) {
  units <- purrr::map(values, "unit_concept_id")
  if (all(!purrr::map_lgl(units, is.null))) {
    unitIds <- unlist(conceptSet[unlist(units)], use.names = FALSE)
    x <- x |>
      dplyr::filter(.data$unit_concept_id %in% !!unitIds)
  }
  return(x)
}
getMeasurementQuery <- function(values, conceptSet) {
  q <- values |>
    purrr::map(\(vals) {
      range <- vals$value_as_number
      concept <- vals$value_as_concept_id
      string <- vals$value_source_value
      unit <- vals$unit_concept_id
      label <- vals$label
      if (!is.null(range)) {
        if (is.infinite(range[1])) {
          if (is.infinite(range[2])) {
            q1 <- "!is.na(.data$value_as_number)"
          } else {
            q1 <- paste0(".data$value_as_number <= ", range[2])
          }
        } else {
          if (is.infinite(range[2])) {
            q1 <- paste0(range[1], " <= .data$value_as_number")
          } else {
            q1 <- paste0(
              range[1],
              " <= .data$value_as_number & .data$value_as_number <= ",
              range[2]
            )
          }
        }
      } else {
        q1 <- NULL
      }
      if (!is.null(concept)) {
        q2 <- paste0(".data$value_as_concept_id %in% !!conceptSet[['", concept, "']]")
      } else {
        q2 <- NULL
      }
      if (!is.null(string)) {
        q4 <- paste0(".data$value_source_value == !!", deparse(string))
      } else {
        q4 <- NULL
      }
      if (!is.null(unit)) {
        q3 <- paste0(".data$unit_concept_id %in% !!conceptSet[['", unit, "']]")
      } else {
        q3 <- NULL
      }
      if (is.null(q1) && is.null(q2) && is.null(q4)) {
        q <- "FALSE"
      } else {
        q <- paste0(c(q1, q2, q3, q4), collapse = " & ")
      }
      paste0(q, " ~ '", label, "'")
    }) |>
    paste0(collapse = ", ")
  q <- paste0(
    "dplyr::case_when(",
    q,
    ", .default = NA_character_)"
  ) |>
    rlang::parse_exprs() |>
    purrr::map(\(x) rlang::inject(rlang::expr(!!x))) |>
    rlang::set_names("concept_set")
  return(q)
}
# age groups ----
getAgeGroupRecords <- function(index, comp, scoreTable) {
  cdm <- omopgenerics::cdmReference(table = index)

  # construct ageGroup list
  ageGroup <- purrr::map(comp$values, "age_range")
  names(ageGroup) <- purrr::map_chr(comp$values, "label")

  # prepare score table
  nm <- omopgenerics::uniqueTableName()
  scoreTable <- scoreTable |>
    dplyr::filter(.data$concept_set %in% !!names(ageGroup))
  cdm <- omopgenerics::insertTable(cdm = cdm, name = nm, table = scoreTable)

  # name to compute
  tmpName <- comp$tmp_name

  # add components
  x <- index |>
    PatientProfiles::addDemographicsQuery(
      indexDate = "index_date",
      age = FALSE,
      ageGroup = ageGroup,
      sex = FALSE,
      priorObservation = FALSE,
      futureObservation = FALSE
    ) |>
    dplyr::rename("concept_set" = "age_group") |>
    dplyr::inner_join(cdm[[nm]], by = "concept_set") |>
    dplyr::select(
      "person_id", "index_date", "group_name", "group_hierarchy", "score"
    ) |>
    dplyr::compute(name = tmpName)

  omopgenerics::dropSourceTable(cdm = cdm, name = nm)

  return(x)
}
getAgeGroupEpisodes <- function(subset, comp, scoreTable) {
  cdm <- omopgenerics::cdmReference(table = subset)

  # construct age groups
  ageGroup <- purrr::map(comp$values, "age_range")
  names(ageGroup) <- purrr::map_chr(comp$values, "label")
  ageGroup <- ageGroup |>
    purrr::map(\(ag) suppressWarnings(as.integer(ag)))

  # add observation periods
  subset <- subset |>
    dplyr::inner_join(
      cdm$person |>
        dplyr::filter(!is.na(.data$year_of_birth)) |>
        dplyr::select("person_id"),
      by = "person_id"
    ) |>
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id",
          "observation_period_start_date",
          "observation_period_end_date"
        ),
      by = "person_id"
    )

  # get dates of interest
  birthdays <- ageGroup |>
    purrr::map(\(ag) {ag + c(0L, 1L)}) |>
    unlist(use.names = FALSE) |>
    unique() |>
    purrr::keep(\(x) !is.na(x))
  nm <- NULL
  for (bd in birthdays) {
    nm2 <- omopgenerics::uniqueTableName()
    subset <- subset |>
      PatientProfiles::addBirthday(
        birthday = bd,
        birthdayName = sprintf("bd_%i", bd),
        name = nm2
      )
    if (!is.null(nm)) {
      omopgenerics::dropSourceTable(cdm = cdm, name = nm)
    }
    nm <- nm2
  }

  # filter to contribution of interest
  ageGroupRecords <- ageGroup |>
    purrr::imap(\(ag, nm) {
      if (is.na(ag[1])) {
        q <- ".data$observation_period_start_date"
      } else {
        q <- sprintf(
          "dplyr::if_else(
            .data$observation_period_start_date < .data$bd_%i,
            .data$bd_%i,
            .data$observation_period_start_date
          )", ag[1], ag[1]
        )
      }
      if (is.na(ag[2])) {
        q <- c(q, ".data$observation_period_end_date")
      } else {
        q <- c(q, sprintf(
          "dplyr::if_else(
            .data$observation_period_end_date > as.Date(clock::add_days(.data$bd_%i, -1L)),
            as.Date(clock::add_days(.data$bd_%i, -1L)),
            .data$observation_period_end_date
          )", ag[2] + 1, ag[2] + 1
        ))
      }
      q <- c(q, deparse(nm)) |>
        rlang::parse_exprs() |>
        rlang::set_names(c("start_date", "end_date", "concept_set"))

      subset |>
        dplyr::mutate(!!!q) |>
        dplyr::filter(.data$start_date <= .data$end_date) |>
        dplyr::select("person_id", "start_date", "end_date", "concept_set")
    }) |>
    purrr::reduce(dplyr::union_all)

  # add scores
  nm2 <- omopgenerics::uniqueTableName()
  scoreTable <- scoreTable |>
    dplyr::filter(.data$concept_set %in% !!names(ageGroup))
  cdm <- omopgenerics::insertTable(cdm = cdm, name = nm2, table = scoreTable)
  ageGroupRecords <- ageGroupRecords |>
    dplyr::inner_join(cdm[[nm2]], by = "concept_set") |>
    dplyr::select("person_id", "start_date", "end_date", "group_name", "group_hierarchy", "score") |>
    dplyr::compute(name = comp$tmp_name)
  omopgenerics::dropSourceTable(cdm = cdm, name = c(nm, nm2))

  return(ageGroupRecords)
}
# polypharmacy ----
getPolypharmacyRecords <- function(index, comp, scoreTable, inObservation) {
  cdm <- omopgenerics::cdmReference(table = index)
  lookbackDays <- comp$lookback_days
  drugGroup <- comp$drug_group
  table <- if (identical(drugGroup, "ingredient drug_era")) "drug_era" else "drug_exposure"
  join <- validateGroup(drugGroup, cdm)
  pref <- omopgenerics::tmpPrefix()

  if (omopgenerics::isTableEmpty(cdm[[table]])) {
    cli::cli_warn(c("!" = "{.pkg {table}} table is empty."))
  }

  records <- cdm[[table]]
  if (!is.character(join)) {
    records <- records |>
      dplyr::inner_join(join, by = "drug_concept_id")
  }
  records <- records |>
    dplyr::select(
      "person_id",
      "start_date" = omopgenerics::omopColumns(table = table, field = "start_date"),
      "end_date" = omopgenerics::omopColumns(table = table, field = "end_date"),
      "drug" = if (is.character(join)) "drug_concept_id" else "group"
    ) |>
    dplyr::mutate(end_date = dplyr::coalesce(.data$end_date, .data$start_date))

  records <- index |>
    dplyr::inner_join(records, by = "person_id") |>
    dplyr::filter(.data$start_date <= .data$index_date)
  if (inObservation) {
    records <- records |>
      dplyr::filter(
        .data$obs_start <= .data$end_date,
        .data$start_date <= .data$obs_end
      )
  }
  if (is.finite(lookbackDays)) {
    records <- records |>
      dplyr::filter(
        clock::date_count_between(
          start = .data$end_date, end = .data$index_date, precision = "day"
        ) <= !!lookbackDays
      ) |>
      dplyr::mutate(start_date = dplyr::if_else(
        clock::date_count_between(
          start = .data$start_date, end = .data$index_date, precision = "day"
        ) > !!lookbackDays,
        as.Date(clock::add_days(.data$index_date, !!as.integer(-lookbackDays))),
        .data$start_date
      ))
  }
  records <- records |>
    dplyr::mutate(end_date = dplyr::if_else(
      .data$end_date > .data$index_date, .data$index_date, .data$end_date
    )) |>
    dplyr::select("person_id", "index_date", "drug", "start_date", "end_date") |>
    dplyr::compute(name = omopgenerics::uniqueTableName(prefix = pref))

  if (omopgenerics::isTableEmpty(records)) {
    counts <- records |>
      dplyr::distinct(.data$person_id, .data$index_date) |>
      dplyr::mutate(count = 0L)
  } else if (comp$overlap) {
    # Collapse overlapping records for the same drug before counting concurrent drugs.
    records <- records |>
      OmopConstructor::collapseRecords(
        startDate = "start_date", endDate = "end_date",
        by = c("person_id", "index_date", "drug"),
        name = omopgenerics::uniqueTableName(prefix = pref)
      )
    counts <- records |>
      dplyr::select("person_id", "index_date", "date" = "start_date") |>
      dplyr::mutate(flag = 1L) |>
      dplyr::union_all(
        records |>
          dplyr::mutate(date = as.Date(clock::add_days(.data$end_date, 1L))) |>
          dplyr::select("person_id", "index_date", "date") |>
          dplyr::mutate(flag = -1L)
      ) |>
      dplyr::group_by(.data$person_id, .data$index_date, .data$date) |>
      dplyr::summarise(flag = sum(.data$flag), .groups = "drop_last") |>
      dplyr::arrange(.data$date) |>
      dplyr::mutate(flag = cumsum(.data$flag)) |>
      dplyr::summarise(count = max(.data$flag), .groups = "drop")
  } else {
    counts <- records |>
      dplyr::group_by(.data$person_id, .data$index_date) |>
      dplyr::summarise(count = dplyr::n_distinct(.data$drug), .groups = "drop")
  }
  counts <- index |>
    dplyr::select("person_id", "index_date") |>
    dplyr::left_join(counts, by = c("person_id", "index_date")) |>
    dplyr::mutate(count = dplyr::coalesce(.data$count, 0L))

  if (identical(comp$score, "value")) {
    x <- counts |>
      dplyr::mutate(
        group_name = !!comp$tmp_name,
        group_hierarchy = 1L, score = as.numeric(.data$count)
      ) |>
      dplyr::select("person_id", "index_date", "group_name", "group_hierarchy", "score")
  } else {
    categories <- purrr::map(comp$values, "drug_range") |>
      rlang::set_names(purrr::map_chr(comp$values, "label"))
    nameStyle <- "count"
    q <- qCategories(categories) |>
      rlang::set_names("concept_set") |>
      rlang::parse_exprs()
    nm <- omopgenerics::uniqueTableName(prefix = pref)
    cdm <- omopgenerics::insertTable(
      cdm = cdm, name = nm,
      table = scoreTable |> dplyr::filter(.data$concept_set %in% !!names(categories))
    )
    x <- counts |>
      dplyr::mutate(!!!q) |>
      dplyr::inner_join(cdm[[nm]], by = "concept_set") |>
      dplyr::select("person_id", "index_date", "group_name", "group_hierarchy", "score")
  }
  x <- x |> dplyr::compute(name = comp$tmp_name)
  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(pref))
  return(x)
}
getPolypharmacyEpisodes <- function(subset, comp, scoreTable) {
  cdm <- omopgenerics::cdmReference(table = subset)
  pref <- omopgenerics::tmpPrefix()

  table <- if (identical(comp$drug_group, "ingredient drug_era")) {
    "drug_era"
  } else {
    "drug_exposure"
  }
  join <- validateGroup(comp$drug_group, cdm)
  observationName <- omopgenerics::uniqueTableName(prefix = pref)
  observation <- subset |>
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id", "observation_period_id",
          "obs_start" = "observation_period_start_date",
          "obs_end" = "observation_period_end_date"
        ),
      by = "person_id"
    ) |>
    dplyr::compute(name = observationName)

  # Only drug records intersecting the observation period are eligible.
  records <- cdm[[table]]
  if (!is.character(join)) {
    records <- records |>
      dplyr::inner_join(join, by = "drug_concept_id")
  }
  recordsName <- omopgenerics::uniqueTableName(prefix = pref)
  records <- records |>
    dplyr::select(
      "person_id",
      "episode_start" = omopgenerics::omopColumns(table = table, field = "start_date"),
      "episode_end" = omopgenerics::omopColumns(table = table, field = "end_date"),
      "drug" = if (is.character(join)) "drug_concept_id" else "group"
    ) |>
    dplyr::mutate(episode_end = dplyr::coalesce(.data$episode_end, .data$episode_start)) |>
    dplyr::inner_join(observation, by = "person_id") |>
    dplyr::filter(.data$episode_start <= .data$obs_end, .data$episode_end >= .data$obs_start) |>
    dplyr::select("person_id", "observation_period_id", "drug", "episode_start", "episode_end") |>
    dplyr::compute(name = recordsName)

  if (omopgenerics::isTableEmpty(records)) {
    omopgenerics::dropSourceTable(cdm = cdm, name = recordsName)
    recordsName <- NULL
    counts <- observation |>
      dplyr::transmute(
        person_id = .data$person_id, start_date = .data$obs_start,
        end_date = .data$obs_end, count = 0L
      )
  } else {
    by <- c("person_id", "observation_period_id")
    # Expand concurrent counts or distinct drug intervals over the lookback.
    if (comp$overlap) {
      collapsedName <- omopgenerics::uniqueTableName(prefix = pref)
      records <- records |>
        OmopConstructor::collapseRecords(
          startDate = "episode_start", endDate = "episode_end",
          by = c(by, "drug"), name = collapsedName
        )
      omopgenerics::dropSourceTable(cdm = cdm, name = recordsName)
      recordsName <- collapsedName
      records <- polypharmacyCountIntervals(records, by = by)
    }
    if (is.infinite(comp$lookback_days)) {
      records <- records |>
        dplyr::inner_join(
          observation |> dplyr::select(dplyr::all_of(by), "obs_end"),
          by = by
        ) |>
        dplyr::mutate(episode_end = .data$obs_end) |>
        dplyr::select(-"obs_end")
    } else if (comp$lookback_days > 0) {
      records <- records |>
        dplyr::mutate(episode_end = as.Date(clock::add_days(
          .data$episode_end, !!as.integer(comp$lookback_days)
        )))
    }
    if (!comp$overlap) {
      expandedName <- omopgenerics::uniqueTableName(prefix = pref)
      records <- records |>
        OmopConstructor::collapseRecords(
          startDate = "episode_start", endDate = "episode_end",
          by = c(by, "drug"), name = expandedName
        )
      omopgenerics::dropSourceTable(cdm = cdm, name = recordsName)
      recordsName <- expandedName
      records <- polypharmacyCountIntervals(records, by = by)
    }

    clippedName <- omopgenerics::uniqueTableName(prefix = pref)
    records <- records |>
      dplyr::inner_join(observation, by = by) |>
      dplyr::mutate(
        episode_start = dplyr::if_else(
          .data$episode_start < .data$obs_start, .data$obs_start, .data$episode_start
        ),
        episode_end = dplyr::if_else(
          .data$episode_end > .data$obs_end, .data$obs_end, .data$episode_end
        )
      ) |>
      dplyr::filter(.data$episode_start <= .data$episode_end) |>
      dplyr::select(dplyr::all_of(by), "episode_start", "episode_end", "num_counts") |>
      dplyr::compute(name = clippedName)
    omopgenerics::dropSourceTable(cdm = cdm, name = recordsName)
    recordsName <- clippedName

    # Split observation periods at count changes, including zero-count days.
    boundaries <- observation |>
      dplyr::select(dplyr::all_of(by), "event_date" = "obs_start") |>
      dplyr::union_all(
        observation |>
          dplyr::mutate(event_date = as.Date(clock::add_days(.data$obs_end, 1L))) |>
          dplyr::select(dplyr::all_of(by), "event_date")
      ) |>
      dplyr::union_all(
        records |> dplyr::select(dplyr::all_of(by), "event_date" = "episode_start")
      ) |>
      dplyr::union_all(
        records |>
          dplyr::mutate(event_date = as.Date(clock::add_days(.data$episode_end, 1L))) |>
          dplyr::select(dplyr::all_of(by), "event_date")
      ) |>
      dplyr::distinct() |>
      dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
      dplyr::arrange(.data$event_date) |>
      dplyr::mutate(end_date = as.Date(clock::add_days(
        dplyr::lead(.data$event_date), -1L
      ))) |>
      dplyr::filter(!is.na(.data$end_date)) |>
      dplyr::ungroup()

    counts <- boundaries |>
      dplyr::left_join(
        records,
        by = dplyr::join_by(
          "person_id", "observation_period_id",
          x$event_date >= y$episode_start, x$event_date <= y$episode_end
        )
      ) |>
      dplyr::group_by(
        .data$person_id, .data$observation_period_id, .data$event_date, .data$end_date
      ) |>
      dplyr::summarise(count = max(dplyr::coalesce(.data$num_counts, 0L)), .groups = "drop") |>
      dplyr::select("person_id", "start_date" = "event_date", "end_date", "count")
  }

  countsName <- omopgenerics::uniqueTableName(prefix = pref)
  counts <- counts |>
    dplyr::compute(name = countsName)
  omopgenerics::dropSourceTable(cdm = cdm, name = c(observationName, recordsName))

  nm <- NULL
  if (identical(comp$score, "value")) {
    x <- counts |>
      dplyr::mutate(
        group_name = !!comp$tmp_name, group_hierarchy = 1L, score = as.numeric(.data$count)
      )
  } else {
    categories <- purrr::map(comp$values, "drug_range") |>
      rlang::set_names(purrr::map_chr(comp$values, "label"))
    nameStyle <- "count"
    q <- qCategories(categories) |>
      rlang::set_names("concept_set") |>
      rlang::parse_exprs()
    nm <- omopgenerics::uniqueTableName(prefix = pref)
    cdm <- omopgenerics::insertTable(
      cdm = cdm, name = nm,
      table = scoreTable |> dplyr::filter(.data$concept_set %in% !!names(categories))
    )
    x <- counts |>
      dplyr::mutate(!!!q) |>
      dplyr::inner_join(cdm[[nm]], by = "concept_set")
  }
  x <- x |>
    dplyr::select("person_id", "start_date", "end_date", "group_name", "group_hierarchy", "score") |>
    dplyr::compute(name = comp$tmp_name)
  omopgenerics::dropSourceTable(cdm = cdm, name = c(countsName, nm))
  return(x)
}
polypharmacyCountIntervals <- function(records, by = "person_id") {
  records |>
    dplyr::select(dplyr::all_of(by), "event_date" = "episode_start") |>
    dplyr::mutate(delta = 1L) |>
    dplyr::union_all(
      records |>
        dplyr::mutate(event_date = as.Date(clock::add_days(.data$episode_end, 1L))) |>
        dplyr::select(dplyr::all_of(by), "event_date") |>
        dplyr::mutate(delta = -1L)
    ) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by)), .data$event_date) |>
    dplyr::summarise(delta = sum(.data$delta, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::arrange(.data$event_date) |>
    dplyr::mutate(
      num_counts = cumsum(.data$delta),
      episode_start = .data$event_date,
      episode_end = as.Date(clock::add_days(dplyr::lead(.data$event_date), -1L))
    ) |>
    dplyr::filter(
      !is.na(.data$episode_end),
      .data$episode_start <= .data$episode_end,
      .data$num_counts > 0L
    ) |>
    dplyr::select(dplyr::all_of(by), "episode_start", "episode_end", "num_counts") |>
    dplyr::ungroup()
}
# baseline ----
getBaselineRecords <- function(index, comp, scoreTable) {
  score <- scoreTable |>
    dplyr::filter(.data$concept_set == comp$label)
  index |>
    dplyr::mutate(
      group_name = !!score$group_name,
      group_hierarchy = !!score$group_hierarchy,
      score = !!score$score
    ) |>
    dplyr::select("person_id", "index_date", "group_name", "group_hierarchy", "score") |>
    dplyr::compute(name = comp$tmp_name)
}
getBaselineEpisodes <- function(subset, comp, scoreTable) {
  cdm <- omopgenerics::cdmReference(subset)
  score <- scoreTable |>
    dplyr::filter(.data$concept_set == comp$label)
  subset |>
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id",
          "start_date" = "observation_period_start_date",
          "end_date" = "observation_period_end_date"
        ),
      by = "person_id"
    ) |>
    dplyr::mutate(
      group_name = !!score$group_name,
      group_hierarchy = !!score$group_hierarchy,
      score = !!score$score
    ) |>
    dplyr::compute(name = comp$tmp_name)
}
# emptyRecords ----
emptyRecords <- function(cdm, eventDate = FALSE, measurement = FALSE) {
  x <- cdm$person |>
    dplyr::select("person_id") |>
    dplyr::filter(.data$person_id < 0 & .data$person_id > 0) |>
    dplyr::mutate(index_date = as.Date(NA_character_))
  if (eventDate) {
    x <- x |>
      dplyr::mutate(event_date = as.Date(NA_character_))
  }
  if (measurement) {
    x <- x |>
      dplyr::mutate(
        event_date = as.Date(NA_character_),
        value_as_concept_id = NA_integer_,
        value_as_number = NA_real_,
        value_source_value = NA_character_,
        unit_concept_id = NA_integer_
      )
  } else {
    x <- x |>
      dplyr::mutate(
        group_name = NA_character_,
        group_hierarchy = 0L,
        score = 0
      )
  }
  return(x)
}
emptyEpisodes <- function(cdm, measurement = FALSE) {
  x <- cdm$person |>
    dplyr::select("person_id") |>
    dplyr::filter(.data$person_id < 0 & .data$person_id > 0) |>
    dplyr::mutate(
      start_date = as.Date(NA_character_),
      end_date = as.Date(NA_character_)
    )
  if (measurement) {
    x <- x |>
      dplyr::mutate(
        value_as_concept_id = NA_integer_,
        value_as_number = NA_real_,
        value_source_value = NA_character_,
        unit_concept_id = NA_integer_
      )
  } else {
    x <- x |>
      dplyr::mutate(
        group_name = NA_character_,
        group_hierarchy = 0L,
        score = 0
      )
  }
  return(x)
}
