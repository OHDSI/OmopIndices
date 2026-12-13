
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
                !is.na(.data$value_as_number)
            )
        }
        res |>
          dplyr::select(dplyr::any_of(c(
            "person_id", "index_date", "group_name", "group_hierarchy", "score",
            if (eventDate || measurement) c("event_date" = date),
            if (measurement) c("value_as_concept_id", "value_as_number", "unit_concept_id")
          )))
      }) |>
      purrr::reduce(dplyr::union_all)
    if (measurement) {
      x <- x |>
        dplyr::group_by(.data$person_id, .data$index_date) |>
        dplyr::filter(.data$event_date == max(.data$event_date, na.rm = TRUE)) |>
        dplyr::ungroup()
      if (!eventDate) {
        x <- x |>
          dplyr::select(-"event_date")
      }
    }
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
                               measurement = FALSE) {
  cdm <- omopgenerics::cdmReference(table = index)

  # parameters
  tmpName <- comp$tmp_name
  lookbackDays <- comp$lookback_days
  concepts <- comp$concept_set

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

  if (length(domains) == 0) {
    x <- emptyEpisodes(cdm = cdm, measurement = measurement)
  } else {
    x <- domains |>
      purrr::map(\(dom) {
        table <- domainsData$table[domainsData$domain_id == dom]
        concept <- domainsData$concept[domainsData$domain_id == dom]
        date <- domainsData$start[domainsData$domain_id == dom]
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
                !is.na(.data$value_as_number)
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
        res |>
          dplyr::select(dplyr::any_of(c(
            "person_id", "group_name", "group_hierarchy", "score",
            "start_date" = date, "end_date",
            if (measurement) "value_as_concept_id",
            if (measurement) "value_as_number"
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
  x <- getConceptEpisodes(subset, comp, conceptSet, scoreTable)

  # filter age
  ageRange <- comp$require_age
  x <- x |>
    PatientProfiles::addAgeQuery(indexDate = "start_date") |>
    filterWindow("age", ageRange) |>
    dplyr::select(-"age") |>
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

  if (identical(comp$score, "value")) {
    x <- x |>
      dplyr::group_by(.data$person_id, .data$index_date)
    if (identical(comp$tie, "min")) {
      x <- x |>
        dplyr::filter(dplyr::min_rank(.data$value_as_number) == 1L)
    } else {
      x <- x |>
        dplyr::filter(dplyr::min_rank(dplyr::desc(.data$value_as_number)) == 1L)
    }
    x <- x |>
      dplyr::ungroup() |>
      dplyr::select("person_id", "index_date", "score" = "value_as_number") |>
      dplyr::distinct() |>
      dplyr::mutate(group_name = !!tmpName, group_hierarchy = 1L) |>
      dplyr::compute(name = tmpName)
    omopgenerics::dropSourceTable(cdm = cdm, name = nm)
    return(x)
  }

  # filter to values of interest
  q <- comp$values |>
    purrr::map(\(vals) {
      range <- vals$value_as_number
      concept <- vals$value_as_concept_id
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
        ids <- unlist(conceptSet[concept], use.names = FALSE)
        q2 <- if (length(ids) == 0) {
          "FALSE"
        } else {
          paste0(".data$value_as_concept_id %in% c(", paste(ids, collapse = ", "), ")")
        }
      } else {
        q2 <- NULL
      }
      if (is.null(q1)) {
        if (is.null(q2)) {
          q <- "FALSE"
        } else {
          q <- q2
        }
      } else {
        if (is.null(q2)) {
          q <- q1
        } else {
          q <- paste0(q1, " & ", q2)
        }
      }
      if (!is.null(unit)) {
        ids <- unlist(conceptSet[unit], use.names = FALSE)
        q <- if (length(ids) == 0) {
          "FALSE"
        } else {
          paste0("(", q, ") & .data$unit_concept_id %in% c(",
                 paste(ids, collapse = ", "), ")")
        }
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
    rlang::set_names("concept_set")
  x <- x |>
    dplyr::mutate(!!!q) |>
    dplyr::select(!c("value_as_number", "value_as_concept_id", "unit_concept_id"))

  # join with scores
  nm2 <- omopgenerics::uniqueTableName()
  scoreTable <- scoreTable |>
    dplyr::filter(.data$concept_set %in% !!purrr::map_chr(comp$values, "label")) |>
    dplyr::mutate(measurement_priority = match(
      .data$concept_set, purrr::map_chr(comp$values, "label")
    ))
  tie <- comp$tie %||% "max"
  if (!identical(tie, "max") && !identical(tie, "min")) {
    scoreTable <- scoreTable |>
      dplyr::mutate(tie_priority = match(.data$concept_set, unlist(tie)))
  }
  cdm <- omopgenerics::insertTable(cdm = cdm, name = nm2, table = scoreTable)
  x <- x |>
    dplyr::inner_join(cdm[[nm2]], by = "concept_set", na_matches = "never")
  x <- x |>
    dplyr::group_by(.data$person_id, .data$index_date)
  if (identical(tie, "max")) {
    x <- x |>
      dplyr::filter(dplyr::min_rank(dplyr::desc(.data$score)) == 1L)
  } else if (identical(tie, "min")) {
    x <- x |>
      dplyr::filter(dplyr::min_rank(.data$score) == 1L)
  } else {
    x <- x |>
      dplyr::filter(dplyr::min_rank(.data$tie_priority) == 1L)
  }
  x <- x |>
    dplyr::filter(dplyr::min_rank(.data$measurement_priority) == 1L) |>
    dplyr::ungroup() |>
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

  # filter to values of interest
  q <- comp$values |>
    purrr::map(\(vals) {
      range <- vals$value_as_number
      concept <- vals$value_as_concept_id
      label <- vals$label
      if (!is.null(range)) {
        if (is.infinite(range[1])) {
          if (is.infinite(range[2])) {
            q1 <- "TRUE"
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
      if (is.null(q1)) {
        if (is.null(q2)) {
          q <- "FALSE"
        } else {
          q <- q2
        }
      } else {
        if (is.null(q2)) {
          q <- q1
        } else {
          q <- paste0(q1, " & ", q2)
        }
      }
      paste0(q, " ~ '", label, "'")
    }) |>
    paste0(collapse = ", ")
  q <- paste0(
    "dplyr::case_when(",
    q,
    ", .default = 'no_matching')"
  ) |>
    rlang::parse_exprs() |>
    rlang::set_names("concept_set")
  x <- x |>
    dplyr::mutate(!!!q) |>
    dplyr::select(!c("value_as_number", "value_as_concept_id"))

  # join with scores
  nm2 <- omopgenerics::uniqueTableName()
  scoreTable <- scoreTable |>
    dplyr::filter(.data$concept_set %in% !!purrr::map_chr(comp$values, "label"))
  cdm <- omopgenerics::insertTable(cdm = cdm, name = nm2, table = scoreTable)
  x <- x |>
    dplyr::inner_join(cdm[[nm2]], by = "concept_set") |>
    dplyr::select(!"concept_set") |>
    dplyr::compute(name = tmpName)

  omopgenerics::dropSourceTable(cdm = cdm, name = c(nm, nm2))

  return(x)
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

  # parameters
  ageGroup <- comp$ageGroup

  # internal prefix
  ip <- omopgenerics::tmpPrefix()

  # add observation periods
  subset <- subset |>
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id",
          "observation_period_start_date",
          "observation_period_end_date"
        ),
      by = "person_id"
    ) |>
    dplyr::compute(name = omopgenerics::uniqueTableName(prefix = ip))

  # get dates of interest
  ageGroup <- ageGroup |>
    purrr::map(\(ag) suppressWarnings(as.integer(ag)))
  birthdays <- ageGroup |>
    purrr::map(\(ag) {ag + c(0L, 1L)}) |>
    unlist(use.names = FALSE) |>
    unique() |>
    purrr::keep(\(x) !is.na(x))
  for (bd in birthdays) {
    index <- index |>
      PatientProfiles::addBirthday(
        birthday = bd,
        birthdayName = sprintf("bd_%i", bd),
        name = omopgenerics::uniqueTableName(prefix = ip)
      )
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
      q <- c(q, paste0('"', nm, '"')) |>
        rlang::parse_exprs() |>
        rlang::set_names(c("episode_start", "episode_end", "cohort_name"))

      subset |>
        dplyr::mutate(!!!q) |>
        dplyr::filter(.data$episode_start <= .data$episode_end) |>
        dplyr::select("person_id", "episode_start", "episode_end", "cohort_name") |>
        dplyr::compute(name = omopgenerics::uniqueTableName(prefix = ip))
    }) |>
    purrr::reduce(dplyr::union_all) |>
    dplyr::compute(name = omopgenerics::uniqueTableName(prefix = pref))

  # drop created tables
  omopgenerics::dropSourceTable(cdm = cdm, name = dplyr::starts_with(ip))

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

}
polypharmacyEpisodes <- function(cdm, comp, subset, pref) {
  # parameters
  group <- comp$group
  categories <- comp$categories
  overlap <- comp$overlap
  window <- comp$window
  windowStart <- as.integer(window[1])
  windowEnd <- as.integer(window[2])

  table <- if (identical(group, "ingredient drug_era")) "drug_era" else "drug_exposure"
  join <- validateGroup(group, cdm)

  # check table is empty
  if (omopgenerics::isTableEmpty(cdm[[table]])) {
    cli::cli_warn(c("!" = "{.pkg {table}} table is empty."))
    return(NULL)
  }

  # subset to people of interest
  records <- cdm[[table]] |>
    dplyr::inner_join(subset, by = "person_id")

  # join by groups
  if (!is.character(join)) {
    records <- records |>
      dplyr::inner_join(join, by = "drug_concept_id")
  }

  records <- records |>
    dplyr::select(
      "person_id",
      "episode_start" = omopgenerics::omopColumns(table = table, field = "start_date"),
      "episode_end" = omopgenerics::omopColumns(table = table, field = "end_date"),
      "group" = ifelse(is.character(join), "drug_concept_id", "group")
    )

  # collapse by group
  nm1 <- omopgenerics::uniqueTableName()
  records <- records |>
    OmopConstructor::collapseRecords(
      startDate = "episode_start",
      endDate = "episode_end",
      by = c("person_id", "group"),
      name = nm1
    )

  concurrentName <- NULL
  if (!overlap) {
    # count distinct groups that intersect with window
    if (windowEnd != 0L) {
      records <- records |>
        dplyr::mutate(
          episode_start = as.Date(clock::add_days(.data$episode_start, !!(-windowEnd)))
        )
    }
    if (windowStart != 0L) {
      records <- records |>
        dplyr::mutate(
          episode_end = as.Date(clock::add_days(.data$episode_end, !!(-windowStart)))
        )
    }
    if (windowStart != 0L || windowEnd != 0L) {
      expandedName <- omopgenerics::uniqueTableName()
      records <- records |>
        OmopConstructor::collapseRecords(
          startDate = "episode_start",
          endDate = "episode_end",
          by = c("person_id", "group"),
          name = expandedName
        )
      omopgenerics::dropSourceTable(cdm = cdm, name = nm1)
      nm1 <- expandedName
    }
    records <- polypharmacyCountIntervals(records)
  } else {
    concurrentName <- omopgenerics::uniqueTableName()
    concurrent <- polypharmacyCountIntervals(records)
    if (windowEnd != 0L) {
      concurrent <- concurrent |>
        dplyr::mutate(
          episode_start = as.Date(clock::add_days(.data$episode_start, !!(-windowEnd)))
        )
    }
    if (windowStart != 0L) {
      concurrent <- concurrent |>
        dplyr::mutate(
          episode_end = as.Date(clock::add_days(.data$episode_end, !!(-windowStart)))
        )
    }
    concurrent <- concurrent |>
      dplyr::compute(name = concurrentName)

    boundaries <- concurrent |>
      dplyr::select("person_id", "event_date" = "episode_start") |>
      dplyr::union_all(
        concurrent |>
          dplyr::mutate(event_date = as.Date(clock::add_days(.data$episode_end, 1L))) |>
          dplyr::select("person_id", "event_date")
      ) |>
      dplyr::distinct()

    records <- boundaries |>
      dplyr::left_join(
        concurrent,
        by = dplyr::join_by(
          "person_id",
          x$event_date >= y$episode_start,
          x$event_date <= y$episode_end
        )
      ) |>
      dplyr::group_by(.data$person_id, .data$event_date) |>
      dplyr::summarise(
        num_counts = max(dplyr::coalesce(.data$num_counts, 0L), na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::group_by(.data$person_id) |>
      dplyr::arrange(.data$event_date) |>
      dplyr::mutate(
        episode_start = .data$event_date,
        episode_end = as.Date(clock::add_days(dplyr::lead(.data$event_date), -1L))
      ) |>
      dplyr::filter(
        !is.na(.data$episode_end),
        .data$episode_start <= .data$episode_end,
        .data$num_counts > 0L
      ) |>
      dplyr::ungroup()
  }

  # calculate categories from the count at each index date
  nameStyle <- "num_counts"
  q <- qCategories(categories) |>
    rlang::set_names("cohort_name") |>
    rlang::parse_exprs()
  records <- records |>
    dplyr::mutate(!!!q)

  records <- records |>
    # Rolling windows can extend beyond observation; retain only observed days.
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::select("person_id", "observation_period_start_date", "observation_period_end_date"),
      by = dplyr::join_by(
        "person_id",
        x$episode_start <= y$observation_period_end_date,
        x$episode_end >= y$observation_period_start_date
      )
    ) |>
    dplyr::mutate(
      episode_start = dplyr::if_else(
        .data$episode_start < .data$observation_period_start_date,
        .data$observation_period_start_date, .data$episode_start
      ),
      episode_end = dplyr::if_else(
        .data$episode_end > .data$observation_period_end_date,
        .data$observation_period_end_date, .data$episode_end
      )
    ) |>
    dplyr::select("person_id", "episode_start", "episode_end", "cohort_name")

  nm2 <- omopgenerics::uniqueTableName()
  records <- records |>
    dplyr::compute(name = nm2)
  if (!is.null(concurrentName)) {
    omopgenerics::dropSourceTable(cdm = cdm, name = concurrentName)
  }
  omopgenerics::dropSourceTable(cdm = cdm, name = nm1)

  # collapse by categories
  records <- records |>
    OmopConstructor::collapseRecords(
      startDate = "episode_start",
      endDate = "episode_end",
      by = c("person_id", "cohort_name"),
      gap = 1L,
      name = omopgenerics::uniqueTableName(prefix = pref)
    )

  omopgenerics::dropSourceTable(cdm = cdm, name = nm2)

  return(records)
}
polypharmacyCountIntervals <- function(records) {
  records |>
    dplyr::select("person_id", "event_date" = "episode_start") |>
    dplyr::mutate(delta = 1L) |>
    dplyr::union_all(
      records |>
        dplyr::mutate(event_date = as.Date(clock::add_days(.data$episode_end, 1L))) |>
        dplyr::select("person_id", "event_date") |>
        dplyr::mutate(delta = -1L)
    ) |>
    dplyr::group_by(.data$person_id, .data$event_date) |>
    dplyr::summarise(delta = sum(.data$delta, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(.data$person_id) |>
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
    dplyr::select("person_id", "episode_start", "episode_end", "num_counts") |>
    dplyr::ungroup()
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
        value_as_concept_id = NA_integer_,
        value_as_number = NA_real_,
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
      index_date = as.Date(NA_character_),
      start_date = as.Date(NA_character_),
      end_date = as.Date(NA_character_)
    )
  if (measurement) {
    x <- x |>
      dplyr::mutate(
        value_as_concept_id = NA_integer_,
        value_as_number = NA_real_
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
