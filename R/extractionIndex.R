
# extraction utilities ----
addDbIndex <- function(table, column, index = TRUE, key = TRUE) {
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
      prefix <- NULL
    }

    ALTER TABLE concept_scores
    ADD PRIMARY KEY (concept_set);

    existingIndex <- DBI::dbGetQuery(
      conn = con,
      paste0("SELECT * FROM pg_indexes WHERE schemaname = '", schema, "' AND tablename = '",
                                                 paste0(prefix, name), "';"))
    if (nrow(existingIndex) > 0) {
      cli::cli_inform("Index already existing so no new index added.")
      return(invisible(NULL))
    }
    else {
      cli::cli_inform("Adding indexes to table")
    }
    cols <- paste0(cols, collapse = ",")
    if (isFALSE(unique)) {
      query <- paste0("CREATE INDEX ON ", paste0(schema,
                                                 ".", prefix, name), " (", cols, ");")
    }
    else {
      query <- paste0("CREATE UNIQUE INDEX ON ", paste0(schema,
                                                        ".", prefix, name), " (", cols, ");")
    }
    suppressMessages(DBI::dbExecute(con, query))
    cli::cli_inform("Update statistics")
    query <- paste0("ANALYZE ", paste0(schema, ".", prefix,
                                       name))
    suppressMessages(DBI::dbExecute(con, query))
  }
  return(invisible(NULL))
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
subsetTable <- function(individuals, concepts, values) {
  # get cdm
  cdm <- omopgenerics:cdmReference(table = individuals)

  # get domains
  cdm[[nm]] <- cdm[[nm]] |>
    dplyr::inner_join(
      cdm$concept |>
        dplyr::select("concept_id", "domain_id"),
      by = "concept_id"
    ) |>
    dplyr::compute(name = nm)

  # concepts with not supported domain
  notSupported <- cdm[[nm]] |>
    dplyr::filter(
      is.na(.data$domain_id) |
        !.data$domain_id %in% !!domainsData$domain_id
    ) |>
    omopgenerics::numberRecords()
  if (notSupported > 0) {
    cli::cli_inform(c("!" = "{notSupported} concept{?s} ignored as they are not present in `concept` table or they have unsupported domains."))
  }

  # get domains
  domains <- cdm[[nm]] |>
    dplyr::distinct(.data$domain_id) |>
    dplyr::pull() |>
    intersect(domainsData$domain_id)

  if (length(domains) == 0) {
    if (values) {
      x <- cdm$person |>
        dplyr::select("person_id") |>
        dplyr::filter(.data$person_id < 0 & .data$person_id > 0) |>
        dplyr::mutate(
          concept_set = NA_character_,
          group_id = 0L,
          group_hierarchy = 0L,
          lookback = 0L,
          event_date = as.Date(NA_character_),
        )
    } else {

    }
  } else {

  }
}
# concepts ----
# concepts with requirements ----
# measurements ----
# age groups ----
# polypharmacy ----
