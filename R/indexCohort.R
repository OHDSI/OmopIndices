
indexCohort <- function(cdm,
                        definition,
                        categories,
                        name,
                        conceptSet,
                        subsetCohort,
                        subsetCohortId,
                        call = parent.frame()) {
  # input check
  cdm <- omopgenerics::validateCdmArgument(cdm = cdm, call = call)
  omopgenerics::assertList(categories, named = TRUE, class = "numeric", call = call)
  name <- omopgenerics::validateNameArgument(name = name, cdm = cdm, call = call, validation = "warning")
  neededConcepts <- getNeededConcepts(definition)
  conceptSet <- validateConceptSet(conceptSet, neededConcepts, cdm, call = call)
  omopgenerics::assertCharacter(subsetCohort, null = TRUE, call = call)

  # get score table
  scoreTable <- getScoreTable(definition)

  # get individuals of interest
  pref <- omopgenerics::tmpPrefix()
  subsetName <- NULL
  if (!is.null(subsetCohort)) {
    subsetName <- omopgenerics::uniqueTableName(prefix = pref)
    subset <- cdm[[subsetCohort]] |>
      PatientProfiles::filterCohortId(cohortId = {{subsetCohortId}}) |>
      dplyr::distinct(.data$subject_id) |>
      dplyr::rename("person_id" = "subject_id") |>
      dplyr::compute(name = subsetName) |>
      addDbIndex("person_id", "index")
  } else {
    subset <- cdm$person |>
      dplyr::select("person_id")
  }

  # get components and formula from index definition
  components <- getComponents(definition)

  # instantiate components
  nm <- omopgenerics::uniqueTableName()
  toDrop <- purrr::map_chr(components, "tmp_name")
  components <- components |>
    purrr::map(\(comp) getComponentEpisodes(subset, comp, conceptSet, scoreTable)) |>
    purrr::reduce(dplyr::union_all) |>
    dplyr::compute(name = nm)
  omopgenerics::dropSourceTable(cdm = cdm, name = toDrop)

  # add missing end dates and ensure records are within observation
  nm2 <- omopgenerics::uniqueTableName()
  components <- components |>
    dplyr::inner_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id",
          "obs_start" = "observation_period_start_date",
          "obs_end" = "observation_period_end_date"
        ),
      by = "person_id"
    ) |>
    dplyr::filter(
      .data$start_date <= .data$obs_end,
      is.na(.data$end_date) | .data$end_date >= .data$obs_start
    ) |>
    dplyr::mutate(
      start_date = dplyr::if_else(
        .data$start_date <= .data$obs_start,
        .data$obs_start,
        .data$start_date
      ),
      end_date = dplyr::case_when(
        is.na(.data$end_date) ~ .data$obs_end,
        .data$obs_end <= .data$end_date ~ .data$obs_end,
        .default = .data$end_date
      )
    ) |>
    dplyr::filter(.data$start_date <= .data$end_date) |>
    dplyr::select(-"obs_start", -"obs_end") |>
    dplyr::compute(name = nm2)
  omopgenerics::dropSourceTable(cdm = cdm, name = nm)

  # Add baseline intervals when missing components should contribute 0 points.
  if (length(definition) == 1 &&
      identical(definition[[1]]$zero_if_missing, FALSE)) {
    nm3 <- nm2
  } else {
    nm3 <- omopgenerics::uniqueTableName()
    components <- subset |>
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
        group_name = !!pref,
        group_hierarchy = 0L,
        score = 0
      ) |>
      dplyr::select("person_id", "start_date", "end_date", "group_name", "group_hierarchy", "score") |>
      dplyr::union_all(components) |>
      dplyr::compute(name = nm3)
    omopgenerics::dropSourceTable(cdm = cdm, name = nm2)
  }
  if (!is.null(subsetName)) {
    omopgenerics::dropSourceTable(cdm = cdm, name = subsetName)
  }

  # prepare to add cohort_name
  nameStyle <- "score"
  q <- qCategories(categories) |>
    rlang::parse_exprs() |>
    rlang::set_names("cohort_name")

  # split episodes
  nm4 <- omopgenerics::uniqueTableName()
  nm5 <- omopgenerics::uniqueTableName()
  aggregate <- splitEpisodes(components, nm4) |>
    dplyr::inner_join(
      components,
      by = dplyr::join_by(
        "person_id",
        x$cohort_start_date <= y$end_date,
        y$start_date <= x$cohort_end_date
      )
    ) |>
    # solve groups
    dplyr::group_by(.data$person_id, .data$cohort_start_date, .data$cohort_end_date, .data$group_name) |>
    dplyr::filter(.data$group_hierarchy == min(.data$group_hierarchy, na.rm = TRUE)) |>
    dplyr::select(
      "person_id", "cohort_start_date", "cohort_end_date",
      "group_name", "group_hierarchy", "score"
    ) |>
    dplyr::distinct() |>
    # summarise score
    dplyr::group_by(.data$person_id, .data$cohort_start_date, .data$cohort_end_date) |>
    dplyr::summarise(score = sum(.data$score, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(!!!q) |>
    dplyr::filter(!is.na(.data$cohort_name)) |>
    dplyr::compute(name = nm5)
  omopgenerics::dropSourceTable(cdm = cdm, name = c(nm3, nm4))

  # collapse into episodes (the code can be improved as we know that each next date has a gap = 1)
  nm6 <- omopgenerics::uniqueTableName()
  collapsed <- collapseRecords1(aggregate, nm6)
  omopgenerics::dropSourceTable(cdm = cdm, name = nm5)

  # create settings
  set <- dplyr::tibble(
    cohort_definition_id = as.integer(seq_along(categories)),
    cohort_name = names(categories)
  )
  q <- set |>
    purrr::pmap_chr(\(cohort_definition_id, cohort_name) {
      paste0(".data$cohort_name == '", cohort_name, "' ~ ", cohort_definition_id, "L")
    }) |>
    paste(collapse = ",") |>
    (\(x) paste0("dplyr::case_when(", x, ")"))() |>
    rlang::parse_exprs() |>
    rlang::set_names("cohort_definition_id")
  cdm[[name]] <- collapsed |>
    dplyr::mutate(!!!q) |>
    dplyr::select(
      "cohort_definition_id", "subject_id" = "person_id",
      "cohort_start_date", "cohort_end_date"
    ) |>
    dplyr::compute(name = name) |>
    omopgenerics::newCohortTable(
      cohortSetRef = set,
      cohortAttritionRef = NULL,
      cohortCodelistRef = NULL # TODO add codelists??
    )

  omopgenerics::dropSourceTable(cdm = cdm, name = nm6)

  return(cdm[[name]])
}

# get the records for each of the index components
getComponentEpisodes <- function(subset, comp, conceptSet, scoreTable) {
  if (comp$type == "concept") {
    getConceptEpisodes(subset, comp, conceptSet, scoreTable)
  } else if (comp$type == "concept_with_requirements") {
    getConceptWithRequirementEpisodes(subset, comp, conceptSet, scoreTable)
  } else if (comp$type == "measurement") {
    getMeasurementEpisodes(subset, comp, conceptSet, scoreTable)
  } else if (comp$type == "age_group") {
    getAgeGroupEpisodes(subset, comp, scoreTable)
  } else if (comp$type == "polypharmacy") {
    getPolypharmacyEpisodes(subset, comp, scoreTable)
  } else if (comp$type == "baseline") {
    getBaselineEpisodes(subset, comp, scoreTable)
  }
}
splitEpisodes <- function(episodes, nm) {
  # split at every episode start and the day after every episode end
  episodes |>
    dplyr::select("person_id", "cohort_start_date" = "start_date") |>
    dplyr::union_all(
      episodes |>
        dplyr::select("person_id", "cohort_start_date" = "end_date") |>
        dplyr::mutate(cohort_start_date = as.Date(clock::add_days(.data$cohort_start_date, 1L)))
    ) |>
    dplyr::distinct() |>
    dplyr::group_by(.data$person_id) |>
    dplyr::arrange(.data$cohort_start_date) |>
    dplyr::mutate(
      cohort_end_date = as.Date(clock::add_days(dplyr::lead(.data$cohort_start_date), -1L))
    ) |>
    dplyr::filter(!is.na(.data$cohort_end_date)) |>
    dplyr::select("person_id", "cohort_start_date", "cohort_end_date") |>
    dplyr::compute(name = nm)
}
collapseRecords1 <- function(x, nm) {
  x |>
    OmopConstructor::collapseRecords(
      startDate = "cohort_start_date", endDate = "cohort_end_date",
      by = c("person_id", "cohort_name"), gap = 1L, name = nm
    )
}
