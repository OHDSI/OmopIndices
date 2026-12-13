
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

  # get points and cohort components
  points <- getPointsMatrix(definition)
  cohortComponents <- getCohortComponents(definition)

  # get individuals of interest
  pref <- omopgenerics::tmpPrefix()
  if (!is.null(subsetCohort)) {
    subset <- cdm[[subsetCohort]] |>
      PatientProfiles::filterCohortId(cohortId = {{subsetCohortId}}) |>
      dplyr::distinct(.data$subject_id) |>
      dplyr::rename("person_id" = "subject_id") |>
      dplyr::compute(name = omopgenerics::uniqueTableName(prefix = pref)) |>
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
    purrr::map(\(comp) getComponentEpisodes(index, comp, conceptSet, scoreTable)) |>
    purrr::reduce(dplyr::union_all) |>
    dplyr::compute(name = nm)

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
    dplyr::mutate(
      start_date = dplyr::if_else(
        .data$start_date <= .data$obs_start,
        .data$start_date,
        .data$obs_start
      ),
      end_date = dplyr::case_when(
        is.na(.data$end_date) ~ .data$obs_end,
        .data$obs_end <= .data$end_date ~ .data$obs_end,
        .default = .data$end_date
      )
    ) |>
    dplyr::filter(.data$start_date <= .data$end_date) |>
    dplyr::compute(name = nm2)
  omopgenerics::dropSourceTable(cdm = cdm, name = nm)

  # baseline intervals ensure people without component events receive 0 points
  nm3 <- omopgenerics::uniqueTableName()
  baselineTable <- omopgenerics::uniqueTableName()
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
      group_id = "group_0",
      group_hierarchy = 0L,
      score = 0
    ) |>
    dplyr::select("person_id", "start_date", "end_date", "group_id", "group_hierarchy", "score") |>
    dplyr::union_all(components) |>
    dplyr::compute(name = nm3)
  omopgenerics::dropSourceTable(cdm = cdm, name = nm2)

  # prepare to add cohort_name
  nameStyle <- "score"
  q <- qCategories(categories) |>
    rlang::parse_exprs() |>
    rlang::set_names("cohort_name")

  # split episodes
  nm4 <- omopgenerics::uniqueTableName()
  nm5 <- omopgenerics::uniqueTableName()
  aggregate <- splitEpisodes(episodes, nm4) |>
    dplyr::inner_join(
      episodes |>
        dplyr::select("person_id", "start_date", "end_date", "points"),
      by = dplyr::join_by(
        "person_id",
        x$cohort_start_date <= y$episode_end,
        y$episode_start <= x$cohort_end_date
      )
    ) |>
    # solve groups
    dplyr::group_by(.data$person_id, .data$cohort_start_date, .data$cohort_end_date, .data$group_id) |>
    dplyr::filter(.data$group_heirarchy == min(.data$group_heirarchy, na.rm = TRUE)) |>
    dplyr::distinct() |>
    # summarise score
    dplyr::group_by(.data$person_id, .data$cohort_start_date, .data$cohort_end_date) |>
    dplyr::summarise(score = sum(.data$score, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(!!!q) |>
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
  }
}
splitEpisodes <- function(episodes, nm) {
  # split at every episode start and the day after every episode end
  episodes |>
    dplyr::select("person_id", "cohort_start_date" = "episode_start") |>
    dplyr::union_all(
      episodes |>
        dplyr::select("person_id", "cohort_start_date" = "episode_end") |>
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
    dplyr::group_by(.data$person_id, .data$cohort_name) |>
    dplyr::arrange(.data$cohort_start_date) |>
    dplyr::mutate(
      era_id = dplyr::if_else(
        clock::date_count_between(
          start = .data$cohort_start_date,
          end = dplyr::lead(.data$cohort_end_date)
        ) == 1,
        0,
        1
      ),
      era_id = cumsum(.data$era_id)
    ) |>
    dplyr::group_by(.data$person_id, .data$cohort_name, .data$era_id) |>
    dplyr::summarise(
      cohort_start_date = max(.data$cohort_start_date, na.rm = TRUE),
      cohort_end_date = max(.data$cohort_end_date, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::select(!"era_id") |>
    dplyr::compute(name = nm)
}
