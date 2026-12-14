
addIndex <- function(x,
                     definition,
                     indexDate,
                     conceptSet,
                     categories,
                     nameStyle,
                     inObservation = TRUE,
                     name,
                     call = parent.frame()) {
  # input validation
  x <- validateX(x, call = call)
  cdm <- omopgenerics::cdmReference(x)
  indexDate <- omopgenerics::validateColumn(indexDate, x, "date", call = call)
  neededConcepts <- getNeededConcepts(definition)
  conceptSet <- validateConceptSet(conceptSet, neededConcepts, cdm, call = call)
  nameStyle <- validateNameStyle(nameStyle, x, call = call)
  outputColumns <- nameStyle
  if (!is.null(categories)) {
    outputColumns <- c(outputColumns, paste0(nameStyle, "_categories"))
  }
  x <- omopgenerics::validateNewColumn(x, outputColumns, call = call)
  name <- validateName(name, call = call)
  omopgenerics::assertList(categories, named = TRUE, class = "numeric", null = TRUE, call = call)
  omopgenerics::assertLogical(inObservation, length = 1, call = call)

  # get components and formula from index definition
  components <- getComponents(definition)

  id <- omopgenerics::getPersonIdentifier(x)

  # distinct entries
  nm <- omopgenerics::uniqueTableName()
  index <- x |>
    dplyr::select(dplyr::all_of(c("person_id" = id, "index_date" = indexDate))) |>
    dplyr::filter(!is.na(.data$person_id), !is.na(.data$index_date)) |>
    dplyr::distinct() |>
    dplyr::left_join(
      cdm$observation_period |>
        dplyr::select(
          "person_id",
          "obs_start" = "observation_period_start_date",
          "obs_end" = "observation_period_end_date"
        ),
      by = dplyr::join_by(
        "person_id",
        x$index_date >= y$obs_start,
        x$index_date <= y$obs_end
      )
    ) |>
    dplyr::compute(name = nm) |>
    addDbIndex("person_id", "index")

  # get score table
  scoreTable <- getScoreTable(definition)

  # instantiate components
  nm2 <- omopgenerics::uniqueTableName()
  toDrop <- purrr::map_chr(components, "tmp_name")
  components <- components |>
    purrr::map(\(comp) getComponentRecords(index, comp, conceptSet, scoreTable, inObservation)) |>
    purrr::reduce(dplyr::union_all) |>
    dplyr::compute(name = nm2)

  # drop intermediate tables
  cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = toDrop)

  # remove duplicates and resolve hierarchy
  components <- components |>
    dplyr::group_by(.data$person_id, .data$index_date, .data$group_name) |>
    dplyr::filter(.data$group_hierarchy == min(.data$group_hierarchy, na.rm = TRUE)) |>
    dplyr::distinct()

  # calculate score per person
  if (length(definition) == 1 &&
      definition[[1]]$type == "measurement" &&
      identical(definition[[1]]$score, "value")) {
    qc <- "dplyr::if_else(is.na(.data$obs_start), NA_real_, .data[[nameStyle]])"
  } else {
    qc <- "dplyr::if_else(is.na(.data$obs_start), NA_real_, dplyr::coalesce(.data[[nameStyle]], 0))"
  }
  qc <- qc |>
    rlang::set_names(nameStyle) |>
    rlang::parse_exprs()
  # apply categories
  if (!is.null(categories)) {
    qcc <- qCategories(categories) |>
      rlang::set_names(paste0(nameStyle, "_categories")) |>
      rlang::parse_exprs()
    qc <- c(qc, qcc)
  }
  nm3 <- omopgenerics::uniqueTableName()
  index <- index |>
    dplyr::left_join(
      components |>
        dplyr::group_by(.data$person_id, .data$index_date) |>
        dplyr::summarise(!!nameStyle := sum(.data$score, na.rm = TRUE), .groups = "drop"),
      by = c("person_id", "index_date")
    ) |>
    dplyr::mutate(!!!qc) |>
    dplyr::compute(name = nm3)

  # drop components table
  omopgenerics::dropSourceTable(cdm = cdm, name = c(nm, nm2))

  # left join back to original table
  x <- x |>
    dplyr::left_join(
      index |>
        dplyr::select(-"obs_start", -"obs_end") |>
        dplyr::rename(!!id := "person_id", !!indexDate := "index_date"),
      by = c(id, indexDate)
    ) |>
    dplyr::compute(name = name)

  # drop index table
  omopgenerics::dropSourceTable(cdm = cdm, name = nm3)

  return(x)
}

# get grouped components
getComponents <- function(definition) {
  # groups of concept_set
  componentsConcepts <- definition |>
    purrr::keep(\(x) x$type == "concept") |>
    (\(x) split(x, purrr::map_dbl(x, "lookback_days")))() |>
    purrr::map(\(x) {
      list(
        type = "concept",
        concept_set = unique(purrr::map_chr(x, "concept_set")),
        lookback_days = x[[1]]$lookback_days
      )
    }) |>
    unname()

  # groups of concept_set_with_requirements
  concepts <- definition |>
    purrr::keep(\(x) x$type == "concept_with_requirements")
  componentsConceptsRequirements <- concepts |>
    split(list(
      purrr::map_dbl(concepts, "lookback_days"),
      purrr::map_dbl(concepts, \(x) x$require_age[1]),
      purrr::map_dbl(concepts, \(x) x$require_age[2])
    ), drop = TRUE) |>
    purrr::map(\(x) {
      list(
        type = "concept_with_requirements",
        concept_set = unique(purrr::map_chr(x, "concept_set")),
        lookback_days = x[[1]]$lookback_days,
        require_age = x[[1]]$require_age
      )
    }) |>
    unname()

  # join all
  c(
    componentsConcepts,
    componentsConceptsRequirements,
    definition |>
      purrr::keep(\(x) !x$type %in% c("concept", "concept_with_requirements"))
  ) |>
    # add tmp table names
    purrr::map(\(x) {
      x$tmp_name <- omopgenerics::uniqueTableName()
      return(x)
    })
}
# equivalence between concept_set, group, group_hierarchy, score
getScoreTable <- function(definition) {
  scores <- definition |>
    purrr::imap(\(def, i) {
      defGroup <- sprintf("group_%03i", i)
      if (identical(def$score, "value")) {
        NULL
      } else if (def$type %in% c("concept", "concept_with_requirements")) {
        dplyr::tibble(
          concept_set = def$concept_set,
          group_name = def$group %||% defGroup,
          score = def$score
        )
      } else {
        def$values |>
          purrr::map(\(mg) {
            dplyr::tibble(
              concept_set = mg$label,
              group_name = mg$group %||% def$group %||% defGroup,
              score = mg$score
            )
          }) |>
          dplyr::bind_rows()
      }
    }) |>
    dplyr::bind_rows()
  scores <- dplyr::bind_rows(
    dplyr::tibble(concept_set = character(), group_name = character(), score = numeric()),
    scores
  )
  duplicatedNames <- unique(scores$concept_set[duplicated(scores$concept_set)])
  if (length(duplicatedNames) > 0) {
    cli::cli_abort(c(x = "Score-table names must be unique across the definition: {.val {duplicatedNames}}."))
  }
  scores |>
    # add group_hierarchy
    dplyr::mutate(group_hierarchy = dplyr::row_number(), .by = "group_name")
}
# query to calculate categories
qCategories <- function(categories) {
  q <- categories |>
    purrr::imap_chr(\(win, nm) {
      conditions <- c(
        if (is.finite(win[1])) paste0(".data[[nameStyle]] >= ", win[1]),
        if (is.finite(win[2])) paste0(".data[[nameStyle]] <= ", win[2])
      )
      if (length(conditions) == 0) {
        conditions <- "TRUE"
      }
      paste0(paste(conditions, collapse = " & "), " ~ ", deparse(nm))
    }) |>
    paste0(collapse = ", ")
  paste0(
    "dplyr::case_when(",
    "is.na(.data[[nameStyle]]) ~ 'missing',",
    q,
    ")"
  )
}
# get the records for each of the index components
getComponentRecords <- function(index, comp, conceptSet, scoreTable, inObservation) {
  if (comp$type == "concept") {
    getConceptRecords(index, comp, conceptSet, scoreTable, inObservation)
  } else if (comp$type == "concept_with_requirements") {
    getConceptWithRequirementRecords(index, comp, conceptSet, scoreTable, inObservation)
  } else if (comp$type == "measurement") {
    getMeasurementRecords(index, comp, conceptSet, scoreTable, inObservation)
  } else if (comp$type == "age_group") {
    getAgeGroupRecords(index, comp, scoreTable)
  } else if (comp$type == "polypharmacy") {
    getPolypharmacyRecords(index, comp, scoreTable, inObservation)
  }
}
