
addIndex <- function(x,
                     definition,
                     indexDate,
                     conceptSet,
                     categories,
                     nameStyle,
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

  # get components and formula from index definition
  components <- getComponents(definition)

  id <- omopgenerics::getPersonIdentifier(x)

  # distinct entries
  nm <- omopgenerics::uniqueTableName()
  index <- x |>
    dplyr::select(dplyr::all_of(c("person_id" = id, "index_date" = indexDate))) |>
    dplyr::distinct() |>
    dplyr::compute(name = nm) |>
    addDbIndex("person_id", "index")

  # get score table
  scoreTable <- getScoreTable(definition)

  # instantiate components
  nm2 <- omopgenerics::uniqueTableName()
  components <- components |>
    purrr::map(\(comp) getComponentRecords(index, comp, conceptSet, scoreTable)) |>
    purrr::reduce(dplyr::union_all) |>
    dplyr::compute(name = nm2)

  # drop intermediate tables
  toDrop <- as.character(unlist(purrr::map(components, "tmp_table")))
  cdm <- omopgenerics::dropSourceTable(cdm = cdm, name = toDrop)

  # remove duplicates and resolve hierarchy
  components <- components |>
    dplyr::group_by(.data$person_id, .data$index_date, .data$group_id) |>
    dplyr::filter(.data$group_hierarchy == min(.data$group_hierarchy, na.rm = TRUE)) |>
    dplyr::distinct() |>
    dplyr::compute(name = nm2)

  # calculate score per person
  qc <- "dplyr::coalesce(.data[[nameStyle]], 0)" |>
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
        dplyr::mutate(!!!q) |>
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
    dplyr::inner_join(
      index |>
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
        lookback = x[[1]]$lookback
      )
    }) |>
    unname()

  # groups of concept_set_with_requirements
  concepts <- definition |>
    purrr::keep(\(x) x$type == "concept_with_requirements")
  componentsConceptsRequirements <- concepts |>
    split(list(
      purrr::map_dbl(concepts, "lookback_days"),
      purrr::map(concepts, "require_age")
    ), drop = TRUE) |>
    purrr::map(\(x) {
      list(
        type = "concept_with_requirements",
        concept_set = unique(purrr::map_chr(x, "concept_set")),
        lookback = x[[1]]$lookback,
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
      x$tmp_table <- omopgenerics::uniqueTableName()
      return(x)
    })
}
# equivalence between concept_set, group, group_hierarchy, score
getScoreTable <- function(definition) {
  definition |>
    purrr::map(\(def) {
      if (def$type %in% c("concept", "concept_with_requirements")) {
        dplyr::tibble(
          concept_set = x$concept_set,
          group = x$group %|% NA_character_,
          score = x$score
        )
      } else {
        def$values |>
          purrr::map(\(mg) {
            dplyr::tibble(
              concept_set = mg$label,
              group = mg$group %||% x$group %||% NA_character_,
              score = mg$score
            )
          }) |>
          dplyr::bind_rows()
      }
    }) |>
    dplyr::bind_rows() |>
    # add group when NA
    dplyr::mutate(group = dplyr::coalesce(
      .data$group,
      paste0("group_", dplyr::row_number())
    )) |>
    # add group_hierarchy
    dplyr::mutate(group_hierarchy = dplyr::row_number(), .by = "group")
}
# query to calculate categories
qCategories <- function(categories) {
  q <- categories |>
    purrr::imap_chr(\(win, nm) {
      paste0(windowCondition(win), " ~ '", nm, "'")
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
getComponentRecords <- function(index, comp, conceptSet, scoreTable) {
  if (comp$type == "concept") {
    getConceptRecords(index, comp, conceptSet, scoreTable)
  } else if (comp$type == "concept_with_requirements") {

  } else if (comp$type == "measurement") {

  } else if (comp$type == "age_group") {
    getAgeGroupRecords(index, comp, scoreTable)
  } else if (comp$type == "polypharmacy") {
    getPolypharmacyRecords(index, comp, scoreTable)
  }
}
