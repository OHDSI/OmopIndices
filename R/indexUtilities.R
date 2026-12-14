# get the concepts needed for a given definition
getNeededConcepts <- function(definition) {
  definition |>
    purrr::map(\(x) {
      if (x$type %in% c("concept", "concept_with_requirements")) {
        x$concept_set
      } else if (x$type == "measurement") {
        c(
          x$concept_set,
          x$unit_concept_id,
          as.character(unlist(purrr::map(x$values, "value_as_concept_id"))),
          as.character(unlist(purrr::map(x$values, "unit_concept_id")))
        )
      } else {
        character()
      }
    }) |>
    purrr::flatten_chr() |>
    unique() |>
    sort()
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
      } else if (def$type == "baseline") {
        dplyr::tibble(
          concept_set = def$label,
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
