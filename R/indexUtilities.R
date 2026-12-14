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
