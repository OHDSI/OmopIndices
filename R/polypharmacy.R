
#' Add the maximum number of ingredients to which an individual is simultaneously
#' exposed within a specified window
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @param lookbackDays Nonnegative number of days to look back from `indexDate`,
#' including both endpoints. The default, `0`, uses the index date.
#' @param overlap Logical; if `TRUE`, count the maximum number of distinct drug
#' groups active at the same time within the window. If `FALSE`, count distinct
#' drug groups with records in the window, without requiring them to overlap.
#' @param group Group at which drug records will be considered, it must be a
#' choice between:
#'   - "concept_id" Records are not grouped, each drug_concept_id counts as 1.
#'   - "ingredient drug_era" Records are grouped using the drug_era table.
#'   - "ingredient drug_exposure" Records are grouped at ingredient level using
#'   the drug_exposure table.
#'   - "ATC 1st", "ATC 2nd", "ATC 3rd", "ATC 4th", "ATC 5th" Records are grouped
#'   using the corresponding ATC level in the CDM vocabulary.
#' @inheritParams categoriesDoc
#' @inheritParams nameStyleDoc
#' @inheritParams inObservationDoc
#' @inheritParams nameDoc
#'
#' @returns The table `x` with a new column containing the number of drug
#' groups in the window of interest, using the selected overlap rule.
#' @export
#'
#' @examples
#' \donttest{
#' library(omock)
#' library(duckdb)
#' library(OmopIndices)
#' library(dplyr)
#' library(CohortConstructor)
#'
#' cdm <- mockCdmFromDataset(datasetName = "GiBleed", source = "duckdb")
#' cdm$cohort <- conceptCohort(
#'   cdm = cdm,
#'   conceptSet = list(sinusitis = c(257012L, 4283893L, 4294548L, 40481087L)),
#'   name = "cohort"
#' )
#'
#' cdm$cohort |>
#'   addPolypharmacy(lookbackDays = 30) |>
#'   select(subject_id, cohort_start_date, polypharmacy) |>
#'   glimpse()
#' }
#'
addPolypharmacy <- function(x,
                            indexDate = "cohort_start_date",
                            lookbackDays = 0,
                            overlap = TRUE,
                            group = "ingredient drug_era",
                            categories = NULL,
                            nameStyle = "polypharmacy",
                            inObservation = TRUE,
                            name = tableName(x)) {
  omopgenerics::assertNumeric(lookbackDays, min = 0, length = 1)
  omopgenerics::assertLogical(overlap, length = 1)
  omopgenerics::assertCharacter(x = nameStyle, length = 1)
  nameStyle <- omopgenerics::toSnakeCase(x = nameStyle)

  definition <- list(
    list(
      type = "polypharmacy",
      lookback_days = lookbackDays,
      overlap = overlap,
      drug_group = group,
      score = "value"
    )
  )

  addIndex(
    x = x,
    definition = definition,
    indexDate = indexDate,
    conceptSet = NULL,
    categories = categories,
    nameStyle = nameStyle,
    inObservation = inObservation,
    name = name
  )
}
