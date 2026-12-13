
#' Add the maximum number of ingredients to which an individual is simultaneously
#' exposed within a specified window
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @param lookbackDays Nonnegative number of days to look back from `indexDate`,
#' including both endpoints. The default, `0`, uses the index date.
#' @param overlap Logical; if `TRUE`, count drug records that overlap in time.
#' If `FALSE`, count drug records that occur within the window without
#' requiring them to overlap one another.
#' @param group Group at which drug records will be considered, it must be a
#' choice between:
#'   - "concept_id" Records are not grouped, each drug_concept_id counts as 1.
#'   - "ingredient drug_era" Records are grouped using the drug_era table.
#'   - "ingredient drug_exposure" Records are grouped at ingredient level using
#'   the drug_exposure table.
#'   - "ATC 1st", "ATC 2nd", "ATC 3rd", "ATC 4th", "ATC 5th" Records are grouped
#'   using different ATC groups levels. ATC codelists are retrieved using
#'   `CodelistGenerator::getATCCodes()`.
#'   - Custom `conceptSet` a custom `codelist`, `codelist_with_details` or
#'   `concept_set_expression` concept set definition, `drug_concept_ids` not
#'   included in the conceptSet will be omitted.
#' @inheritParams categoriesDoc
#' @inheritParams nameStyleDoc
#' @inheritParams inObservationDoc
#' @inheritParams nameDoc
#'
#' @returns The table `x` with a new column containing the maximum number of
#' simultaneous ingredients in the window of interest.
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
