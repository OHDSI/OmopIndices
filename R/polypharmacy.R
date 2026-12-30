
#' Add the maximum number of ingredients to which an individual is simultaneously
#' exposed within a specified window
#'
#' The lookback defaults to `0`.
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @inheritParams lookbackDaysAddDoc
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

#' Create a cohort of polypharmacy groups
#'
#' `r lifecycle::badge("experimental")`
#'
#' Cohort episodes represent periods within observation when the number of
#' drug groups falls within each specified category. Days that do not match a
#' category are not included in the cohort. The lookback defaults to `0`.
#' Only records intersecting the same observation period are eligible.
#'
#' @inheritParams cohortDoc
#' @inheritParams lookbackDaysCohortDoc
#' @inheritParams addPolypharmacy
#'
#' @returns A cohort table.
#' @export
#'
#' @examples
#' \dontrun{
#' library(omock)
#' library(duckdb)
#' library(OmopIndices)
#'
#' cdm <- mockCdmFromDataset(datasetName = "GiBleed", source = "duckdb")
#' cdm$my_cohort <- polypharmacyCohort(
#'   cdm = cdm,
#'   categories = list(
#'     "none" = c(0, 0),
#'     "one_to_four" = c(1, 4),
#'     "five_or_more" = c(5, Inf)
#'   ),
#'   name = "my_cohort"
#' )
#'
#' cdm$my_cohort
#' settings(cdm$my_cohort)
#' }
polypharmacyCohort <- function(cdm,
                               categories,
                               name,
                               lookbackDays = 0,
                               overlap = TRUE,
                               group = "ingredient drug_era",
                               subsetCohort = NULL,
                               subsetCohortId = NULL) {
  omopgenerics::assertNumeric(lookbackDays, min = 0, length = 1)
  omopgenerics::assertLogical(overlap, length = 1)

  definition <- list(
    list(
      type = "polypharmacy",
      lookback_days = lookbackDays,
      overlap = overlap,
      drug_group = group,
      score = "value"
    )
  )

  indexCohort(
    cdm = cdm,
    definition = definition,
    categories = categories,
    name = name,
    conceptSet = NULL,
    subsetCohort = subsetCohort,
    subsetCohortId = subsetCohortId
  )
}
