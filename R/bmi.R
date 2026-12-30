
#' Add Body Mass Index measurement
#'
#' The lookback defaults to `Inf`.
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @inheritParams lookbackDaysAddDoc
#' @param conceptSet `r documentationConceptSet("bmi")`
#' @param categories A named list of numeric vectors, each containing the lower
#' and upper bounds of a BMI interval. Both bounds are included, and the first
#' matching interval is used. An additional column named by appending
#' `_categories` to `nameStyle` is added, and missing BMI values are labelled
#' `missing`.
#' @inheritParams nameStyleDoc
#' @inheritParams inObservationDoc
#' @inheritParams nameDoc
#'
#' @returns The table `x` with a new column containing the latest eligible BMI
#' value. When several values occur on that day, the maximum is used.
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
#'   addBMI(lookbackDays = 365) |>
#'   select(subject_id, cohort_start_date, bmi) |>
#'   glimpse()
#' }
#'
addBMI <- function(x,
                   conceptSet = getIndexCodelist("body_mass_index"),
                   indexDate = "cohort_start_date",
                   lookbackDays = Inf,
                   nameStyle = "bmi",
                   categories = NULL,
                   inObservation = TRUE,
                   name = tableName(x)) {
  omopgenerics::assertNumeric(lookbackDays, min = 0, length = 1)
  omopgenerics::assertLogical(inObservation, length = 1)

  definition <- list(list(
    type = "measurement",
    concept_set = "bmi",
    lookback_days = lookbackDays,
    tie = "max",
    score = "value",
    zero_if_missing = FALSE
  ))

  addIndex(
    x = x,
    definition = definition,
    indexDate = indexDate,
    conceptSet = conceptSet,
    categories = categories,
    nameStyle = nameStyle,
    inObservation = inObservation,
    name = name
  )
}

#' Create a cohort of BMI groups
#'
#' `r lifecycle::badge("experimental")`
#'
#' Cohort episodes represent periods within observation when the latest
#' eligible BMI falls within each specified category. Days without an eligible
#' BMI or without a matching category are not included. The lookback defaults
#' to `Inf`. Measurements must occur within the same observation period.
#' When several values occur on the same day, the maximum is used.
#'
#' @inheritParams cohortDoc
#' @inheritParams lookbackDaysCohortDoc
#' @param conceptSet `r documentationConceptSet("bmi")`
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
#' cdm$my_cohort <- bmiCohort(
#'   cdm = cdm,
#'   categories = list(
#'     "underweight" = c(0, 18.5),
#'     "normal" = c(18.5, 24.9),
#'     "overweight" = c(25, 29.9),
#'     "obese" = c(30, Inf)
#'   ),
#'   name = "my_cohort"
#' )
#'
#' cdm$my_cohort
#' settings(cdm$my_cohort)
#' }
bmiCohort <- function(cdm,
                      categories,
                      name,
                      conceptSet = getIndexCodelist("body_mass_index"),
                      lookbackDays = Inf,
                      subsetCohort = NULL,
                      subsetCohortId = NULL) {
  omopgenerics::assertNumeric(lookbackDays, min = 0, length = 1)

  definition <- list(list(
    type = "measurement",
    concept_set = "bmi",
    lookback_days = lookbackDays,
    tie = "max",
    score = "value",
    zero_if_missing = FALSE
  ))

  indexCohort(
    cdm = cdm,
    definition = definition,
    categories = categories,
    name = name,
    conceptSet = conceptSet,
    subsetCohort = subsetCohort,
    subsetCohortId = subsetCohortId
  )
}
