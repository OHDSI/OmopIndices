
#' Add the hospital frailty risk score as defined in
#' Gilbert et al. (2018) (\doi{10.1016/S0140-6736(18)30668-8})
#'
#' Default categories are low (less than 5), intermediate (5 to 15), and high
#' (greater than 15). The intermediate interval is evaluated first so that
#' scores of 5 and 15 are classified as intermediate.
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @param conceptSet
#' `r documentationConceptSet(getNeededConcepts(indexDefinitions$hospital_frailty_risk_score))`
#' @inheritParams categoriesDoc
#' @inheritParams nameStyleDoc
#' @inheritParams inObservationDoc
#' @inheritParams nameDoc
#'
#' @returns The table `x` with a new column containing the Hospital Frailty Risk
#' Score value.
#'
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
#'   addHospitalFrailtyRiskScore() |>
#'   select(subject_id, cohort_start_date, hfrs, hfrs_categories) |>
#'   glimpse()
#' }
#'
addHospitalFrailtyRiskScore <- function(x,
                                        indexDate = "cohort_start_date",
                                        conceptSet = getIndexCodelist("hospital_frailty_risk_score"),
                                        categories = list(
                                          "intermediate" = c(5, 15),
                                          "low" = c(0, 5),
                                          "high" = c(15, Inf)
                                        ),
                                        nameStyle = "hfrs",
                                        inObservation = TRUE,
                                        name = tableName(x)) {
  addIndex(
    x = x,
    definition = indexDefinitions[["hospital_frailty_risk_score"]],
    indexDate = indexDate,
    conceptSet = conceptSet,
    categories = categories,
    nameStyle = nameStyle,
    inObservation = inObservation,
    name = name
  )
}
