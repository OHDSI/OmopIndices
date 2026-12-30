#' Add Electronic Frailty Index 2 (eFI2)
#'
#' eFI2 calculation is baed on
#' [Best et al. (2025)](https://doi.org/10.1093/ageing/afaf077)
#'
#' The eFI2 is a weighted score for one-year frailty-related outcomes. The
#' supplied concept set must contain the named eFI2 predictors. For BMI,
#' alcohol and smoking, the mutually exclusive categories used by the paper
#' should be represented explicitly (including missing categories where
#' applicable).
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @param conceptSet
#' `r documentationConceptSet(getNeededConcepts(indexDefinitions$electronic_frailty_index_2))`
#' @inheritParams categoriesDoc
#' @inheritParams nameStyleDoc
#' @inheritParams inObservationDoc
#' @inheritParams nameDoc
#'
#' @returns The `x` table with a new eFI2 score column.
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
#' # Using the internal concept sets:
#' cdm$cohort |>
#'   addElectronicFrailtyIndex2() |>
#'   select(subject_id, cohort_start_date, efi2, efi2_categories) |>
#'   glimpse()
#'
#' }
#'
addElectronicFrailtyIndex2 <- function(x,
                                       indexDate = "cohort_start_date",
                                       conceptSet = getIndexCodelist("electronic_frailty_index_2"),
                                       categories = list(
                                         "robust" = c(0, 0.0857),
                                         "mild" = c(0.0857, 0.1624),
                                         "moderate" = c(0.1624, 0.2392),
                                         "severe" = c(0.2392, 1)
                                       ),
                                       nameStyle = "efi2",
                                       inObservation = TRUE,
                                       name = tableName(x)) {
  addIndex(
    x = x,
    definition = indexDefinitions[["electronic_frailty_index_2"]],
    indexDate = indexDate,
    conceptSet = conceptSet,
    categories = categories,
    nameStyle = nameStyle,
    inObservation = inObservation,
    name = name
  )
}

#' Create a cohort of groups of the Electronic Frailty Index 2 (eFI2)
#'
#' `r lifecycle::badge("experimental")`
#'
#' eFI2 calculation is baed on
#' [Best et al. (2025)](https://doi.org/10.1093/ageing/afaf077)
#'
#' @inheritParams cohortDoc
#' @param conceptSet
#' `r documentationConceptSet(getNeededConcepts(indexDefinitions$electronic_frailty_index_2))`
#'
#' @returns A cohort table.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' library(omock)
#' library(duckdb)
#' library(OmopIndices)
#'
#' cdm <- mockCdmFromDataset(datasetName = "GiBleed", source = "duckdb")
#'
#' # Using the internal concept sets:
#' cdm$my_cohort <- electronicFrailtyIndex2Cohort(
#'   cdm = cdm,
#'   name = "my_cohort"
#' )
#'
#' cdm$my_cohort
#'
#' settings(cdm$my_cohort)
#' }
#'
electronicFrailtyIndex2Cohort <- function(cdm,
                                          name,
                                          categories = list(
                                            "robust" = c(0, 0.0857),
                                            "mild" = c(0.0857, 0.1624),
                                            "moderate" = c(0.1624, 0.2392),
                                            "severe" = c(0.2392, 1)
                                          ),
                                          conceptSet = getIndexCodelist("electronic_frailty_index_2"),
                                          subsetCohort = NULL,
                                          subsetCohortId = NULL) {
  indexCohort(
    cdm = cdm,
    definition = indexDefinitions[["electronic_frailty_index_2"]],
    categories = categories,
    name = name,
    conceptSet = conceptSet,
    subsetCohort = subsetCohort,
    subsetCohortId = subsetCohortId
  )
}
