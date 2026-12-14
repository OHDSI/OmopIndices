#' Add Updated Charlson Comorbidity Index (CCI) value based on
#' Quan et al. (2011) (\doi{10.1093/aje/kwq433})
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @param ageAdjusted Logical; whether to include age adjustment in the updated
#' Charlson Comorbidity Index.
#' @param conceptSet
#' `r documentationConceptSet(getNeededConcepts(indexDefinitions$updated_charlson))`
#' @inheritParams categoriesDoc
#' @inheritParams nameStyleDoc
#' @inheritParams inObservationDoc
#' @inheritParams nameDoc
#'
#' @returns The table `x` with a new column containing the updated Charlson
#' Comorbidity Index value.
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
#'   addUpdatedCharlsonIndex(ageAdjusted = TRUE) |>
#'   select(subject_id, cohort_start_date, updated_charlson) |>
#'   glimpse()
#'
#' # This example uses custom concept sets.
#' customConceptSet <- list(
#'   congestive_heart_failure = 319835L,
#'   dementia = 4182210L,
#'   chronic_pulmonary_disease = 255573L,
#'   connective_tissue_disease = 4134537L,
#'   mild_liver_disease = 194984L,
#'   moderate_or_severe_liver_disease = 4212540L,
#'   diabetes_with_complication = 42538715L,
#'   hemiplegia = 374022L,
#'   severe_chronic_kidney_disease = 46271022L,
#'   any_malignancy = 4180914L,
#'   metastatic_solid_tumor = 432851L,
#'   aids = 4267414L
#' )
#'
#' cdm$cohort |>
#'   addUpdatedCharlsonIndex(
#'     conceptSet = customConceptSet,
#'     nameStyle = "updated_charlson_custom"
#'   ) |>
#'   select(subject_id, cohort_start_date, updated_charlson_custom) |>
#'   glimpse()
#' }
addUpdatedCharlsonIndex <- function(x,
                             indexDate = "cohort_start_date",
                             ageAdjusted = TRUE,
                             conceptSet = getIndexCodelist("updated_charlson"),
                             nameStyle = "updated_charlson",
                             categories = NULL,
                             inObservation = TRUE,
                             name = tableName(x)) {
  omopgenerics::assertLogical(ageAdjusted, length = 1)
  key <- ifelse(ageAdjusted, "updated_charlson_age_adjusted", "updated_charlson")
  addIndex(
    x = x,
    definition = indexDefinitions[[key]],
    indexDate = indexDate,
    conceptSet = conceptSet,
    categories = categories,
    nameStyle = nameStyle,
    inObservation = inObservation,
    name = name
  )
}

#' Create a cohort of groups of the updated Charlson Comorbidity Index (CCI)
#'
#' `r lifecycle::badge("experimental")`
#'
#' The updated CCI is based on Quan et al. (2011)
#' (\doi{10.1093/aje/kwq433}).
#'
#' @inheritParams cohortDoc
#' @param ageAdjusted Logical; whether to include age adjustment in the updated
#' Charlson Comorbidity Index.
#' @param conceptSet
#' `r documentationConceptSet(getNeededConcepts(indexDefinitions$updated_charlson))`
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
#' library(dplyr)
#'
#' cdm <- mockCdmFromDataset(datasetName = "GiBleed", source = "duckdb")
#'
#' cdm$my_cohort <- updatedCharlsonCohort(
#'   cdm = cdm,
#'   categories = list(
#'     "none" = c(0, 0),
#'     "mild" = c(1, 2),
#'     "moderate" = c(3, 4),
#'     "severe" = c(5, Inf)
#'   ),
#'   name = "my_cohort"
#' )
#'
#' cdm$my_cohort
#'
#' settings(cdm$my_cohort)
#' }
updatedCharlsonCohort <- function(cdm,
                                  categories,
                                  name,
                                  ageAdjusted = TRUE,
                                  conceptSet = getIndexCodelist("updated_charlson"),
                                  subsetCohort = NULL,
                                  subsetCohortId = NULL) {
  omopgenerics::assertLogical(ageAdjusted, length = 1)
  key <- ifelse(ageAdjusted, "updated_charlson_age_adjusted", "updated_charlson")
  indexCohort(
    cdm = cdm,
    definition = indexDefinitions[[key]],
    categories = categories,
    name = name,
    conceptSet = conceptSet,
    subsetCohort = subsetCohort,
    subsetCohortId = subsetCohortId
  )
}
