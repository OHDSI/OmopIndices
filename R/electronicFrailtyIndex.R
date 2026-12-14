
#' Add Electronic Frailty Index (eFI)
#'
#' eFI calculation is baed on Clegg et al. (2016) (\doi{10.1093/ageing/afw039})
#'
#' @inheritParams xDoc
#' @inheritParams indexDateDoc
#' @param conceptSet
#' `r documentationConceptSet(getNeededConcepts(indexDefinitions$electronic_frailty_index))`
#' @inheritParams categoriesDoc
#' @inheritParams nameStyleDoc
#' @inheritParams inObservationDoc
#' @inheritParams nameDoc
#'
#' @returns The table `x` with a new column containing the Electronic Frailty
#' Index value.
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
#'   addElectronicFrailtyIndex() |>
#'   select(subject_id, cohort_start_date, efi, efi_categories) |>
#'   glimpse()
#'
#' # This example uses custom concept sets.
#' customConceptSet <- list(
#'   activity_limitation = 763723L,
#'   anemia = 439777L,
#'   arthritis = 4291025L,
#'   atrial_fibrillation = 313217L,
#'   chronic_kidney_disease = 46271022L,
#'   cerebrovascular_disease = 381591L,
#'   dizziness = 4223938L,
#'   dyspnea = 312437L,
#'   falls = 4059015L,
#'   foot_problem = 4101512L,
#'   fragility_fracture = 3170964L,
#'   hearing_impairment = 4234647L,
#'   heart_failure = 316139L,
#'   heart_valve_disorder = 4281749L,
#'   housebound = 4052962L,
#'   hypertension = 319826L,
#'   hypotension_syncope = 316447L,
#'   ischemic_heart_disease = 4185932L,
#'   memory_cognitive_disorder = 4304008L,
#'   mobility_problems = 4053076L,
#'   osteoporosis = 80502L,
#'   parkinsonism_tremor = 4140090L,
#'   peptic_ulcer = 4027663L,
#'   peripheral_vascular_disease = 321052L,
#'   care_requirement = 3661927L,
#'   respiratory_disease = 317009L,
#'   skin_ulcer = 4262920L,
#'   sleep_disturbance = 435524L,
#'   social_vulnerability = 4026161L,
#'   diabetes = 201820L,
#'   thyroid_disease = 4017052L,
#'   urinary_incontinence = 197672L,
#'   urinary_system_disease = 75865L,
#'   visual_impairment = 4265433L,
#'   weight_loss_anorexia = 436675L
#' )
#'
#' cdm$cohort |>
#'   addElectronicFrailtyIndex(
#'     conceptSet = customConceptSet,
#'     nameStyle = "efi_custom"
#'   ) |>
#'   select(subject_id, cohort_start_date, efi_custom, efi_custom_categories) |>
#'   glimpse()
#' }
#'
addElectronicFrailtyIndex <- function(x,
                                      indexDate = "cohort_start_date",
                                      conceptSet = getIndexCodelist("electronic_frailty_index"),
                                      categories = list(
                                        "fit" = c(0, 0.12),
                                        "mild" = c(0.12, 0.24),
                                        "moderate" = c(0.24, 0.36),
                                        "severe" = c(0.36, 1)
                                      ),
                                      nameStyle = "efi",
                                      inObservation = TRUE,
                                      name = tableName(x)) {
  addIndex(
    x = x,
    definition = indexDefinitions[["electronic_frailty_index"]],
    indexDate = indexDate,
    conceptSet = conceptSet,
    categories = categories,
    nameStyle = nameStyle,
    inObservation = inObservation,
    name = name
  )
}

#' Create a cohort of groups of the Electronic Frailty Index (eFI)
#'
#' `r lifecycle::badge("experimental")`
#'
#' eFI calculation is baed on Clegg et al. (2016) (\doi{10.1093/ageing/afw039})
#'
#' @inheritParams cohortDoc
#' @param conceptSet
#' `r documentationConceptSet(getNeededConcepts(indexDefinitions$electronic_frailty_index))`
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
#' cdm$my_cohort <- electronicFrailtyIndexCohort(
#'   cdm = cdm,
#'   name = "my_cohort"
#' )
#'
#' cdm$my_cohort
#'
#' settings(cdm$my_cohort)
#' }
#'
electronicFrailtyIndexCohort <- function(cdm,
                                         name,
                                         categories = list(
                                           "fit" = c(0, 0.12),
                                           "mild" = c(0.12, 0.24),
                                           "moderate" = c(0.24, 0.36),
                                           "severe" = c(0.36, 1)
                                         ),
                                         conceptSet = getIndexCodelist("electronic_frailty_index"),
                                         subsetCohort = NULL,
                                         subsetCohortId = NULL) {
  indexCohort(
    cdm = cdm,
    definition = indexDefinitions[["electronic_frailty_index"]],
    categories = categories,
    name = name,
    conceptSet = conceptSet,
    subsetCohort = subsetCohort,
    subsetCohortId = subsetCohortId
  )
}
