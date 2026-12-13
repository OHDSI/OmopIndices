#' Add Electronic Frailty Index 2 (eFI2) value based on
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
#' @noRd
#'
addElectronicFrailtyIndex2 <- function(x,
                                       indexDate = "cohort_start_date",
                                       conceptSet = getIndexCodelist("electronic_frailty_index_2"),
                                       categories = list(
                                         "robust" = c(0, 0.0857),
                                         "mild" = c(0.0857, 0.1624),
                                         "moderate" = c(0.1624, 0.2392),
                                         "severe" = c(0.2392, Inf)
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
