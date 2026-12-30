# Index definitions ----
# One definition supplies the components, scoring and temporal rules used by
# both addIndex() and indexCohort(). The component types below cover the
# current indices.
#
# An index is defined by a list of components (elements). Each component/element
# has a type, and the settings for that type. *marks a required field.
#
# SHARED RULES
# - Components contribute independently and their scores are summed. Within
#   each group_name = "name", only the active component with the lowest hierarchy
#   contributes. By default hierarchy follows definition order. Alternatively,
#   set group_hierarchy on scored concepts, baselines, or bands. Lower values
#   take precedence; unspecified values come last and ties follow definition
#   order, regardless of score or the order in which events occurred. If no
#   component in a group is active, the group contributes zero. An active
#   component with score zero still takes precedence over later components in its group.
#   For example, define diabetes with complications before diabetes without
#   complications to select its score when both are active. Put the preferred
#   liver and cancer components first in their respective groups as well.
# - Scored components use finite, nonnegative numeric scores. Numeric sources
#   can instead use score = "value" to return the selected value/count, as in
#   standalone BMI and polypharmacy. In this mode, omit the scoring bands.
# - A single-component definition can set zero_if_missing = FALSE to leave
#   the result missing when no component is active. By default, missing
#   components contribute zero. This applies to add and cohort calculations.
# - Bands are lists of named fields, not positional vectors. Each band has a
#   label, a range and a score. Band labels and concept-set names must be unique
#   across the definition's score table.
#   Ranges include both endpoints; when bands
#   overlap, the first matching band is used. Unmatched values contribute zero
#   in scored mode.
#
# **concept**
# type* = "concept"
# concept_set* = name of the codelist identifying qualifying events.
# score* = numeric contribution, e.g. "1L" or "0.15".
# lookback_days* = nonnegative days, or Inf.
# group_name = optional scoring group; the active component with lowest hierarchy wins.
# Each qualifying event contributes once while active; repeated diagnoses do
# not add points. With lookback_days = 730, an event on day d is active through
# d + 730 inclusive. With Inf, the component persists without expiry.
#
# **concept_with_requirements**
# type* = "concept_with_requirements"
# Uses the same fields as a concept component, with an additional requirement:
# require_age* = c(5, Inf), inclusive age range AT THE EVENT. For example, a
#   diagnosis recorded before age 5 never becomes eligible just because the
#   person later turns 5.
#
# **age_group**
# type* = "age_group"
# values* = list of bands, each with:
#   label* = unique band name, e.g. "50 to 59".
#   age_range* = inclusive range of completed years, e.g. c(50, 59).
#   score* = numeric contribution.
# Age is evaluated on the scoring date, not on a diagnosis date. A person is
# in c(50, 59) from their 50th birthday until the day before their 60th birthday.
# Unlisted ages contribute zero.
#
# **polypharmacy**
# type* = "polypharmacy"
# overlap* = TRUE/FALSE:
#   TRUE: maximum number of distinct drug groups simultaneously active at any
#   time; FALSE: number of distinct drug groups with exposure
#   intersecting the window, even if they were never simultaneous.
# lookback_days* = nonnegative days. This defines the rolling assessment.
# drug_group* = grouping for the drug concept, e.g. "ingredient drug_era",
#   "ingredient drug_exposure", "concept_id", or an ATC level.
# values* = scoring bands (omit when score = "value"), each with:
#   label* = unique band name.
#   drug_range* = inclusive count range, e.g. c(5, 9) or c(10, Inf).
#   score* = numeric contribution.
# drug_group controls how drugs are counted; values maps the resulting
# count to points.
#
# **measurement**
# type* = "measurement"
# concept_set* = codelist identifying measurement/observation records, e.g. BMI.
# lookback_days* = nonnegative days, or Inf.
# Select the latest eligible record in c(-lookback_days, 0) relative to the index
# date, including both endpoints. addBMI exposes lookback_days as lookbackDays.
# The add function's inObservation argument controls whether records must be
# in the observation period containing the index date. The index is missing
# outside observation regardless.
# For raw values, tie = "max" (default) or "min" selects among values on the
#   latest eligible date. For scored measurements, the first matching band wins.
# number_repetitions = optional minimum number of distinct days with measurements
#   matching the same scored band within lookback_days, instead of using the
#   latest record.
# unit_concept_id = optional codelist name for accepted units, applied before
#   selecting a record. For scored measurements, band units also apply.
# values* = scoring bands (omit when score = "value"), each with:
#   label* = unique band name.
#   value_as_number = inclusive numeric range.
#   value_as_concept_id = codelist name for categorical values.
#   unit_concept_id = optional codelist name for accepted units, applied before
#   selecting a record. Omission preserves the current BMI behaviour of no
#   unit restriction. Different units are not automatically converted.
#   score* = numeric contribution.
#   Supply at least one of value_as_number and value_as_concept_id per band.
#   If both are supplied, both must match. Unmatched values contribute zero.
#
# **baseline**
# type* = "baseline"
# label*, score*, group_name* = a fallback contribution for each observation period.
# Place it after the other components in its group, or give it a lower priority.
#
# Utility functions:
#   getComponents(definition)       -- input extraction for addIndex
#   getScoreTable(definition)       -- fixed points and scoring groups
#   getNeededConcepts(definition)   -- required codelist names
#
# TODO: adapt and validate these contracts before exposing general addIndex /
# indexCohort functions or public constructors for index definitions.

indexDefinitions <- list()

## Charlson ----
indexDefinitions$charlson <- list(
  list(
    type = "concept",
    concept_set = "myocardial_infarction",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "congestive_heart_failure",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "peripheral_vascular_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "cerebrovascular_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "dementia",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "chronic_pulmonary_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "connective_tissue_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "peptic_ulcer_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "moderate_or_severe_liver_disease",
    lookback_days = Inf,
    score = 3L,
    group_name = "liver"
  ),
  list(
    type = "concept",
    concept_set = "mild_liver_disease",
    lookback_days = Inf,
    score = 1L,
    group_name = "liver"
  ),
  list(
    type = "concept",
    concept_set = "diabetes_with_complication",
    lookback_days = Inf,
    score = 2L,
    group_name = "diabetes"
  ),
  list(
    type = "concept",
    concept_set = "diabetes_without_complication",
    lookback_days = Inf,
    score = 1L,
    group_name = "diabetes"
  ),
  list(
    type = "concept",
    concept_set = "hemiplegia",
    lookback_days = Inf,
    score = 2L
  ),
  list(
    type = "concept",
    concept_set = "severe_chronic_kidney_disease",
    lookback_days = Inf,
    score = 2L
  ),
  list(
    type = "concept",
    concept_set = "metastatic_solid_tumor",
    lookback_days = Inf,
    score = 6L,
    group_name = "cancer"
  ),
  list(
    type = "concept",
    concept_set = "any_malignancy",
    lookback_days = Inf,
    score = 2L,
    group_name = "cancer"
  ),
  list(
    type = "concept",
    concept_set = "aids",
    lookback_days = Inf,
    score = 6L
  )
)

## Age adjusted Charlson ----
indexDefinitions$charlson_age_adjusted <- c(
  indexDefinitions$charlson,
  list(
    list(
      type = "age_group",
      name_style = "age_group",
      values = list(
        list(
          label = "age_group_1",
          age_range = c(50, 59),
          score = 1L
        ),
        list(
          label = "age_group_2",
          age_range = c(60, 69),
          score = 2L
        ),
        list(
          label = "age_group_3",
          age_range = c(70, 79),
          score = 3L
        ),
        list(
          label = "age_group_4",
          age_range = c(80, Inf),
          score = 4L
        )
      )
    )
  )
)

## Updated Charlson ----
indexDefinitions$updated_charlson <- list(
  list(
    type = "concept",
    concept_set = "congestive_heart_failure",
    lookback_days = Inf,
    score = 2L
  ),
  list(
    type = "concept",
    concept_set = "dementia",
    lookback_days = Inf,
    score = 2L
  ),
  list(
    type = "concept",
    concept_set = "chronic_pulmonary_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "connective_tissue_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "moderate_or_severe_liver_disease",
    lookback_days = Inf,
    score = 4L,
    group_name = "liver"
  ),
  list(
    type = "concept",
    concept_set = "mild_liver_disease",
    lookback_days = Inf,
    score = 2L,
    group_name = "liver"
  ),
  list(
    type = "concept",
    concept_set = "diabetes_with_complication",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "hemiplegia",
    lookback_days = Inf,
    score = 2L
  ),
  list(
    type = "concept",
    concept_set = "severe_chronic_kidney_disease",
    lookback_days = Inf,
    score = 1L
  ),
  list(
    type = "concept",
    concept_set = "metastatic_solid_tumor",
    lookback_days = Inf,
    score = 6L,
    group_name = "cancer"
  ),
  list(
    type = "concept",
    concept_set = "any_malignancy",
    lookback_days = Inf,
    score = 2L,
    group_name = "cancer"
  ),
  list(
    type = "concept",
    concept_set = "aids",
    lookback_days = Inf,
    score = 4L
  )
)

## Age adjusted updated Charlson ----
indexDefinitions$updated_charlson_age_adjusted <- c(
  indexDefinitions$updated_charlson,
  list(
    list(
      type = "age_group",
      name_style = "age_group",
      values = list(
        list(
          label = "age_group_1",
          age_range = c(50, 59),
          score = 1L
        ),
        list(
          label = "age_group_2",
          age_range = c(60, 69),
          score = 2L
        ),
        list(
          label = "age_group_3",
          age_range = c(70, 79),
          score = 3L
        ),
        list(
          label = "age_group_4",
          age_range = c(80, Inf),
          score = 4L
        )
      )
    )
  )
)

## Hospital Frailty Risk Score ----
hfrsData <- readr::read_csv(
  "inst/hospital_frailty_risk_score.csv",
  col_types = c(concept_set = "c", points = "d", icd10_code = "c", icd_description = "c")
)
indexDefinitions$hospital_frailty_risk_score <- hfrsData |>
  purrr::pmap(\(concept_set, points, ...) {
    list(
      type = "concept",
      concept_set = concept_set,
      lookback_days = 730,
      score = points
    )
  })

## Electronic Frailty Index ----
indexDefinitions$electronic_frailty_index <- c(
  "activity_limitation", "anemia", "arthritis", "atrial_fibrillation",
  "cerebrovascular_disease", "chronic_kidney_disease",  "diabetes", "dizziness",
  "dyspnea", "falls", "foot_problem", "fragility_fracture",
  "hearing_impairment", "heart_failure", "heart_valve_disorder", "housebound",
  "hypertension", "hypotension_syncope", "ischemic_heart_disease",
  "memory_cognitive_disorder", "mobility_problems", "osteoporosis",
  "parkinsonism_tremor", "peptic_ulcer", "peripheral_vascular_disease",
  "care_requirement", "respiratory_disease", "skin_ulcer", "sleep_disturbance",
  "social_vulnerability", "thyroid_disease", "urinary_incontinence",
  "urinary_system_disease", "visual_impairment", "weight_loss_anorexia"
) |>
  purrr::map(\(x) {
    list(
      type = "concept",
      concept_set = x,
      lookback_days = Inf,
      score = 1/36
    )
  }) |>
  c(list(list(
    type = "polypharmacy",
    overlap = FALSE,
    lookback_days = 365,
    drug_group = "ingredient drug_era",
    values = list(
      list(
        label = "more_than_5",
        drug_range = c(5, Inf),
        score = 1/36
      )
    )
  )))

## Electronic Frailty Index 2 ----
indexDefinitions$electronic_frailty_index_2 <- list(
  list(
    type = "concept",
    concept_set = "activity_limitation",
    lookback_days = Inf,
    score = 0.018,
    group_name = "activity_limitation"
  ),
  list(
    type = "measurement",
    concept_set = "barthel_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "barthel_measurement",
      value_as_number = c(0, 90),
      score = 0.018
    )),
    group_name = "activity_limitation"
  ),
  list(
    type = "concept",
    concept_set = "harmful_alcohol",
    lookback_days = 5 * 365,
    score = 0.027,
    group_name = "alcohol",
    group_hierarchy = 1L
  ),
  list(
    type = "measurement",
    concept_set = "alcohol_intake_week",
    lookback_days = 5 * 365,
    values = list(
      list(
        label = "weekly_harmful",
        value_as_number = c(49, Inf),
        score = 0.027,
        group_hierarchy = 2L
      ),
      list(
        label = "weekly_high",
        value_as_number = c(21, 48),
        score = 0.162,
        group_hierarchy = 5L
      ),
      list(
        label = "weekly_zero_or_low",
        value_as_number = c(0, 20),
        score = 0,
        group_hierarchy = 8L
      )
    ),
    group_name = "alcohol"
  ),
  list(
    type = "measurement",
    concept_set = "alcohol_intake_day",
    lookback_days = 5 * 365,
    values = list(
      list(
        label = "daily_harmful",
        value_as_number = c(49, Inf)*7,
        score = 0.027,
        group_hierarchy = 3L
      ),
      list(
        label = "daily_high",
        value_as_number = c(21, 48)*7,
        score = 0.162,
        group_hierarchy = 6L
      ),
      list(
        label = "daily_zero_or_low",
        score = 0,
        group_hierarchy = 9L
      )
    ),
    group_name = "alcohol"
  ),
  list(
    type = "concept",
    concept_set = "previous_harmful_or_high_alcohol",
    lookback_days = 5 * 365,
    score = 0.162,
    group_name = "alcohol",
    group_hierarchy = 4L
  ),
  list(
    type = "concept",
    concept_set = "zero_or_low_alcohol",
    lookback_days = 5 * 365,
    score = 0,
    group_name = "alcohol",
    group_hierarchy = 7L
  ),
  list(
    type = "baseline",
    label = "alcohol_missing",
    score = 0.016,
    group_name = "alcohol",
    group_hierarchy = 10L
  ),
  list(
    type = "concept",
    concept_set = "atrial_fibrilation",
    lookback_days = Inf,
    score = 0.015,
    group_name = "atrial_fibrilation"
  ),
  list(
    type = "concept_with_requirements",
    concept_set = "atrial_fibrilation_old",
    lookback_days = Inf,
    score = 0.015,
    require_age = c(55, Inf),
    group_name = "atrial_fibrilation"
  ),
  list(
    type = "measurement",
    concept_set = "atrial_fibrilation_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "atrial_fibrilation_measurement",
      value_as_number = c(1, Inf),
      score = 0.015
    )),
    group_name = "atrial_fibrilation"
  ),
  list(
    type = "concept",
    concept_set = "underweight",
    lookback_days = Inf,
    score = 0.052,
    group_name = "bmi"
  ),
  list(
    type = "measurement",
    concept_set = "bmi_measurement",
    lookback_days = Inf,
    values = list(
      list(
        label = "bmi_underweight",
        value_as_number = c(0, 18.5),
        score = 0.052
      ),
      list(
        label = "bmi_not_underweight",
        value_as_number = c(18.5, Inf),
        score = 0
      )
    ),
    group_name = "bmi"
  ),
  list(
    type = "concept",
    concept_set = "not_underweight",
    lookback_days = Inf,
    score = 0,
    group_name = "bmi"
  ),
  list(
    type = "baseline",
    label = "bmi_missing",
    score = 0.030,
    group_name = "bmi"
  ),
  list(
    type = "concept",
    concept_set = "cancer",
    lookback_days = Inf,
    score = 0.029
  ),
  list(
    type = "concept",
    concept_set = "copd",
    lookback_days = Inf,
    score = 0.014,
    group_name = "copd"
  ),
  list(
    type = "measurement",
    concept_set = "copd_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "copd_measurement",
      value_as_number = c(1, Inf),
      score = 0.014
    )),
    group_name = "copd"
  ),
  list(
    type = "concept",
    concept_set = "dementia",
    lookback_days = Inf,
    score = 0.049,
    group_name = "cognition"
  ),
  list(
    type = "concept",
    concept_set = "cognitive_impairment",
    lookback_days = Inf,
    score = 0.013,
    group_name = "cognition"
  ),
  list(
    type = "measurement",
    concept_set = "cognitive_impairment_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "cognitive_impairment_measurement",
      value_as_number = c(8, Inf),
      score = 0.013
    )),
    group_name = "cognition"
  ),
  list(
    type = "concept",
    concept_set = "memory_concerns",
    lookback_days = 5 * 365,
    score = 0.014,
    group_name = "cognition"
  ),
  list(
    type = "concept",
    concept_set = "dressing_or_grooming_problems",
    lookback_days = Inf,
    score = 0.006
  ),
  list(
    type = "concept",
    concept_set = "environment_problems",
    lookback_days = Inf,
    score = 0.014
  ),
  list(
    type = "concept_with_requirements",
    concept_set = "falls_long",
    lookback_days = Inf,
    score = 0.074,
    require_age = c(55, Inf),
    group_name = "falls"
  ),
  list(
    type = "concept_with_requirements",
    concept_set = "falls_short",
    lookback_days = 5 * 365,
    score = 0.074,
    require_age = c(55, Inf),
    group_name = "falls"
  ),
  list(
    type = "measurement",
    concept_set = "falls_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "falls_measurement",
      value_as_number = c(1, Inf),
      score = 0.074
    )),
    group_name = "falls"
  ),
  list(
    type = "concept_with_requirements",
    concept_set = "fracture",
    lookback_days = Inf,
    score = 0.009,
    require_age = c(55, Inf)
  ),
  list(
    type = "concept_with_requirements",
    concept_set = "fragility_fracture",
    lookback_days = Inf,
    score = 0.021,
    require_age = c(55, Inf)
  ),
  list(
    type = "concept",
    concept_set = "heart_failure",
    lookback_days = Inf,
    score = 0.013
  ),
  list(
    type = "concept",
    concept_set = "housebound_long",
    lookback_days = Inf,
    score = 0.039,
    group_name = "housebound"
  ),
  list(
    type = "concept_with_requirements",
    concept_set = "housebound_short",
    lookback_days = 5 * 365,
    score = 0.039,
    require_age = c(55, Inf),
    group_name = "housebound"
  ),
  list(
    type = "concept",
    concept_set = "hypotension_long",
    lookback_days = Inf,
    score = 0.022,
    group_name = "hypotension"
  ),
  list(
    type = "concept",
    concept_set = "hypotension_short",
    lookback_days = 5 * 365,
    score = 0.022,
    group_name = "hypotension"
  ),
  list(
    type = "measurement",
    concept_set = "diastolic_presure",
    lookback_days = 5 * 365,
    number_repetitions = 3L,
    values = list(list(
      label = "diastolic_presure",
      value_as_number = c(0, 60),
      score = 0.022
    )),
    group_name = "hypotension"
  ),
  list(
    type = "measurement",
    concept_set = "systolic_presure",
    lookback_days = 5 * 365,
    number_repetitions = 3L,
    values = list(list(
      label = "systolic_presure",
      value_as_number = c(0, 90),
      score = 0.022
    )),
    group_name = "hypotension"
  ),
  list(
    type = "concept",
    concept_set = "liver_problems",
    lookback_days = Inf,
    score = 0.028
  ),
  list(
    type = "concept",
    concept_set = "medication_management_problems",
    lookback_days = Inf,
    score = 0.038
  ),
  list(
    type = "concept",
    concept_set = "mobility_problems",
    lookback_days = Inf,
    score = 0.056
  ),
  list(
    type = "concept",
    concept_set = "motor_neuron_disease",
    lookback_days = Inf,
    score = 0.042
  ),
  list(
    type = "concept",
    concept_set = "palliative_care",
    lookback_days = Inf,
    score = 0.061
  ),
  list(
    type = "concept",
    concept_set = "parkinsonism_tremor",
    lookback_days = Inf,
    score = 0.004
  ),
  list(
    type = "concept",
    concept_set = "peptic_ulcer_disease",
    lookback_days = 5 * 365,
    score = 0.006
  ),
  list(
    type = "concept",
    concept_set = "peripheral_vascular",
    lookback_days = Inf,
    score = 0.003,
    group_name = "peripheral_vascular"
  ),
  list(
    type = "measurement",
    concept_set = "peripheral_vascular_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "peripheral_vascular_measurement",
      value_as_number = c(0, 0.9499),
      score = 0.003
    )),
    group_name = "peripheral_vascular"
  ),
  list(
    type = "polypharmacy",
    overlap = FALSE,
    lookback_days = 90,
    drug_group = "ingredient drug_era",
    values = list(
      list(
        label = "five_to_nine",
        drug_range = c(5, 9),
        score = 0.038
      ),
      list(
        label = "ten_or_more",
        drug_range = c(10, Inf),
        score = 0.060
      )
    )
  ),
  list(
    type = "concept",
    concept_set = "requirement_for_care",
    lookback_days = Inf,
    score = 0.025
  ),
  list(
    type = "concept",
    concept_set = "respiratory_disease_long",
    lookback_days = Inf,
    score = 0.001,
    group_name = "respiratory_disease"
  ),
  list(
    type = "concept",
    concept_set = "respiratory_disease_short",
    lookback_days = 5 * 365,
    score = 0.001,
    group_name = "respiratory_disease"
  ),
  list(
    type = "concept",
    concept_set = "seizures",
    lookback_days = Inf,
    score = 0.003
  ),
  list(
    type = "concept",
    concept_set = "self_harm",
    lookback_days = 5 * 365,
    score = 0.001
  ),
  list(
    type = "concept",
    concept_set = "skin_ulcer",
    lookback_days = Inf,
    score = 0.026,
    group_name = "skin_ulcer"
  ),
  list(
    type = "measurement",
    concept_set = "skin_ulcer_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "skin_ulcer_measurement",
      value_as_number = c(1, Inf),
      score = 0.026
    )),
    group_name = "skin_ulcer"
  ),
  # list(
  #   type = "concept",
  #   concept_set = "current_smoker",
  #   lookback_days = 5 * 365,
  #   score = 0.012,
  #   group_name = "smoke"
  # ),
  list(
    type = "measurement",
    concept_set = "smoker_measurement",
    lookback_days = Inf,
    values = list(
      list(
        label = "smoker_yes",
        value_source_value = "yes",
        score = 0.012
      ),
      list(
        label = "smoker_ex",
        value_source_value = "ex",
        score = 0
      )
    ),
    group_name = "smoke"
  ),
  list(
    type = "concept",
    concept_set = "social_vulnerability_long",
    lookback_days = Inf,
    score = 0.028,
    group_name = "social_vulnerability"
  ),
  list(
    type = "concept",
    concept_set = "social_vulnerability_short",
    lookback_days = 5 * 365,
    score = 0.028,
    group_name = "social_vulnerability"
  ),
  list(
    type = "concept",
    concept_set = "stroke",
    lookback_days = Inf,
    score = 0.013
  ),
  list(
    type = "concept",
    concept_set = "transient_ischaemic_attack",
    lookback_days = Inf,
    score = 0.003
  ),
  list(
    type = "concept",
    concept_set = "weight_loss_long",
    lookback_days = Inf,
    score = 0.023,
    group_name = "weight_loss"
  ),
  list(
    type = "concept",
    concept_set = "weight_loss_short",
    lookback_days = 5 * 365,
    score = 0.023,
    group_name = "weight_loss"
  ),
  list(
    type = "measurement",
    concept_set = "weight_loss_measurement",
    lookback_days = Inf,
    values = list(list(
      label = "weight_loss_measurement",
      value_as_number = c(1, Inf),
      score = 0.023
    )),
    group_name = "weight_loss"
  )
)

## Electronic Multimorbidity Weighted Index ----
emwi <- c(
  amyotrophic_lateral_sclerosis = 7.45,
  anemia = 1.82,
  aneurysm = 1.96,
  angina = 2.20,
  anxiety = 1.29,
  arrhythmias = 1.33,
  asthma = 1.62,
  automated_implantable_cardioverter_defibrillator = 1.57,
  barretts_esophagus = 0.284,
  bladdercancer = 0.99,
  blood_cancers = 1.32,
  breastcancer = 0.886,
  calculus = 0.291,
  cataract = 0.288,
  cerebrovascular_disease = 3.79,
  cervical_cancer = 0.723,
  chronic_kidney_disease = 3.98,
  chronic_obstructive_pulmonary_disease = 4.32,
  cirrhosis_liver = 4.30,
  colon_polyp = 0.010,
  colorectal_cancer = 1.18,
  congestive_heart_failure = 4.77,
  cabg = 0.724,
  cad = 1.73,
  dementia = 6.10,
  depression = 1.29,
  diabetes = 2.67,
  disc_disorders = 3.27,
  diverticulosis = 0.624,
  dysmenorrhea = 0.142,
  hyperlipidemia = 0.343,
  endometriosis = 0.142,
  ed = 1.22,
  gallstones = 0.929,
  glaucoma = 0.427,
  gout = 1.34,
  hepatitis = 0.293,
  hypertension = 1.53,
  hipfrac = 3.56,
  hip_replacement_surgery = 3.55,
  hiv = 2.91,
  hyperthyroid = 0.149,
  hypothyroid = 0.808,
  ibd = 1.07,
  cystitis = 0.879,
  knee_replacement_surgery = 9.11,
  liver_cancer = 1.76,
  lungcancer = 6.25,
  macular_degeneration = 0.564,
  migraine = 0.614,
  ms = 10.6,
  mi = 1.73,
  osteoarthritis = 3.52,
  osteoporosis = 0.997,
  othercancers = 1.76,
  other_neuro_disorders = 3.79,
  ovariancancer = 1.87,
  pancreatitis = 0.675,
  paralytic_syndrome = 8.135,
  parkinson = 8.82,
  pcos = 0.640,
  pad = 3.25,
  pms = 0.412,
  prostatecancer = 0.402,
  restless_legs = 2.23,
  rheumatoid_arthritis = 3.79,
  seizure = 0.841,
  substanceuse = 1.37,
  sle = 3.02,
  transient_ischemic_attack = 1.24,
  ulcer = 1.08,
  uterinecancer = 0.753,
  fibroids = 0.029,
  valvularheartdis = 0.416,
  venous_thromboembolism = 1.98,
  vertebralfrac = 2.07
)
indexDefinitions$electronic_multimorbidity_weighted_index <- emwi |>
  purrr::imap(\(pt, cs) {
    list(
      type = "concept",
      concept_set = cs,
      follow_up = Inf,
      score = pt
    )
  })

# Internal concepts ----
requiredConcepts <- purrr::map(indexDefinitions, getNeededConcepts)
cdm <- omock::mockCdmFromDataset(datasetName = "delphi-100k")
internalConcepts <- list()

## Charlson Index concepts ----
internalConcepts$charlson <- readr::read_csv(
  file = here::here("data-raw", "concepts", "charlson.csv"),
  col_types = c(concept_id = "i", codelist_name = "c", concept_name = "c", vocabulary_id = "c")
) |>
  dplyr::select("codelist_name", "concept_id")

## Updated Charlson Index concepts ----
internalConcepts$updated_charlson <- internalConcepts$charlson |>
  dplyr::filter(.data$codelist_name %in% .env$requiredConcepts$updated_charlson)

## Hospital Frailty Risk Score ----
internalConcepts$hospital_frailty_risk_score <- list.files(
  path = here::here("data-raw", "concepts", "hfrs"),
  full.names = TRUE
) |>
  rlang::set_names() |>
  purrr::map(\(x) readr::read_csv(file = x, col_types = c(concept_id = "i"))) |>
  dplyr::bind_rows(.id = "icd10_code") |>
  dplyr::mutate(icd10_code = toupper(substr(basename(.data$icd10_code), 6, 8))) |>
  dplyr::left_join(
    hfrsData |>
      dplyr::select("codelist_name" = "concept_set", "icd10_code"),
    by = "icd10_code"
  ) |>
  dplyr::select("codelist_name", "concept_id")

## Body Mass Index ----
internalConcepts$body_mass_index <- here::here("data-raw", "concepts", "bmi.csv") |>
  omopgenerics::importCodelist() |>
  dplyr::as_tibble()

## Electronic Frailty Index ----
internalConcepts$electronic_frailty_index <- list.files(
  path = here::here("data-raw", "concepts", "efi"),
  full.names = TRUE
) |>
  omopgenerics::importConceptSetExpression() |>
  CodelistGenerator::asCodelist(cdm = cdm) |>
  dplyr::as_tibble() |>
  dplyr::mutate(codelist_name = stringr::str_remove(string = .data$codelist_name, pattern = "^efi_"))

## Electronic Frailty Index 2 ----
internalConcepts$electronic_frailty_index_2 <- list.files(
  path = here::here("data-raw", "concepts", "efi2"),
  full.names = TRUE
) |>
  omopgenerics::importConceptSetExpression() |>
  CodelistGenerator::asCodelist(cdm = cdm) |>
  dplyr::as_tibble()

## Prepare internal concepts ----
internalConcepts <- internalConcepts |>
  dplyr::bind_rows(.id = "index") |>
  dplyr::select("index", "codelist_name", "concept_id") |>
  dplyr::arrange(.data$index, .data$codelist_name, .data$concept_id) |>
  dplyr::left_join(
    cdm$concept |>
      dplyr::select(
        "concept_id", "concept_name", "domain_id", "vocabulary_id",
        "concept_code"
      ),
    by = "concept_id"
  )
# check if any name is not present
x <- internalConcepts |>
  dplyr::filter(is.na(.data$concept_name))
if (nrow(x) > 0) {
  cli::cli_abort(c(x = "There are concepts that are not present in cdm."))
}
# check missing definitions
# check extra definitions

# Save canonical definitions and internal concepts
usethis::use_data(
  indexDefinitions, internalConcepts, internal = TRUE, overwrite = TRUE
)
