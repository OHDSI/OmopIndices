test_that("components group concepts with the same requirements", {
  definition <- list(
    list(type = "concept", concept_set = "a", lookback_days = 365),
    list(type = "concept", concept_set = "b", lookback_days = 365),
    list(type = "concept", concept_set = "c", lookback_days = Inf),
    list(type = "concept_with_requirements", concept_set = "d",
         lookback_days = 365, require_age = c(18, Inf)),
    list(type = "concept_with_requirements", concept_set = "e",
         lookback_days = 365, require_age = c(18, Inf)),
    list(type = "concept_with_requirements", concept_set = "f",
         lookback_days = 365, require_age = c(65, Inf)),
    list(type = "measurement", concept_set = "g", lookback_days = 365)
  )

  components <- getComponents(definition)
  expect_length(unique(purrr::map_chr(components, "tmp_name")), length(components))
  components <- purrr::map(components, \(x) {
    x$tmp_name <- NULL
    x
  })
  expect_equal(components, list(
    list(type = "concept", concept_set = c("a", "b"), lookback_days = 365),
    list(type = "concept", concept_set = "c", lookback_days = Inf),
    list(type = "concept_with_requirements", concept_set = c("d", "e"),
         lookback_days = 365, require_age = c(18, Inf)),
    list(type = "concept_with_requirements", concept_set = "f",
         lookback_days = 365, require_age = c(65, Inf)),
    list(type = "measurement", concept_set = "g", lookback_days = 365)
  ))
})

test_that("score table keeps definition order within groups", {
  definition <- list(
    list(type = "concept", concept_set = "a", group_name = "conditions", score = 2),
    list(type = "concept", concept_set = "b", group_name = "conditions", score = 1),
    list(type = "measurement", concept_set = "measure", values = list(
      list(label = "first", score = 3),
      list(label = "second", score = 4),
      list(label = "other", group_name = "other_group", score = 5)
    )),
    list(type = "measurement", concept_set = "raw", score = "value")
  )

  expect_equal(getScoreTable(definition), dplyr::tibble(
    concept_set = c("a", "b", "first", "second", "other"),
    group_name = c("conditions", "conditions", "group_003", "group_003", "other_group"),
    score = c(2, 1, 3, 4, 5),
    group_hierarchy = c(1L, 2L, 1L, 2L, 1L)
  ))

  definition[[4]] <- list(type = "age_group", values = list(
    list(label = "first", score = 1)
  ))
  expect_error(getScoreTable(definition), "Score-table names must be unique.*first")
  definition[[4]]$values[[1]]$label <- "a"
  expect_error(getScoreTable(definition), "Score-table names must be unique.*a")
  definition[[4]] <- list(type = "concept", concept_set = "a", score = 1)
  expect_error(getScoreTable(definition), "Score-table names must be unique.*a")
})

test_that("needed concepts include measurement value and unit concept sets", {
  definition <- list(
    list(type = "concept", concept_set = "condition"),
    list(type = "concept_with_requirements", concept_set = "condition"),
    list(type = "measurement", concept_set = "measure", unit_concept_id = "raw_units",
         values = list(
           list(value_as_concept_id = "value_set", unit_concept_id = "band_units"),
           list(value_as_concept_id = "value_set")
         )),
    list(type = "age_group")
  )

  expect_identical(
    getNeededConcepts(definition),
    c("band_units", "condition", "measure", "raw_units", "value_set")
  )
})

test_that("group hierarchy is not used as a group name", {
  definition <- list(list(
    type = "concept", concept_set = "condition", group_hierarchy = 1L, score = 1
  ))
  expect_equal(getScoreTable(definition)$group_name, "group_001")
})

test_that("score table accepts explicit hierarchy within a group", {
  definition <- list(
    list(type = "concept", concept_set = "condition", group_name = "combined",
         group_hierarchy = 2L, score = 2),
    list(type = "measurement", concept_set = "measure", group_name = "combined", values = list(
      list(label = "first", group_hierarchy = 1L, score = 1),
      list(label = "last", group_hierarchy = 3L, score = 3)
    )),
    list(type = "baseline", label = "missing", group_name = "combined",
         group_hierarchy = 4L, score = 0),
    list(type = "concept", concept_set = "independent", score = 1)
  )
  scores <- getScoreTable(definition)
  expect_equal(scores$concept_set, c("first", "condition", "last", "missing", "independent"))
  expect_equal(scores$group_hierarchy, c(1L, 2L, 3L, 4L, 1L))

  # Unspecified hierarchy comes after explicitly ranked scores.
  definition[[1]]$group_hierarchy <- NULL
  expect_equal(getScoreTable(definition)$concept_set,
               c("first", "last", "missing", "condition", "independent"))

  # Tied hierarchy values keep definition order.
  definition[[1]]$group_hierarchy <- 1L
  expect_equal(getScoreTable(definition)$concept_set,
               c("condition", "first", "last", "missing", "independent"))
})
