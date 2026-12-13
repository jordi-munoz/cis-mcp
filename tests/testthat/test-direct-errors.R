# Without clusters or strata the standard error comes from a direct formula,
# which must give what the survey package gives.

from_survey <- function(design, x) {
  design <- stats::update(design, .x = x)
  m <- survey::svymean(~.x, design)
  list(mean = unname(stats::coef(m)), se = as.numeric(survey::SE(m)), df = survey::degf(design))
}

# The design of an analysis, and the same one without the mark that allows the
# direct formula.
expect_same_as_survey <- function(design, x) {
  expect_true(design$independent)
  expect_equal(design_mean(design, x), from_survey(design, x), tolerance = 1e-10)
}

test_that("the direct standard error is the one of the survey package", {
  ds <- survey_ds()
  p <- prepare(ds, "A")
  expect_match(p$method$variance, "direct formula")
  expect_same_as_survey(p$design, p$data$A)
  expect_same_as_survey(p$design, as.numeric(p$data$A == 3))
  # All or none of the cases.
  expect_same_as_survey(p$design, rep(1, nrow(p$data)))
  expect_same_as_survey(p$design, rep(0, nrow(p$data)))

  p <- prepare(ds, "A", weight = "none")
  expect_same_as_survey(p$design, p$data$A)
})

test_that("it is the same for a part of the sample", {
  # Excluded answers and filters leave a domain: the size of the whole sample
  # still counts.
  p <- prepare(survey_ds(), "P2", drop_dk_na = TRUE, filters = "PROV=17")
  expect_lt(nrow(p$data), 25)
  expect_equal(p$design$fpc$sampsize[1], 400)
  expect_same_as_survey(p$design, p$data$P2)

  p <- prepare(survey_ds(), c("A", "SEXO"))
  expect_same_as_survey(subset(p$design, SEXO == 2), p$data$A[p$data$SEXO == 2])
})

test_that("cases with a weight of zero count as in the survey package", {
  data <- make_survey_data()
  data$PESO <- replace(codes(data$PESO), 1:40, 0)
  p <- prepare(survey_ds(data), "A", weight = "PESO")
  expect_equal(sum(stats::weights(p$design) == 0), 40)
  expect_same_as_survey(p$design, p$data$A)
  expect_equal(design_mean(p$design, p$data$A)$df, 359)
})

test_that("designs with clusters or strata are left to the survey package", {
  ds <- survey_ds()
  for (args in list(list(cluster = "MUNSEC"), list(strata = "ESTRATO"), list(cluster = "MUNSEC", strata = "ESTRATO"))) {
    p <- do.call(prepare, c(list(ds, "A"), args))
    expect_false(p$design$independent)
    expect_match(p$method$variance, "R survey [0-9]")
    expect_equal(design_mean(p$design, p$data$A), from_survey(p$design, p$data$A))
    # The direct formula would give something else.
    p$design$independent <- TRUE
    expect_false(isTRUE(all.equal(design_mean(p$design, p$data$A)$se, from_survey(p$design, p$data$A)$se)))
  }
})

test_that("a design of unknown origin is left to the survey package", {
  data <- data.frame(y = 1:20, w = rep(c(0.5, 1.5), 10), g = rep(1:5, 4))
  design <- survey::svydesign(ids = ~g, weights = ~w, data = data)
  expect_null(design$independent)
  expect_equal(design_mean(design, data$y), from_survey(design, data$y))
})

test_that("the waves of a panel are left to the survey package", {
  local_mocked_bindings(PANEL_ID_VARIABLES = "ID")
  data <- data.frame(ESTU = rep(c(3001, 3002), each = 50), ID = rep(1:50, 2), ESCALA = rep(0:9, 10), PESO = rep(c(0.8, 1.2), 50))
  p <- prepare(as_cis_dataset(data, "panel", "Panel", merged = TRUE), "ESCALA")
  expect_false(p$design$independent)
})

test_that("the values must be those of the cases in the design", {
  p <- prepare(survey_ds(), "A")
  expect_error(design_mean(p$design, 1:3))
})

test_that("estimates do not use the survey package when they do not need it", {
  ds <- survey_ds()
  local_mocked_bindings(survey_mean = function(...) stop("not needed"))
  expect_no_error(svy_frequencies(ds, "P1"))
  expect_no_error(svy_mean(ds, "A", by = "SEXO"))
  for (percent in c("column", "row", "total")) expect_no_error(svy_crosstab(ds, "P1", "SEXO", percent = percent))
  expect_error(svy_frequencies(ds, "P1", cluster = "MUNSEC"), "not needed")
})
