multiple_data <- function(labels = c("Primer problema", "Segundo problema", "Tercer problema")) {
  categories <- c("Paro" = 1, "Vivienda" = 2, "Sanidad" = 3, "N.S." = 98, "N.C." = 99)
  answer <- function(x, label) haven::labelled_spss(x, labels = categories, label = label)
  n <- 20
  data.frame(
    PROB1 = answer(rep(c(1, 1, 2, 98, 3), n), labels[1]),
    PROB2 = answer(rep(c(2, 99, 1, 99, 3), n), labels[2]),
    PROB3 = answer(rep(c(3, 99, NA, 99, 99), n), labels[3]),
    SEXO = haven::labelled_spss(rep(1:2, length.out = 5 * n) * 1, labels = c(Hombre = 1, Mujer = 2)),
    PESO = haven::labelled_spss(rep(c(0.5, 1.5, 1, 1, 1), n), label = "Ponderación")
  )
}

VARS <- c("PROB1", "PROB2", "PROB3")
percents <- function(res) {
  stats::setNames(vapply(res$rows, `[[`, numeric(1), "percent"), vapply(res$rows, `[[`, character(1), "label"))
}

test_that("each person counts once for each answer given in any of the variables", {
  ds <- survey_ds(multiple_data())
  res <- svy_multiple(ds, VARS, weight = "none")
  # "N.C." in the second and third variables is not a non-answer.
  expect_equal(percents(res), c(Paro = 60, Vivienda = 40, Sanidad = 40, "N.S." = 20))
  expect_equal(res$method$base_unweighted, 100)
  weighted <- svy_multiple(ds, VARS)
  expect_equal(percents(weighted), c(Paro = 60, Vivienda = 30, Sanidad = 30, "N.S." = 20))
  expect_equal(weighted$method$weight, "PESO")
  expect_match(weighted$note, "more than 100")
})

test_that("the estimate and its interval agree with an indicator made by hand", {
  data <- multiple_data()
  data$PARO <- haven::labelled_spss(as.numeric(codes(data$PROB1) == 1 | codes(data$PROB2) == 1), labels = c(No = 0, "Sí" = 1))
  ds <- survey_ds(data)
  by_hand <- svy_frequencies(ds, "PARO")$rows[[2]]
  row <- Filter(function(r) r$label == "Paro", svy_multiple(ds, VARS)$rows)[[1]]
  for (field in c("percent", "se", "ci_low", "ci_high", "deff", "n_unweighted")) expect_equal(row[[field]], by_hand[[field]], info = field)
})

test_that("filters and exclusions apply to the people, by their first answer", {
  ds <- survey_ds(multiple_data())
  res <- svy_multiple(ds, VARS, drop_dk_na = TRUE, weight = "none")
  expect_equal(res$method$base_unweighted, 80)
  expect_equal(percents(res), c(Paro = 75, Vivienda = 50, Sanidad = 50))
  expect_equal(svy_multiple(ds, VARS, filters = "SEXO=1")$method$base_unweighted, 50)
  withr::local_envvar(CIS_MCP_SUPPRESS_BASE = "1000")
  expect_null(svy_multiple(ds, VARS)$rows[[1]]$percent)
})

test_that("variables that are not answers to the same question are refused", {
  ds <- survey_ds(multiple_data())
  expect_error(svy_multiple(ds, "PROB1"), "two or more variables")
  expect_error(svy_multiple(ds, c("PROB1", "SEXO")), "do not have the same categories")
  expect_error(svy_multiple(ds, c("PROB1", "PESO")), "do not have the same categories")
})

test_that("variables with several answers are recognised by their labels", {
  set <- function(labels, var = "PROB2") answer_set(survey_ds(multiple_data(labels)), var)
  expect_equal(set(c("Primer problema", "Segundo problema", "Tercer problema")), VARS)
  expect_equal(set(rep("Problemas principales de España (3) (ordinal)", 3)), VARS)
  expect_equal(set(rep("Problemas principales de España (3)", 3)), VARS)
  # A battery: the same categories for different things.
  expect_null(set(c("Pedro Sánchez", "Alberto Núñez Feijóo", "Santiago Abascal")))
  expect_null(set(rep("Frecuencia de asistencia", 3)))
  expect_null(answer_set(survey_ds(multiple_data()), "SEXO"))
  note <- svy_frequencies(survey_ds(multiple_data()), "PROB1")$multiple_answers
  expect_equal(note$variables, VARS)
  expect_match(describe_variable(survey_ds(multiple_data()), "PROB1")$multiple_answers$note, "cis_multiple_response")
})
