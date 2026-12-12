# The core can follow people across waves and use design variables by default.
# No CIS file needs either yet, so both are switched on here with settings.

make_panel <- function() {
  set.seed(5)
  people <- rep(1:200, times = 2)
  base <- people %% 11
  data.frame(
    ESTU = rep(c(3001, 3002), each = 200), ID = people,
    ESCALA = pmin(10, pmax(0, base + sample(-1:1, 400, replace = TRUE))),
    PESO = round(runif(400, 0.5, 1.5), 3)
  )
}

test_that("people interviewed in several waves are one cluster", {
  data <- make_panel()
  independent <- as_cis_dataset(data, "panel", "Panel", merged = TRUE)
  res <- svy_compare(independent, "ESCALA", "ESTU", statistic = "mean")
  expect_match(res$method$comparison, "independent")

  local_mocked_bindings(PANEL_ID_VARIABLES = "ID")
  panel <- as_cis_dataset(data, "panel", "Panel", merged = TRUE)
  res2 <- svy_compare(panel, "ESCALA", "ESTU", statistic = "mean")
  expect_match(res2$method$comparison, "share respondents")
  expect_match(res2$method$design, "clusters: ID \\(panel")
  expect_equal(res$differences[[1]]$difference, res2$differences[[1]]$difference)
  # Answers of the same person are correlated, so change is estimated better.
  expect_lt(res2$differences[[1]]$se, res$differences[[1]]$se)

  # A single study, or people who never repeat, are not a panel.
  expect_null(panel_id(as_cis_dataset(data, "1")))
  data$ID <- seq_len(nrow(data))
  expect_null(panel_id(as_cis_dataset(data, "panel", merged = TRUE)))
})

test_that("default design variables are used when every case has one", {
  local_mocked_bindings(CLUSTER_VARIABLES = "MUNSEC", STRATA_VARIABLES = "ESTRATO")
  data <- make_survey_data()
  auto <- svy_frequencies(survey_ds(data), "P1")
  named <- svy_frequencies(survey_ds(data), "P1", cluster = "MUNSEC", strata = "ESTRATO")
  expect_match(auto$method$design, "clusters: MUNSEC; strata: ESTRATO")
  expect_equal(auto$rows, named$rows)
  expect_match(svy_frequencies(survey_ds(data), "P1", cluster = "none", strata = "none")$method$design, "weights only")

  data$MUNSEC[1:5] <- ""
  expect_error(svy_frequencies(survey_ds(data), "P1", cluster = "MUNSEC"), "missing for 5 analysed cases")
  data$ESTRATO[1:3] <- NA
  expect_match(svy_frequencies(survey_ds(data), "P1")$method$design, "missing for 5 analysed cases")
  merged <- as_cis_dataset(make_survey_data(), "acumulado", merged = TRUE)
  expect_match(svy_frequencies(merged, "P1")$method$design, "within each study \\(ESTU\\)")
})
