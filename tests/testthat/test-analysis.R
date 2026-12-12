# Small bases, comparisons, indices, several grouping variables, and
# identifiers refused as filters or groups. Adapted from ceo-mcp.

test_that("estimates on small bases are flagged or suppressed", {
  ds <- survey_ds()
  res <- svy_crosstab(ds, "P1", "PROV", drop_dk_na = TRUE)
  cells <- function(j) lapply(res$rows, function(r) r$cells[[j]])
  expect_null(cells(1)[[1]]$low_base)
  expect_false(is.null(cells(1)[[1]]$n_effective))
  expect_true(cells(2)[[1]]$low_base)
  expect_null(cells(3)[[1]]$percent)
  expect_match(cells(3)[[1]]$suppressed, "below 10")
  expect_match(res$method$small_base_rule, "under 50")

  res <- svy_frequencies(ds, "P1", filters = "PROV=25")
  expect_true(all(vapply(res$rows, function(r) is.null(r$percent), logical(1))))
  expect_true(all(vapply(res$rows, function(r) r$n_unweighted >= 0, logical(1))))

  res <- svy_mean(ds, "A", by = "PROV")
  expect_true(res$groups[[2]]$low_base)
  expect_null(res$groups[[3]]$mean)

  withr::local_envvar(CIS_MCP_MIN_BASE = "10", CIS_MCP_SUPPRESS_BASE = "3")
  res <- svy_mean(ds, "A", by = "PROV")
  expect_null(res$groups[[2]]$low_base)
  expect_true(res$groups[[3]]$low_base)
})

test_that("effective sample size is the base over the design effect", {
  res <- svy_frequencies(survey_ds(), "P1")
  row <- res$rows[[1]]
  expect_equal(row$n_effective, round(res$method$base_unweighted / row$deff, 1), tolerance = 0.2)
})

test_that("differences in proportions between groups are tested", {
  data <- make_survey_data()
  ds <- survey_ds(data)
  res <- svy_compare(ds, "P1", "SEXO", codes = 1, drop_dk_na = TRUE)
  share <- function(sex) {
    keep <- codes(data$SEXO) == sex & codes(data$P1) < 98
    100 * sum(codes(data$PESO)[keep & codes(data$P1) == 1]) / sum(codes(data$PESO)[keep])
  }
  expect_equal(res$groups[[1]]$estimate, round(share(1), 2))
  expect_equal(res$groups[[2]]$estimate, round(share(2), 2))
  d <- res$differences[[1]]
  expect_equal(d$difference, round(share(2) - share(1), 2), tolerance = 0.02)
  expect_true(d$ci_low < d$difference && d$difference < d$ci_high)
  expect_true(d$p_value > 0 && d$p_value <= 1)
  expect_equal(res$statistic, "percentage")

  res <- svy_compare(ds, "P1", "EDADGR", codes = "1,2", reference = 3)
  expect_equal(vapply(res$differences, `[[`, numeric(1), "reference"), c(3, 3))
  expect_false(is.null(res$equal_groups_test$p_value))
  res <- svy_compare(ds, "P1", "EDADGR", codes = 1, groups = "1,3")
  expect_length(res$groups, 2)
})

test_that("differences in means between groups are tested", {
  data <- make_survey_data()
  res <- svy_compare(survey_ds(data), "A", "SEXO", statistic = "mean")
  a <- codes(data$A)
  m <- function(sex) weighted.mean(a[codes(data$SEXO) == sex], codes(data$PESO)[codes(data$SEXO) == sex])
  expect_equal(res$differences[[1]]$difference, round(m(2) - m(1), 4), tolerance = 1e-3)
  expect_error(svy_compare(survey_ds(data), "B", "SEXO", statistic = "mean", drop_dk_na = FALSE), "98")
})

test_that("comparisons are refused when they cannot be made", {
  ds <- survey_ds()
  expect_error(svy_compare(ds, "P1", "SEXO"), "category codes")
  expect_error(svy_compare(ds, "P1", "SEXO", codes = 1, groups = "1"), "Only one group")
  expect_error(svy_compare(ds, "P1", "SEXO", codes = 1, reference = 5), "reference group")
  expect_error(svy_compare(ds, "P1", "SEXO", codes = "x"), "numeric codes")
})

test_that("an index averages items per person after their own exclusions", {
  data <- make_survey_data()
  ds <- survey_ds(data)
  res <- svy_mean(ds, index = list(variables = c("A", "B"), min_valid = 1, name = "IDX"))
  a <- codes(data$A)
  b <- codes(data$B)
  b[b == 98] <- NA
  score <- rowMeans(cbind(a, b), na.rm = TRUE)
  expect_equal(res$overall$mean, round(weighted.mean(score, codes(data$PESO)), 4))
  expect_equal(res$overall$n_unweighted, nrow(data))
  expect_equal(res$method$index$min_valid, 1)
  expect_equal(res$variable$name, "IDX")

  # Requiring every item drops people missing one.
  res <- svy_mean(ds, index = list(variables = c("A", "B")))
  expect_equal(res$overall$n_unweighted, sum(!is.na(b)))

  # Reversed items are mirrored within their scale.
  res <- svy_mean(ds, index = list(variables = c("A", "B"), reverse = "B"))
  score <- rowMeans(cbind(a, 10 - b))
  ok <- !is.na(score)
  expect_equal(res$overall$mean, round(weighted.mean(score[ok], codes(data$PESO)[ok]), 4))
  expect_true(res$method$index$items[[2]]$reversed)

  # And can be summarised by groups.
  res <- svy_mean(ds, index = list(variables = c("A", "B")), by = "SEXO")
  expect_length(res$groups, 2)

  expect_error(svy_mean(ds, index = list(variables = "A")), "at least two")
  expect_error(svy_mean(ds, index = list(variables = c("A", "B"), reverse = "P1")), "among the index")
  expect_error(svy_mean(ds, index = list(variables = c("A", "B"), min_valid = 3)), "min_valid")
  expect_error(svy_mean(ds, index = list(variables = c("A", "B")), drop_dk_na = FALSE), "98")
})

test_that("means can be grouped by several variables", {
  data <- make_survey_data()
  res <- svy_mean(survey_ds(data), "A", by = "SEXO, EDADGR")
  expect_length(res$groups, 6)
  expect_length(res$by, 2)
  first <- res$groups[[1]]
  expect_equal(first$codes$SEXO, 1)
  expect_equal(first$codes$EDADGR, 1)
  expect_equal(first$label, "Hombre · 18-34")
  keep <- codes(data$SEXO) == 1 & codes(data$EDADGR) == 1
  expect_equal(first$mean, round(weighted.mean(codes(data$A)[keep], codes(data$PESO)[keep]), 4))
  expect_false(is.null(res$equal_means_test))
  expect_error(svy_mean(survey_ds(data), "A", by = "A"), "cannot also be")
  expect_error(svy_mean(survey_ds(data), "A", by = "SEXO,EDADGR,PROV,P1"), "at most three")
})

test_that("identifiers are refused as filters or groups", {
  data <- make_survey_data()
  data$CUES <- seq_len(nrow(data)) * 1
  ds <- survey_ds(data)
  expect_error(svy_frequencies(ds, "P1", filters = "CUES=1"), "identifies respondents")
  expect_error(svy_mean(ds, "A", by = "CUES"), "identifies respondents")
})

test_that("studies in a pooled file are compared as independent samples", {
  data <- make_survey_data()
  data$ESTU <- rep(c(3001, 3002), length.out = nrow(data))
  ds <- as_cis_dataset(data, "acumulado", "Prueba", merged = TRUE)
  res <- svy_compare(ds, "A", "ESTU", statistic = "mean")
  expect_match(res$method$comparison, "independent")
  m <- function(s) weighted.mean(codes(data$A)[data$ESTU == s], codes(data$PESO)[data$ESTU == s])
  expect_equal(res$differences[[1]]$difference, round(m(3002) - m(3001), 4), tolerance = 1e-3)
  expect_match(res$source_note, "fichero conjunto acumulado")
})
