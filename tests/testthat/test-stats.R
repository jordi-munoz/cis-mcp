# Offline tests on synthetic surveys shaped like CIS files. Estimates are
# compared with direct weighted calculations. Adapted from ceo-mcp.

make_data <- function() {
  set.seed(42)
  n <- 400
  opinion <- sample(c(1, 2, 98, 99), n, replace = TRUE, prob = c(0.45, 0.45, 0.07, 0.03))
  scale <- sample(c(0:10, 98, 99), n, replace = TRUE, prob = c(rep(0.085, 11), 0.04, 0.025))
  scale[1:5] <- 97
  data.frame(
    OPINION = haven::labelled_spss(opinion,
      labels = c("Sí" = 1, "No" = 2, "N.S." = 98, "N.C." = 99),
      label = "¿Está usted de acuerdo?"
    ),
    ESCALA = haven::labelled_spss(scale,
      labels = c("Izquierda" = 0, "Derecha" = 10, "N.S." = 98, "N.C." = 99),
      na_values = 97, label = "Escala de autoubicación ideológica"
    ),
    SEXO = haven::labelled_spss(sample(1:2, n, replace = TRUE) * 1, labels = c("Hombre" = 1, "Mujer" = 2)),
    EDADGR = haven::labelled_spss(sample(1:3, n, replace = TRUE) * 1, labels = c("18-34" = 1, "35-64" = 2, "65+" = 3)),
    PESO = runif(n, 0.5, 1.5),
    # 40 census sections in 4 strata.
    MUNSEC = sprintf("08019%05d", rep(1:40, each = 10)),
    ESTRATO = rep(1:4, each = 100) * 1
  )
}

make_survey <- function() as_cis_dataset(make_data(), "9999", "Encuesta de prueba")

# Three waves; the opinion question was not asked in the second.
make_merged <- function() {
  set.seed(7)
  n <- 300
  estu <- rep(c(1001, 1002, 1003), each = n / 3)
  opinion <- sample(c(1, 2, 98), n, replace = TRUE, prob = c(0.45, 0.45, 0.1))
  opinion[estu == 1002] <- NA
  data.frame(
    PESO = runif(n, 0.5, 1.5),
    ESTU = estu,
    ANYO = rep(c(2024, 2025, 2026), each = n / 3),
    MES = rep(c(3, 7, 11), each = n / 3),
    P1 = haven::labelled_spss(opinion, labels = c("Sí" = 1, "No" = 2, "N.S." = 98))
  )
}

test_that("SPSS files are read lazily, with their metadata", {
  path <- tempfile(fileext = ".sav")
  haven::write_sav(make_data(), path)
  ds <- read_microdata(path, "sav", "9999", "Prueba", "https://example/file.sav")
  expect_equal(ds$n_rows, 400)
  expect_equal(names(ds$loaded), "OPINION")
  expect_equal(variable_label(ds, "ESCALA"), "Escala de autoubicación ideológica")
  res <- svy_mean(ds, "ESCALA")
  expect_setequal(names(ds$loaded), c("OPINION", "ESCALA", "PESO"))
  reasons <- vapply(res$method$excluded, `[[`, character(1), "reason")
  expect_true("declared missing in SPSS file" %in% reasons)
})

test_that("frequencies match the weighted proportions", {
  data <- make_data()
  res <- svy_frequencies(make_survey(), "OPINION")
  v <- codes(data$OPINION)
  expected <- round(100 * tapply(data$PESO, v, sum) / sum(data$PESO), 2)
  expect_equal(vapply(res$rows, `[[`, numeric(1), "percent"), unname(as.numeric(expected)))
  expect_equal(res$method$weight, "PESO")
  expect_equal(res$method$base_unweighted, 400)
  first <- res$rows[[1]]
  expect_true(first$ci_low < first$percent && first$percent < first$ci_high)
  expect_gt(first$se, 0)
})

test_that("don't know and no answer are dropped on request", {
  data <- make_data()
  res <- svy_frequencies(make_survey(), "OPINION", drop_dk_na = TRUE)
  expect_equal(vapply(res$rows, `[[`, numeric(1), "code"), c(1, 2))
  expect_equal(res$method$excluded[[1]]$n, sum(codes(data$OPINION) %in% c(98, 99)))
  expect_equal(sum(vapply(res$rows, `[[`, numeric(1), "percent")), 100, tolerance = 0.02)
})

test_that("weights can be switched off", {
  res <- svy_frequencies(make_survey(), "OPINION", weight = "none")
  expect_equal(res$method$weight, "none (unweighted)")
  expect_equal(res$method$base_weighted, 400)
})

test_that("filters and exclusions are applied and recorded", {
  data <- make_data()
  res <- svy_frequencies(make_survey(), "OPINION", filters = "SEXO=2; EDADGR=1,2", exclude_codes = "OPINION=99")
  keep <- codes(data$SEXO) == 2 & codes(data$EDADGR) %in% c(1, 2)
  expect_equal(res$method$rows_after_filters, sum(keep))
  expect_equal(res$method$base_unweighted, sum(keep & codes(data$OPINION) != 99))
  expect_equal(res$method$filters[[2]]$keep_codes, c(1, 2))
})

test_that("malformed filters are blocked", {
  expect_error(svy_frequencies(make_survey(), "OPINION", filters = "SEXO=mujer"), "^BLOCKED")
})

test_that("unknown variables are blocked with suggestions", {
  expect_error(svy_frequencies(make_survey(), "OPINON"), "Similar names: OPINION")
  expect_equal(resolve_var(make_survey(), "opinion", "row"), "OPINION")
})

test_that("column percentages sum to 100 and the Rao-Scott test is reported", {
  res <- svy_crosstab(make_survey(), "OPINION", "SEXO", drop_dk_na = TRUE)
  for (j in seq_along(res$columns)) {
    total <- sum(vapply(res$rows, function(r) r$cells[[j]]$percent, numeric(1)))
    expect_equal(total, 100, tolerance = 0.02)
  }
  expect_true(res$association$p_value >= 0 && res$association$p_value <= 1)
  expect_equal(sum(vapply(res$columns, `[[`, numeric(1), "base_unweighted")), res$method$base_unweighted)
})

test_that("total percentages sum to 100", {
  res <- svy_crosstab(make_survey(), "OPINION", "SEXO", percent = "total")
  cells <- unlist(lapply(res$rows, function(r) vapply(r$cells, `[[`, numeric(1), "percent")))
  expect_equal(sum(cells), 100, tolerance = 0.05)
})

test_that("means exclude declared missing and don't-know codes", {
  data <- make_data()
  res <- svy_mean(make_survey(), "ESCALA", by = "SEXO")
  v <- codes(data$ESCALA)
  w <- data$PESO
  ok <- v <= 10
  expect_equal(res$overall$mean, round(weighted.mean(v[ok], w[ok]), 4))
  expect_equal(res$overall$n_unweighted, sum(ok))
  reasons <- vapply(res$method$excluded, `[[`, character(1), "reason")
  expect_setequal(reasons, c("declared missing in SPSS file", "don't know / no answer"))
  women <- ok & codes(data$SEXO) == 2
  expect_equal(res$groups[[2]]$mean, round(weighted.mean(v[women], w[women]), 4))
  expect_true(res$groups[[2]]$ci_low < res$groups[[2]]$mean)
  expect_false(is.null(res$equal_means_test$p_value))
})

test_that("trends give one estimate per wave, each with its own design", {
  data <- make_merged()
  ds <- as_cis_dataset(data, "acumulado", "Prueba", merged = TRUE)
  res <- svy_trend(ds, "P1", drop_dk_na = TRUE)
  expect_equal(vapply(res$waves, `[[`, numeric(1), "wave"), c(1001, 1003))
  expect_equal(res$waves_without_data, 1002)
  first <- res$waves[[1]]
  expect_equal(first$anyo, 2024)
  sub <- data[data$ESTU == 1001 & codes(data$P1) %in% 1:2, ]
  expected <- 100 * sum(sub$PESO[codes(sub$P1) == 1]) / sum(sub$PESO)
  expect_equal(first$percent[1], round(expected, 2))
  expect_equal(first$n_unweighted, nrow(sub))
  expect_match(first$design, "weights only")
  expect_match(res$source_note, "por estudio")
  expect_true(all(first$ci_low < first$percent & first$percent < first$ci_high))
})

test_that("trends need a file that pools several studies", {
  expect_error(svy_trend(survey_ds(), "P1"), "^BLOCKED.*single study")
})

test_that("design variables are used only when named", {
  ds <- make_survey()
  auto <- svy_frequencies(ds, "OPINION")
  named <- svy_frequencies(ds, "OPINION", cluster = "MUNSEC", strata = "ESTRATO")
  expect_match(auto$method$design, "weights only")
  expect_match(auto$method$design_note, "approximate")
  expect_match(named$method$design, "clusters: MUNSEC; strata: ESTRATO")
  expect_null(named$method$design_note)
  expect_equal(auto$rows[[1]]$percent, named$rows[[1]]$percent)
  expect_false(isTRUE(all.equal(auto$rows[[1]]$se, named$rows[[1]]$se)))
  expect_error(svy_frequencies(ds, "OPINION", cluster = "NOPE"), "^BLOCKED")
})

test_that("standard errors match the textbook formula and the survey package", {
  data <- make_data()
  y <- as.numeric(codes(data$OPINION) == 1)
  res <- svy_frequencies(make_survey(), "OPINION", weight = "none")
  expect_equal(res$rows[[1]]$se, round(100 * sqrt(mean(y) * (1 - mean(y)) / (length(y) - 1)), 2))
  design <- survey::svydesign(ids = ~1, weights = ~w, data = data.frame(y = y, w = data$PESO))
  res <- svy_frequencies(make_survey(), "OPINION")
  expect_equal(res$rows[[1]]$se, round(100 * as.numeric(survey::SE(survey::svymean(~y, design))), 2))
})

test_that("intervals equal those of svyciprop, with and without a design", {
  data <- make_data()
  data$.y <- as.numeric(codes(data$OPINION) == 99)
  designs <- list(
    survey::svydesign(ids = ~1, weights = ~PESO, data = data),
    survey::svydesign(ids = ~MUNSEC, strata = ~ESTRATO, weights = ~PESO, data = data, nest = TRUE)
  )
  for (design in c(designs, list(subset(designs[[2]], codes(SEXO) == 2)))) {
    for (level in c(0.9, 0.95)) {
      expected <- as.numeric(stats::confint(survey::svyciprop(~.y, design, method = "logit", level = level)))
      res <- proportion(design, "OPINION", 99, level)
      expect_equal(c(res$ci_low, res$ci_high), round(100 * expected, 2))
    }
  }
})

test_that("a crosstab with many empty cells gives the table, and says there is no test", {
  # Thirty parties, each with voters in one region only.
  party <- rep(1:30, each = 10)
  data <- data.frame(
    PARTIDO = haven::labelled_spss(party, labels = stats::setNames(1:30, paste("Partido", 1:30))),
    CCAA = haven::labelled_spss((party - 1) %/% 2 + 1, labels = stats::setNames(1:15, paste("Comunidad", 1:15))),
    PESO = 1
  )
  res <- svy_crosstab(survey_ds(data), "PARTIDO", "CCAA")
  expect_length(res$rows, 30)
  expect_equal(res$rows[[1]]$cells[[1]]$percent, 50)
  expect_null(res$association$p_value)
  expect_match(res$association$note, "too many empty cells")
})

test_that("row percentages sum to 100 in each row", {
  res <- svy_crosstab(make_survey(), "OPINION", "SEXO", percent = "row")
  for (row in res$rows) expect_equal(sum(vapply(row$cells, `[[`, numeric(1), "percent")), 100, tolerance = 0.02)
})

test_that("analyses that make no sense are refused", {
  ds <- make_survey()
  expect_error(svy_crosstab(ds, "SEXO", "SEXO"), "must be different")
  expect_error(svy_compare(ds, "SEXO", "SEXO", codes = 1), "must be different")
  expect_error(svy_mean(ds), "Give the variable")
  expect_error(svy_frequencies(ds, "OPINION", filters = "SEXO=7"), "No cases remain")
})

test_that("cases without a valid weight are dropped and counted", {
  data <- make_data()
  data$PESO[1:4] <- NA
  res <- svy_frequencies(as_cis_dataset(data, "9999"), "OPINION")
  expect_equal(res$method$rows_with_invalid_weight_dropped, 4)
  expect_equal(res$method$base_unweighted, 396)
})

test_that("groups without a label are shown by code, and differences on tiny bases are suppressed", {
  data <- make_data()
  data$GRUPO <- c(rep(1, 200), rep(2, 195), rep(3, 5))
  ds <- as_cis_dataset(data, "9999")
  res <- svy_mean(ds, "ESCALA", by = c("GRUPO", "SEXO"))
  expect_equal(res$groups[[1]]$label, "1 \u00b7 Hombre")
  res <- svy_compare(ds, "OPINION", "GRUPO", codes = 1)
  expect_match(res$differences[[2]]$suppressed, "below 10")
})

test_that("an index of unlabelled items uses their observed range, and keeps its name free", {
  data <- make_data()
  data$X <- rep(1:5, 80)
  data$Y <- rep(5:1, 80)
  data$INDEX <- 1
  res <- svy_mean(as_cis_dataset(data, "9999"), index = list(variables = c("X", "Y"), reverse = "Y"))
  expect_equal(res$variable$name, "INDEX_")
  expect_equal(res$method$index$items[[2]]$scale, c(1, 5))
  expect_equal(res$overall$mean, round(weighted.mean(data$X, data$PESO), 4))
})

test_that("trends accept another wave variable, chosen waves and filters", {
  data <- make_merged()
  data$SEXO <- rep(1:2, length.out = nrow(data))
  ds <- as_cis_dataset(data, "acumulado", "Prueba", merged = TRUE)
  res <- svy_trend(ds, "P1", filters = "ESTU=1001,1003; SEXO=1", drop_dk_na = TRUE)
  expect_equal(res$method$waves_selected, c(1001, 1003))
  expect_equal(res$method$filters[[1]]$variable, "SEXO")
  expect_length(res$waves, 2)
  by_year <- svy_trend(ds, "P1", wave = "ANYO")
  expect_equal(vapply(by_year$waves, `[[`, numeric(1), "wave"), c(2024, 2026))
  expect_error(svy_trend(ds, "P1", filters = "ESTU=1002"), "in any wave")
  # A wave with very few cases.
  data$P1[data$ESTU == 1001][-(1:5)] <- NA
  res <- svy_trend(as_cis_dataset(data, "acumulado", merged = TRUE), "P1")
  expect_match(res$waves[[1]]$suppressed, "below 10")
  # Errors other than an empty wave are not hidden.
  expect_error(svy_trend(ds, "P1", weight = "NOPE"), "^BLOCKED")
})

test_that("a trend leaves out the year of a wave that does not have it", {
  data <- make_merged()
  wave <- codes_of(data$ESTU)
  data$ANYO[wave == wave[1]] <- NA
  res <- svy_trend(as_cis_dataset(data, "acumulado", merged = TRUE), "P1")
  years <- lapply(res$waves, `[[`, "anyo")
  expect_null(years[[1]])
  # The question was not asked in the second wave, 2025.
  expect_equal(unlist(years), 2026)
})
