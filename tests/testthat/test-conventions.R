# Rules about how the CIS codes and labels its files.

# ------------------------------------------------------------- missing values

test_that("don't-know and no-answer labels are recognised", {
  dk <- c(
    "N.S.", "N.C.", "N.S./N.C.", "NS/NC", "NS", "N.S", "(NO LEER) N.S.", "No sabe", "No contesta", "No recuerda",
    "No sabe, no contesta", "No le conoce", "Prefiere no contestar", "N.R."
  )
  expect_equal(is_dk_na_label(dk), rep(TRUE, length(dk)))
  answers <- c(
    "No", "Ninguno", "Nada", "No votó", "No votaría", "Nacional", "Notable", "No trabaja", "Otro partido", "En blanco",
    "No sabía que existiera", "NS Lab", NA
  )
  expect_equal(is_dk_na_label(answers[1:10]), rep(FALSE, 10))
  expect_false(is_dk_na_label(NA))
})

test_that("labels of questions that did not apply are structural", {
  expect_equal(missing_code_type(c("No procede", "N.P.", "No aplicable", "(NO LEER) No procede")), rep("structural", 4))
  expect_true(all(is.na(missing_code_type(c("N.S.", "No", "Procede", NA)))))
})

test_that("'No procede' is always excluded, and N.S. and N.C. on request", {
  data <- make_survey_data()
  v <- codes(data$P2)
  res <- svy_frequencies(survey_ds(data), "P2")
  expect_equal(vapply(res$rows, `[[`, numeric(1), "code"), c(1:5, 98, 99))
  expect_equal(res$method$base_unweighted, sum(v != 96))
  expect_match(res$method$excluded[[1]]$reason, "did not apply")
  res <- svy_frequencies(survey_ds(data), "P2", drop_dk_na = TRUE)
  expect_equal(vapply(res$rows, `[[`, numeric(1), "code"), 1:5)
})

test_that("means leave out non-answers, and refuse them if told to keep them", {
  data <- make_survey_data()
  v <- codes(data$P2)
  ok <- v <= 5
  res <- svy_mean(survey_ds(data), "P2")
  expect_equal(res$overall$mean, round(weighted.mean(v[ok], codes(data$PESO)[ok]), 4))
  expect_error(svy_mean(survey_ds(data), "P2", drop_dk_na = FALSE), "^BLOCKED.*98 \\(N\\.S\\.\\), 99 \\(N\\.C\\.\\)")
})

test_that("means refuse reserved codes even when the label is not recognised", {
  data <- data.frame(
    X = haven::labelled_spss(rep(c(1:10, 97), 10), labels = c("Izquierda" = 1, "Derecha" = 10, "Se niega a situarse" = 97)),
    PESO = 1
  )
  ds <- survey_ds(data)
  expect_error(svy_mean(ds, "X"), "97 \\(Se niega a situarse\\)")
  expect_equal(svy_mean(ds, "X", exclude_codes = "X=97")$overall$mean, 5.5)
  # Unlabelled ones too.
  data$X[1:5] <- 88
  expect_error(svy_mean(survey_ds(data), "X"), "88")
})

test_that("codes above 76 are ordinary values outside short scales", {
  expect_equal(reserved_codes(c(0, 10, 98)), 98)
  expect_length(reserved_codes(c(18, 50, 98)), 0)
  expect_length(reserved_codes(98), 0)
  expect_equal(scale_answers(c("1" = "Mal", "5" = "Bien", "97" = "Otra", "98" = "N.S.")), c(1, 5))
})

# -------------------------------------------------------------------- weights

test_that("a weight with a numeric label for each value is detected", {
  data <- make_survey_data()
  expect_gt(length(attr(data$PESO, "labels")), 100)
  expect_equal(detect_weight(survey_ds(data)), "PESO")
  res <- svy_frequencies(survey_ds(data), "P1")
  expect_equal(res$method$weight, "PESO")
  expect_match(res$method$weight_detection, "automatic, by name and label")
})

test_that("versions of the weight's name are recognised", {
  for (name in c("PESO_V2", "peso2", "PONDERA", "Pond")) {
    data <- make_survey_data()
    names(data)[names(data) == "PESO"] <- name
    expect_equal(detect_weight(survey_ds(data)), name)
  }
})

test_that("body weight is not taken for a sample weight", {
  data <- make_survey_data()
  data$PESO <- structure(round(runif(nrow(data), 50, 100)), label = "¿Cuánto pesa usted?")
  expect_null(detect_weight(survey_ds(data)))
  res <- svy_frequencies(survey_ds(data), "P1")
  expect_equal(res$method$weight, "none (unweighted)")
  expect_match(res$method$weight_note, "technical sheet")
})

test_that("the regional weight is used only for analyses of one region", {
  data <- make_survey_data()
  data$PESOCCAA <- structure(runif(nrow(data), 0.5, 1.5), label = "Ponderación por comunidad autónoma")
  ds <- survey_ds(data)
  expect_equal(svy_frequencies(ds, "P1")$method$weight, "PESO")
  one <- svy_frequencies(ds, "P1", filters = "CCAA=9")
  expect_equal(one$method$weight, "PESOCCAA")
  expect_match(one$method$weight_note, "single region")
  expect_equal(one$method$weight_alternatives[[1]]$name, "PESO")
  expect_equal(svy_frequencies(ds, "P1", filters = "CCAA=1,9")$method$weight, "PESO")
  by <- svy_crosstab(ds, "P1", "CCAA")
  expect_equal(by$method$weight, "PESO")
  expect_match(by$method$weight_note, "national weight is used for every region")
  expect_equal(svy_frequencies(ds, "P1", filters = "CCAA=9", weight = "PESO")$method$weight_detection, "requested")
})

test_that("a province uses its own weight, then that of its community", {
  data <- make_survey_data()
  data$PESOCCAA <- runif(nrow(data), 0.5, 1.5)
  expect_equal(detect_weight(survey_ds(data), list(PROV = 8)), "PESOCCAA")
  data$PESOPROV <- runif(nrow(data), 0.5, 1.5)
  expect_equal(detect_weight(survey_ds(data), list(PROV = 8)), "PESOPROV")
  expect_equal(detect_weight(survey_ds(data), list(CCAA = 9)), "PESOCCAA")
})

test_that("the analysis stops when there is a weight but it cannot be used", {
  broken <- list(
    "text variable" = as.character(runif(400)), "empty" = rep(NA_real_, 400), "negative" = runif(400, -1, 3),
    "same value" = rep(1.2, 400),
    "category labels" = haven::labelled_spss(rep(1:2, 200) * 1, labels = c("Sí" = 1, "No" = 2))
  )
  for (problem in names(broken)) {
    data <- make_survey_data()
    data$PESO <- broken[[problem]]
    attr(data$PESO, "label") <- "Ponderación"
    expect_error(svy_frequencies(survey_ds(data), "P1"), paste0("^BLOCKED.*", problem))
    expect_equal(svy_frequencies(survey_ds(data), "P1", weight = "none")$method$weight, "none (unweighted)")
  }
  # Only a regional weight, for a national estimate.
  data <- make_survey_data()
  names(data)[names(data) == "PESO"] <- "PESOCCAA"
  attr(data$PESOCCAA, "label") <- NULL
  expect_error(svy_frequencies(survey_ds(data), "P1"), "weight for estimates by ccaa")
})

test_that("a weight of 1 for everyone is accepted", {
  data <- make_survey_data()
  data$PESO <- 1
  expect_equal(detect_weight(survey_ds(data)), "PESO")
})

# ------------------------------------------------------------- vote variables

test_that("vote variables carry the notice for their type", {
  ds <- survey_ds()
  expect_match(svy_frequencies(ds, "INTENCIONG")$vote_notice$notice, "not the CIS's vote estimate")
  expect_match(svy_frequencies(ds, "RECUVOTOG")$vote_notice$notice, "recall")
  expect_null(svy_frequencies(ds, "P1")$vote_notice)
  both <- svy_crosstab(ds, "INTENCIONG", "RECUVOTOG")$vote_notice
  expect_equal(both$variables, c("INTENCIONG", "RECUVOTOG"))
  expect_length(both$notice, 2)

  data <- make_survey_data()
  data$VOTOSIMG <- data$INTENCIONG
  data$INTENCIONGALTER <- structure(codes(data$INTENCIONG), label = "Partido alternativo")
  data$X1 <- structure(codes(data$INTENCIONG), label = "Recuerdo de voto en las elecciones generales")
  ds <- survey_ds(data)
  expect_equal(vote_type(ds, "VOTOSIMG"), "sympathy")
  expect_null(vote_type(ds, "INTENCIONGALTER"))
  expect_equal(vote_type(ds, "X1"), "recall")
})

test_that("recoded versions are linked by their label", {
  ds <- survey_ds()
  info <- describe_variable(ds, "INTENCIONG")
  expect_equal(info$recoded_version, "INTENCIONGR")
  expect_match(info$vote_notice, "not the CIS")
  expect_equal(describe_variable(ds, "INTENCIONGR")$raw_version, "INTENCIONG")
  # A name that only happens to end in R.
  data <- make_survey_data()
  data$AR <- data$A
  expect_null(describe_variable(survey_ds(data), "A")$recoded_version)
})

# ---------------------------------------------------------------- attribution

test_that("the source line cites the CIS as it asks, without implying endorsement", {
  ds <- survey_ds()
  ds$updated <- "07/10/2025"
  note <- svy_frequencies(ds, "P1")$source_note
  expect_match(note, "^Origen de los datos: Centro de Investigaciones Sociológicas")
  expect_match(note, "estudio 9999 (Prueba), datos actualizados el 07/10/2025", fixed = TRUE)
  expect_match(note, "ponderado con PESO; n = 400; intervalos de confianza del 95%", fixed = TRUE)
  expect_match(note, "No son cifras oficiales del CIS")
  expect_match(svy_frequencies(ds, "P1", weight = "none")$source_note, "sin ponderar")
  expect_equal(wave_bases(c(1200, 4000)), "n = 1.200–4.000 por estudio")
})

test_that("'No consta' is a non-answer, and the party Nueva Canarias is not", {
  expect_true(is_dk_na_label("No consta"))
  expect_equal(is_dk_na_label(c("NC/CCa", "NC/Abstención", "NC-BC", "NC (Nueva Canarias)", "Nueva Canarias")), rep(FALSE, 5))
  expect_equal(is_dk_na_label(c("NC", "N.C.", "NC/NS", "N.S./No recuerda")), rep(TRUE, 4))
})

test_that("a weight for a part of the sample is used only for that part", {
  data <- make_survey_data()
  data$PESOA <- haven::labelled_spss(ifelse(codes(data$CCAA) == 1, c(0.8, 1.2), NA), label = "Coeficientes de ponderación: muestra Andalucía")
  ds <- survey_ds(data)
  expect_equal(detect_weight(ds), "PESO")
  expect_equal(detect_weight(ds, list(CCAA = 1)), "PESOA")
  expect_equal(detect_weight(ds, list(CCAA = 9)), "PESO")
  data$PESO <- NULL
  expect_error(detect_weight(survey_ds(data)), "PESOA \\(weight for a part of the sample\\)")
})

test_that("the label of a weight decides its scope before its name", {
  expect_equal(weight_scope("pesoprov", "ponderacion nacional"), "national")
  expect_equal(weight_scope("peso", "ponderacion provincial"), "province")
})

test_that("the variable of the study is found whatever its case, or is missing", {
  ds <- function(name) as_cis_dataset(stats::setNames(data.frame(1:2, 1:2), c(name, "P1")), "prueba")
  expect_equal(wave_variable(ds("Estudio")), "Estudio")
  expect_null(wave_variable(ds("OTRA")))
})
