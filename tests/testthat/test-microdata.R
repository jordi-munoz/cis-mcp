# Reading SPSS files and describing their variables.

sav_file <- function(data = make_survey_data(), env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".sav", .local_envir = env)
  haven::write_sav(data, path)
  path
}

test_that("reading a file writes nothing to the standard output", {
  path <- sav_file()
  expect_silent(ds <- read_microdata(path, "sav", "9999", "Prueba", NA))
  expect_silent(svy_frequencies(ds, "P1"))
  # The reader's own messages are swallowed, its result and errors are not.
  expect_silent(x <- quiet_read({
    cat("Invalid date string\n")
    42
  }))
  expect_equal(x, 42)
  expect_error(quiet_read(stop("roto")), "roto")
  expect_error(read_microdata(withr::local_tempfile(), "sav", "1", NULL, NA), "^BLOCKED")
  expect_error(read_microdata("x.xls", "xls", "1", NULL, NA), "not supported")
})

test_that("results from a file equal those from the same data in memory", {
  ds <- read_microdata(sav_file(), "sav", "9999", "Prueba", NA)
  expect_equal(svy_mean(ds, "P2", by = "SEXO")$groups, svy_mean(survey_ds(), "P2", by = "SEXO")$groups)
})

test_that("CSV files are read with a note about their lack of labels", {
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv2(data.frame(P1 = 1:3, NOM = "a"), path, row.names = FALSE)
  ds <- read_microdata(path, "csv", "9999", NULL, NA)
  expect_equal(ds$variables, c("P1", "NOM"))
  expect_match(ds$notes, "no variable labels")
  expect_error(svy_frequencies(ds, "NOM"), "text variable")
})

test_that("variables are searched by name, label and value labels", {
  ds <- survey_ds()
  found <- vapply(search_variables(ds, "intencion voto"), `[[`, character(1), "name")
  expect_equal(found, c("INTENCIONG", "INTENCIONGR"))
  expect_length(search_variables(ds, "andalucia"), 0)
  expect_equal(search_variables(ds, "andalucia", include_value_labels = TRUE)[[1]]$name, "CCAA")
  expect_length(search_variables(ds), length(ds$variables))
})

test_that("variable descriptions mark non-answers", {
  info <- describe_variable(survey_ds(), "P2")
  flags <- vapply(info$value_labels, `[[`, logical(1), "dk_na")
  expect_equal(flags, c(rep(FALSE, 6), TRUE, TRUE))
  expect_equal(info$value_labels[[6]]$missing_type, "structural")
  expect_match(info$missing_codes_note, "No procede")
  expect_equal(describe_variable(survey_ds(), "P2", max_labels = 2)$value_labels_truncated, 6)
  info <- describe_variable(survey_ds(), "ESTRATO")
  expect_equal(info$range, c(1, 4))
})

test_that("declared missing ranges are described and excluded", {
  data <- make_survey_data()
  data$R <- haven::labelled_spss(rep(c(1:8), 50), labels = c("Uno" = 1), na_range = c(7, 8))
  ds <- survey_ds(data)
  expect_equal(describe_variable(ds, "R")$declared_missing, list(list(lo = 7, hi = 8)))
  expect_equal(svy_frequencies(ds, "R")$method$base_unweighted, 300)
  expect_equal(svy_frequencies(ds, "R", keep_declared_missing = TRUE)$method$base_unweighted, 400)
})

test_that("text and identifier variables are described as such", {
  data <- make_survey_data()
  data$CUES <- seq_len(nrow(data))
  data$TEXTO <- c("", rep("a", nrow(data) - 1))
  info <- describe_variable(survey_ds(data), "TEXTO")
  expect_equal(info$type, "text")
  expect_equal(info$n_nonmissing, nrow(data) - 1)
  expect_true(describe_variable(survey_ds(data), "CUES")$design_variable)
})

test_that("Stata files are read", {
  path <- withr::local_tempfile(fileext = ".dta")
  haven::write_dta(data.frame(SEXO = c(1, 2, 2), PESO = 1), path)
  expect_equal(read_microdata(path, "dta", "1", NULL, NA)$n_rows, 3)
})

test_that("files in an older encoding are read again as latin1", {
  real <- haven::read_sav
  path <- sav_file()
  local_mocked_bindings(
    read_sav = function(..., encoding = NULL) if (is.null(encoding)) stop("invalid byte") else real(...),
    .package = "haven"
  )
  expect_equal(read_spss_header(path)$encoding, "latin1")
  expect_match(read_microdata(path, "sav", "1", NULL, NA)$notes, "latin1")
})

test_that("scales with labels only at the ends keep their numeric order", {
  labels <- c("0" = "Nada", "10" = "Mucho", "98" = "N.S.")
  expect_equal(sorted_codes(c(98, 5, 10, 0, 3), labels), c(0, 3, 5, 10, 98))
  # With every code labelled, the order is that of the labels.
  expect_equal(sorted_codes(c(1, 2), c("2" = "B", "1" = "A")), c(2, 1))
})

test_that("HTML entities in labels are decoded", {
  data <- data.frame(X = haven::labelled(1, labels = c("300 &euro; o menos" = 1), label = "Ingresos &amp; gastos"))
  ds <- survey_ds(data)
  expect_equal(unname(value_labels(ds, "X")), "300 € o menos")
  expect_equal(variable_label(ds, "X"), "Ingresos & gastos")
})
