SCRIPT <- paste(
  "* Encoding: windows-1252.",
  "DATA LIST FILE= 'DA9999' RECORDS=2",
  " /ESTU 1-4 CUES 5-8 CCAA PROV 9-12 P101 TO P103 13-15",
  " /2 NOMBRE 1-5(A) PESO 6-11(3) P2 12-13.",
  "",
  "MISSING VALUES P101 TO P103 (0) P2 (LO THRU 0, 99).",
  "VARIABLE LABELS",
  " CCAA 'Comunidad autónoma' /P101 'Los partidos no son necesarios'+",
  "   ' para la democracia'",
  " /PESO 'Coeficiente'.",
  "VALUE LABELS",
  " ESTU",
  " /CCAA 01'Andalucía' 02 'Aragón'",
  " /P101 TO P103 1 'Sí' 2 \"No\" 8 'D''acuerdo'",
  " /P2 10 'Diez' 10 'Diez (bis)'.",
  "WEIGHT BY PESO.",
  "FREQUENCIES VARIABLES ALL.",
  "EXECUTE.",
  sep = "\r\n"
)

# Two interviews, with two lines each.
RAW_DATA <- paste0(
  "99990001010812 \r\n", "Ana  00150010\r\n",
  "999900020209 -0\r\n", "Jos\xe9   ,52599\r\n", "\x1a"
)

raw_members <- function(script = SCRIPT, data = RAW_DATA) {
  list(DA9999 = charToRaw(data), ES9999 = charToRaw(enc2utf8(script)), "Ft9999.pdf" = charToRaw("x"))
}

test_that("raw data are read with the columns, labels and missing values of the script", {
  zip <- write_zip(withr::local_tempfile(fileext = ".zip"), raw_members())
  path <- extract_sav(zip, withr::local_tempdir())
  expect_equal(basename(path), "9999_from_raw.sav")
  data <- haven::read_sav(path, user_na = TRUE)
  expect_named(data, c("ESTU", "CUES", "CCAA", "PROV", "P101", "P102", "P103", "NOMBRE", "PESO", "P2"))
  expect_equal(codes_of(data$CCAA), c(1, 2))
  expect_equal(codes_of(data$PROV), c(8, 9))
  expect_equal(codes_of(data$P101), c(1, NA))
  # A dash fills the column of a question that was not asked.
  expect_equal(codes_of(data$P102), c(2, NA))
  expect_equal(as.character(data$NOMBRE), c("Ana", "José"))
  # Decimals are implied, unless the number has them.
  expect_equal(codes_of(data$PESO), c(1.5, 0.525))
  expect_equal(attr(data$P101, "label"), "Los partidos no son necesarios para la democracia")
  expect_equal(attr(data$P103, "labels"), c("Sí" = 1, "No" = 2, "D'acuerdo" = 8))
  expect_equal(attr(data$P2, "labels"), c("Diez (bis)" = 10))
  expect_equal(attr(data$P103, "na_values"), 0)
  expect_equal(attr(data$P2, "na_values"), 99)
  expect_equal(attr(data$P2, "na_range"), c(-Inf, 0))
  expect_equal(attr(data$PESO, "label"), "Ponderación. Coeficiente")
})

test_that("a study read from raw data says so and uses the script's weight", {
  dir <- withr::local_tempdir()
  withr::local_envvar(CIS_MCP_DATA_DIR = dir, CIS_MCP_CACHE_DIR = withr::local_tempdir())
  .datasets$items <- list()
  write_zip(file.path(dir, "MD9999.zip"), raw_members())
  ds <- load_study("9999")
  expect_match(ds$notes, "without an SPSS file", all = FALSE)
  expect_equal(detect_weight(ds), "PESO")
})

test_that("raw files in ZIPs of their own are read", {
  inner <- function(name, content) {
    path <- write_zip(withr::local_tempfile(fileext = ".zip"), stats::setNames(list(charToRaw(content)), name))
    readBin(path, "raw", file.size(path))
  }
  zip <- withr::local_tempfile(fileext = ".zip")
  write_zip(zip, list(DA9999.zip = inner("DA9999", RAW_DATA), ES9999.zip = inner("ES9999", enc2utf8(SCRIPT))))
  expect_equal(nrow(haven::read_sav(extract_sav(zip, withr::local_tempdir()))), 2)

  several <- write_zip(withr::local_tempfile(fileext = ".zip"), list(DA9999_a = charToRaw("1"), DA9999_b = charToRaw("2")))
  write_zip(zip, list(DA9999.zip = readBin(several, "raw", file.size(several)), ES9999 = charToRaw(enc2utf8(SCRIPT))))
  expect_error(extract_sav(zip, withr::local_tempdir()), "should have a single file.*DA9999_a, DA9999_b")
  expect_error(
    {
      local_mocked_bindings(max_download_bytes = function() 10)
      extract_sav(zip, withr::local_tempdir())
    },
    "too large"
  )
})

test_that("an archive without both raw files is refused as before", {
  zip <- write_zip(withr::local_tempfile(fileext = ".zip"), raw_members()[c("DA9999", "Ft9999.pdf")])
  expect_error(extract_sav(zip, withr::local_tempdir()), "no .sav file")
})

test_that("instructions that could change the data stop the reading", {
  for (command in c("RECODE P101 (1=2).", "COMPUTE X = 1.", "SELECT IF (P101 = 1).", "IF (P101 = 1) P2 = 3.")) {
    expect_error(parse_spss_script(paste(SCRIPT, command, sep = "\n")), "instruction that the server does not read")
  }
})

test_that("scripts that cannot be made out stop the reading", {
  parse <- function(...) parse_spss_script(paste(..., sep = "\n"))
  data <- "DATA LIST FILE='X' /A 1 B 2-3 C 4(A)."
  expect_equal(parse(data)$columns$name, c("A", "B", "C"))
  expect_error(parse("EXECUTE."), "does not say where the variables are")
  expect_error(parse("DATA LIST FILE='X'."), "does not say where the variables are")
  expect_error(parse("WEIGHT BY A.", data), "does not start with the columns")
  expect_error(parse("DATA LIST FILE='X' /A B 1-3."), "could not make out the columns")
  expect_error(parse("DATA LIST FILE='X' /A 1 B."), "could not make out the columns")
  expect_error(parse("DATA LIST FILE='X' /A 1 A 2."), "could not make out the columns")
  expect_error(parse("DATA LIST FILE='X' /A 1-8(DATE)."), "column format")
  expect_error(parse("DATA LIST FILE='X' /P3 TO P1 1-3."), "could not make out the variables")
  expect_error(parse("DATA LIST FILE='X' /TO P1 1-3."), "could not make out the variables")
  expect_error(parse(data, "WEIGHT BY Z."), "a variable without columns: Z")
  expect_error(parse(data, "MISSING VALUES A TO (0)."), "could not make out the variables")
  expect_error(parse(data, "MISSING VALUES A (0."), "could not make out the missing values")
  expect_error(parse(data, "MISSING VALUES A (X THRU 3)."), "could not make out the missing values")
  expect_error(parse(data, "VALUE LABELS 1 'x'."), "could not make out the value labels")
  expect_error(parse(data, "VALUE LABELS A 1 2 'x'."), "could not make out the value labels.*: A")
  expect_equal(parse(data, "MISSING VALUES ALL (9).")$missing$B, list(values = "9"))
})

test_that("data that do not fit the script stop the reading", {
  read <- function(data) {
    path <- withr::local_tempfile()
    writeBin(charToRaw(data), path)
    read_fixed_columns(path, parse_spss_script("DATA LIST FILE='X' RECORDS=2 /A 1 /B 1."))
  }
  expect_equal(codes_of(read("1\n2\n")$B), 2)
  expect_error(read("1\n2\n3\n"), "3 lines, which do not fit the 2 per interview")
  expect_error(read(""), "0 lines")
  expect_error(read("1\nx\n"), "there is text in B")
})

test_that("labels of text variables are kept", {
  script <- parse_spss_script("DATA LIST FILE='X' /A 1(A).\nVALUE LABELS A 'a' 'Primero' 'b' 'Segundo'.\nMISSING VALUES A ('b').")
  path <- withr::local_tempfile(lines = c("a", "b"))
  x <- read_fixed_columns(path, script)$A
  expect_equal(attr(x, "labels"), c(Primero = "a", Segundo = "b"))
  expect_equal(attr(x, "na_values"), "b")
})

test_that("a file that is too large inside its own ZIP is refused before it is extracted", {
  zip <- write_zip(withr::local_tempfile(fileext = ".zip"), list(DA9999 = charToRaw(strrep("1", 100))))
  local_mocked_bindings(max_download_bytes = function() 50)
  expect_error(raw_in_zip(zip, withr::local_tempdir()), "too large")
})

test_that("a text that does not follow a variable is not a label", {
  script <- parse_spss_script("DATA LIST /P1 1 P2 2.\nVARIABLE LABELS 'Suelto' P1 'Uno' 'Otro' /P2 'Dos'.")
  expect_equal(script$labels, list(P1 = "Uno", P2 = "Dos"))
})
