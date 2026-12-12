# Microdata are downloaded only after the user accepts the CIS's conditions,
# and never past a challenge. No test contacts the CIS.

# --------------------------------------------------------- reuse conditions

test_that("nothing is requested before the conditions are accepted", {
  cis <- local_fake_cis()
  expect_false(terms_accepted())
  expect_error(load_study("9999"), "^BLOCKED.*accept_cis_terms\\(\\).*Do not run it for them.*CIS_MCP_DATA_DIR")
  expect_length(cis$requests, 0)
})

test_that("the conditions are accepted once, on record, and can be withdrawn", {
  local_fake_cis()
  shown <- paste(accept(), collapse = "\n")
  expect_match(shown, "Origen de los datos")
  expect_match(shown, "will not have your address")
  expect_match(shown, TERMS_URL, fixed = TRUE)
  expect_true(terms_accepted())
  record <- jsonlite::fromJSON(terms_file())
  expect_named(record, c("version", "url", "accepted_at"))
  expect_true(revoke_cis_terms())
  expect_false(terms_accepted())
})

test_that("acceptance must be explicit", {
  local_fake_cis()
  skip_if(interactive())
  utils::capture.output({
    expect_error(accept_cis_terms(), "interactive")
    expect_false(accept_cis_terms(FALSE))
    expect_false(accept_cis_terms("yes"))
    expect_false(accept_cis_terms(NA))
  })
  expect_false(terms_accepted())
})

test_that("new conditions, or a damaged record, need a new acceptance", {
  local_fake_cis()
  accept()
  local_mocked_bindings(TERMS_VERSION = "2099-01")
  expect_false(terms_accepted())
  writeLines("{broken", terms_file())
  expect_false(terms_accepted())
})

# ------------------------------------------------------------------ download

test_that("the file is found on the study's page, downloaded once and cited", {
  cis <- local_fake_cis()
  accept()
  ds <- load_study("CIS 9999")
  expect_equal(cis$requests, c(paste0(API_URL, "/surveys/9999"), PAGE_URL, ZIP_URL))
  expect_equal(ds$n_rows, 400)
  expect_equal(ds$title, "Barómetro de prueba")
  res <- svy_frequencies(ds, "P1")
  expect_equal(res$method$file, PAGE_URL)
  expect_equal(res$method$file_name, "MD9999.zip")
  expect_equal(res$method$file_updated, "07/10/2025")
  expect_match(res$source_note, "Barómetro de prueba")
  # Only the .sav and its record are kept.
  expect_setequal(list.files(study_dir("9999"), all.files = TRUE, no.. = TRUE), c("9999.sav", "meta.json"))
  # From memory, then from disk: no more requests.
  expect_identical(load_study("9999"), ds)
  .datasets$items <- list()
  expect_equal(load_study(9999)$n_rows, 400)
  expect_length(cis$requests, 3)
})

test_that("a direct link in the catalogue is used without visiting the page", {
  cis <- local_fake_cis()
  accept()
  cis$documents <- function() list(list(name = "MD9999.zip", description = "Datos", downloadURL = ZIP_URL))
  expect_null(load_study("9999")$updated)
  expect_equal(cis$requests[2], ZIP_URL)
  .datasets$items <- list()
  # A file without an update date is not taken for changed.
  withr::local_envvar(CIS_MCP_MICRODATA_REFRESH = "0")
  expect_null(load_study("9999")$updated)
  expect_length(cis$requests, 3)
})

test_that("studies that do not exist or have no microdata are reported", {
  cis <- local_fake_cis()
  accept()
  expect_error(load_study("1234"), "not in the CIS catalogue")
  cis$documents <- function() list()
  expect_error(load_study("9999"), "publishes no microdata")
  expect_error(load_study("../../etc"), "not a valid CIS study code")
})

test_that("only the study's own file on the CIS's document store is accepted", {
  expect_equal(zip_url_in_page(study_page(), "9999"), ZIP_URL)
  expect_length(zip_url_in_page(study_page(sub("MD9999", "MD19999", ZIP_URL)), "9999"), 0)
  expect_length(zip_url_in_page(study_page(sub("www.cis.es", "www.cis.es.example.com", ZIP_URL, fixed = TRUE)), "9999"), 0)
  expect_length(zip_url_in_page(study_page(sub("/documents/", "/ws/", ZIP_URL)), "9999"), 0)
  # The same file twice, with and without version.
  twice <- paste(study_page(), study_page(sub("[?].*", "", ZIP_URL)))
  expect_equal(zip_url_in_page(twice, "9999"), ZIP_URL)

  cis <- local_fake_cis()
  accept()
  cis$page$text <- "<html>nada</html>"
  expect_error(load_study("9999"), "Found 0 addresses.*prueba-9999")
  cis$page$text <- paste(study_page(), study_page(sub("aaaa", "dddd", ZIP_URL)))
  expect_error(load_study("9999"), "Found 2 addresses")
  cis$page <- list(status = 500, text = "")
  expect_error(load_study("9999"), "HTTP 500")
})

test_that("names with a suffix are the study's own file; other numbers are not", {
  for (name in c("MD9999_A", "MD9999_mod", "MD9999zip", "MD9999b", "md9999")) {
    url <- sub("MD9999", name, ZIP_URL)
    expect_equal(zip_url_in_page(study_page(url), "9999"), url)
    expect_false(is.null(microdata_entry(list(code = "9999", documents = list(list(name = name))))))
  }
  for (name in c("MD99991", "MD19999", "MD9998", "FT9999", "XMD9999")) {
    expect_length(zip_url_in_page(study_page(sub("MD9999", name, ZIP_URL)), "9999"), 0)
    expect_null(microdata_entry(list(code = "9999", documents = list(list(name = name)))))
  }
})

test_that("with several files listed, the one the CIS offers on the page is used", {
  cis <- local_fake_cis()
  accept()
  form <- paste0(PAGE_URL, "?showModal=true")
  cis$documents <- function() {
    list(
      list(name = "MD9998", downloadURL = sub("9999", "9998", ZIP_URL)),
      list(name = "MD9999_A", description = "Última actualización 31/01/2024", downloadURL = form),
      list(name = "MD9999_mod", description = "Última actualización 02/12/2024", downloadURL = form)
    )
  }
  cis$page$text <- study_page(sub("MD9999", "MD9999_mod", ZIP_URL))
  ds <- load_study("9999")
  expect_equal(ds$archive, "MD9999_mod.zip")
  expect_equal(ds$updated, "02/12/2024")
})

test_that("the download stops at a challenge or refusal, with instructions and no retry", {
  stops <- list(
    list(status = 200, text = "<script src=\"/__cis_antibot/x.js\"></script>"),
    list(status = 200, text = "<form><input type='hidden' name='challenge' value='1'></form>"),
    list(status = 403, text = "Forbidden"), list(status = 429, text = ""), list(status = 503, text = "")
  )
  for (page in stops) {
    cis <- local_fake_cis()
    accept()
    cis$page <- page
    expect_error(load_study("9999"), "^BLOCKED.*does not try to get around it.*CIS_MCP_DATA_DIR")
    expect_length(cis$requests, 2)
  }
})

test_that("a challenge in place of the file stops it too, and leaves nothing behind", {
  cis <- local_fake_cis()
  accept()
  writeLines("<html><script src='/__cis_antibot/x.js'></script></html>", cis$file)
  expect_error(load_study("9999"), "does not try to get around it")
  writeLines("<html>Formulario</html>", cis$file)
  expect_error(load_study("9999"), "did not return a ZIP file")
  file.create(cis$file)
  expect_error(load_study("9999"), "did not return a ZIP file")
  expect_length(list.files(study_dir("9999"), all.files = TRUE, no.. = TRUE), 0)
})

test_that("files over the size limit are refused", {
  local_fake_cis()
  accept()
  withr::local_envvar(CIS_MCP_MAX_DOWNLOAD_MB = "0.0001")
  expect_error(load_study("9999"), "exceeds the download limit")
  expect_null(read_meta("9999"))
})

# ------------------------------------------------------------------- updates

test_that("a file the CIS has corrected is downloaded again", {
  cis <- local_fake_cis()
  accept()
  load_study("9999")
  cis$updated <- "01/12/2025"
  make_zip(cis$file <- withr::local_tempfile(fileext = ".zip"), make_survey_data(200))
  expect_equal(load_study("9999")$updated, "07/10/2025")
  withr::local_envvar(CIS_MCP_MICRODATA_REFRESH = "0")
  ds <- load_study("9999")
  expect_equal(ds$updated, "01/12/2025")
  expect_equal(ds$n_rows, 200)
  # Unchanged: checked, not downloaded.
  n <- length(cis$requests)
  load_study("9999")
  expect_length(cis$requests, n + 1)
})

test_that("an old copy is used, saying so, when it cannot be checked or replaced", {
  cis <- local_fake_cis()
  accept()
  load_study("9999")
  withr::local_envvar(CIS_MCP_MICRODATA_REFRESH = "0")
  notes <- function() {
    .datasets$items <- list()
    svy_frequencies(load_study("9999"), "P1")$method$file_notes
  }
  expect_null(notes())
  cis$down <- TRUE
  expect_match(notes(), "Could not check")
  cis$down <- FALSE
  cis$updated <- "01/12/2025"
  cis$page <- list(status = 403, text = "")
  expect_match(notes(), "updated this file on 01/12/2025.*did not let the server through")
  revoke_cis_terms()
  expect_match(notes(), "accept_cis_terms")
})

# ------------------------------------------------- files the user downloaded

test_that("the user's own files are used first, without accepting or asking the CIS", {
  cis <- local_fake_cis()
  dir <- withr::local_tempdir()
  withr::local_envvar(CIS_MCP_DATA_DIR = dir)
  expect_error(load_study("9999"), "^BLOCKED.*accept_cis_terms")
  dir.create(file.path(dir, "barometros"))
  file.copy(cis$file, file.path(dir, "barometros", "MD9999.zip"))
  ds <- load_study("9999")
  expect_equal(ds$n_rows, 400)
  expect_match(ds$notes, "downloaded by the user")
  expect_identical(load_study("9999"), ds)
  haven::write_sav(make_survey_data(90), file.path(dir, "9999_mi_version.sav"))
  expect_equal(load_study("9999")$n_rows, 400)
  haven::write_sav(make_survey_data(150), file.path(dir, "9999.sav"))
  expect_equal(load_study("9999")$n_rows, 150)
  expect_length(cis$requests, 0)
  withr::local_envvar(CIS_MCP_DATA_DIR = file.path(dir, "nada"))
  expect_error(load_study("9999"), "does not exist")
})

test_that("archives without one clear .sav file are refused", {
  dir <- withr::local_tempdir()
  zip <- file.path(dir, "MD1.zip")
  make_zip(zip, sav = c("a.sav", "b.sav"))
  expect_error(extract_sav(zip, dir), "more than one .sav.*a.sav, b.sav")
  zip <- file.path(dir, "MD2.zip")
  make_zip(zip, sav = character(), others = "leeme.txt")
  expect_error(extract_sav(zip, dir), "no .sav file.*leeme.txt")
  writeLines("no es un zip", file.path(dir, "MD3.zip"))
  expect_error(extract_sav(file.path(dir, "MD3.zip"), dir), "not a readable ZIP")
})

test_that("members are extracted by their base name, inside the target folder", {
  root <- withr::local_tempdir()
  target <- file.path(root, "a", "b")
  for (name in c("sub/9999.sav", "../../9999.sav", "/9999.sav")) {
    out <- extract_sav(make_zip(file.path(root, "x.zip"), sav = name), target)
    expect_equal(normalizePath(out), normalizePath(file.path(target, "9999.sav")))
    expect_false(file.exists(file.path(root, "9999.sav")))
    unlink(target, recursive = TRUE)
  }
})

test_that("a small archive that declares a huge file is not extracted", {
  zip <- withr::local_tempfile(fileext = ".zip")
  make_zip(zip)
  withr::local_envvar(CIS_MCP_MAX_DOWNLOAD_MB = "0.001")
  expect_error(extract_sav(zip, withr::local_tempdir()), "too large to extract")
})

test_that("the memory cache keeps the most recent studies", {
  dir <- withr::local_tempdir()
  local_fake_cis()
  withr::local_envvar(CIS_MCP_DATA_DIR = dir, CIS_MCP_MAX_DATASETS = "2")
  for (code in 1:3) {
    haven::write_sav(make_survey_data(50), file.path(dir, paste0(code, ".sav")))
    load_study(code)
  }
  expect_named(.datasets$items, c("3", "2"))
  load_study(2)
  expect_named(.datasets$items, c("2", "3"))
})

test_that("microdata with an accented name in the old Windows encoding are extracted", {
  name <- rawToChar(c(charToRaw("Andaluc"), as.raw(0xa1), charToRaw("a.sav")))
  zip <- withr::local_tempfile(fileext = ".zip")
  write_zip(zip, stats::setNames(list(sav_bytes(), charToRaw("x")), c(name, "leame.txt")))
  path <- extract_sav(zip, withr::local_tempdir())
  expect_equal(basename(path), "Andaluc_a.sav")
  expect_equal(nrow(haven::read_sav(path)), nrow(make_survey_data()))
})
