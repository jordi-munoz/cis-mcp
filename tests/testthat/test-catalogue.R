codes <- function(x, field = "code") vapply(x, `[[`, character(1), field)

# -------------------------------------------------------------------- studies

test_that("studies are found by their words or listed by year", {
  api <- local_fake_api()
  res <- search_studies("vivienda")
  expect_equal(codes(res$studies), c("2900", "11"), ignore_attr = TRUE)
  expect_false(res$studies[[1]]$has_microdata)
  expect_null(res$studies[[1]]$found_by)

  newest <- search_studies(order = "newest", year_from = 1960, limit = 2)
  expect_equal(codes(newest$studies), c("3500", "3000"))
  expect_equal(newest$matches, 4)
  expect_true(newest$studies[[2]]$has_microdata)
  expect_equal(newest$studies[[2]]$date, "2013-03-01")
  expect_equal(codes(search_studies("vivienda", order = "oldest")$studies), c("11", "2900"))
  expect_equal(utils::tail(api$bodies, 1)[[1]]$sort, "dateBdeCreated:asc")
})

test_that("study searches say what found each one, and when there is nothing", {
  local_fake_api()
  res <- search_studies("vivienda", "barómetro")
  expect_equal(res$studies[[1]]$found_by, "vivienda")
  expect_match(search_studies("marcianos")$note, "Nothing found")
  expect_error(search_studies(), "Give words")
  expect_error(search_studies("  "), "Give words")
})

test_that("a study's details group its documents by type", {
  api <- local_fake_api()
  api$records$surveys[[1]] <- c(api$records$surveys[[1]], list(
    sampleMinAge = 18, sampleMaxAge = 999, subjectIndexes = list("Partidos"), surveyURL = "https://www.cis.es/estudios/x",
    questions = FAKE_QUESTIONS[1], series = list(list(code = "A.1", title = "Serie "))
  ))
  api$records$surveys[[1]]$documents <- c(
    api$records$surveys[[1]]$documents, list(a_document("cues3000"), a_document("es3000mar"), a_document("es3000mar_Girona"))
  )
  res <- get_study(" 3000 ")
  expect_equal(res$documents, list(questionnaire = "cues3000", results = c("es3000mar", "es3000mar_Girona")))
  expect_equal(res$ages, "18 and over")
  expect_equal(res$microdata[c("published", "on_this_computer")], list(published = TRUE, on_this_computer = FALSE))
  expect_equal(res$questions_in_catalogue, 1)
  expect_equal(res$series, "A.1 Serie")

  api$records$surveys[[1]]$sampleMaxAge <- 65
  expect_equal(get_study("3000")$ages, "18-65")
  expect_null(get_study("3500")$ages)
  expect_error(get_study("4321"), "not in the CIS catalogue")
  expect_error(get_study("abc"), "BLOCKED")
})

test_that("microdata on this computer are recognised", {
  local_fake_api()
  expect_false(has_microdata_here("3000"))
  dir <- withr::local_tempdir()
  withr::local_envvar(CIS_MCP_DATA_DIR = dir)
  writeBin(sav_bytes(), file.path(dir, "3000.sav"))
  expect_true(has_microdata_here("3000"))
})

# ----------------------------------------------------------- list of studies

test_that("the list of studies is read in full once and then topped up", {
  api <- local_fake_api()
  expect_equal(study_list()$code, c("3500", "3000", "2900", "11"))
  expect_equal(study_list()$date[4], "1965-01-01")
  expect_equal(api$count("surveys"), 1)

  # The next day only the newest studies are read, and the others are kept.
  path <- file.path(cache_dir(), "studies.json")
  age <- function(field, days) {
    saved <- jsonlite::fromJSON(path)
    saved[[field]] <- as.character(Sys.Date() - days)
    writeLines(jsonlite::toJSON(saved, auto_unbox = TRUE), path)
  }
  age("updated", 1)
  api$records$surveys <- c(list(a_study("3501", "Nuevo", "2025-02-01")), FAKE_STUDIES[2])
  expect_equal(study_list()$code, c("3501", "3500", "3000", "2900", "11"))
  expect_equal(utils::tail(api$bodies, 1)[[1]]$pageSize, 100)

  # Without connection the saved list is used.
  age("updated", 40)
  age("complete", 40)
  api$down <- TRUE
  expect_equal(nrow(study_list()), 5)
  # After a month it is read again in full.
  api$down <- FALSE
  expect_equal(study_list()$code, c("3501", "3500"))

  unlink(path)
  api$down <- TRUE
  expect_error(study_list(), "Could not reach the CIS")
})

# ------------------------------------------------------------------ questions

test_that("repeated questions are one result, with their dates", {
  local_fake_api()
  res <- search_questions("confianza en los partidos políticos")
  expect_equal(res$returned, 2)
  first <- res$questions[[1]]
  expect_equal(first$studies_found, 2)
  expect_equal(c(first$first_date, first$last_date), c("2013-03-01", "2025-01-03"))
  expect_equal(first$newest_studies[[1]]$study, "3500")
  expect_equal(first$newest_studies[[1]]$study_title, "Barómetro de enero 2025")
  expect_equal(first$wording, "Texto nuevo")
  expect_null(res$note)
})

test_that("a question of an unknown study has no date", {
  local_fake_api()
  res <- compact(search_questions("extranjeros"))
  expect_equal(res$questions[[1]]$newest_studies[[1]], list(question = "7777/0/0001", study = "7777"))
  expect_false("first_date" %in% names(res$questions[[1]]))
})

test_that("question searches warn when they are partial or empty", {
  api <- local_fake_api()
  expect_match(search_questions("marcianos")$note, "Nothing found")
  api$records$questions <- lapply(1:600, function(i) a_question(paste0("3000/0/", i), "Voto"))
  res <- search_questions("voto")
  expect_equal(res$searches[[1]]$read, 500)
  expect_match(res$note, "studies_found is a minimum")
})

test_that("a question whose title is its code shows its text", {
  local_fake_api()
  expect_equal(search_questions("vivienda")$questions[[1]]$title, "¿Tiene usted vivienda en propiedad?")
})

test_that("the questions of one study can be listed and searched", {
  api <- local_fake_api()
  api$records$surveys[[2]]$questions <- FAKE_QUESTIONS[c(4, 2, 3)]
  all <- search_questions(study = "3500")
  expect_equal(codes(all$questions, "question"), paste0("3500/0/000", 1:3))
  expect_equal(all$questions_in_study, 3)
  some <- search_questions("simpatías", "marcianos", study = "3500")
  expect_equal(codes(some$questions, "question"), "3500/0/0003")
  expect_match(search_questions("marcianos", study = "3500")$note, "Call again without query")
  expect_match(search_questions(study = "3000")$note, "no questions for this study")
})

# --------------------------------------------------------------------- series

test_that("series asked more often come first, with a note about the values", {
  api <- local_fake_api()
  res <- search_series("confianza partidos")
  expect_equal(codes(res$series)[1], "A.1.01.01.001")
  expect_equal(res$series[[1]]$sample, "Nacional")
  expect_match(res$values_note, "cannot read the values")
  expect_match(search_series("marcianos")$note, "Nothing found")
})

test_that("a series lists its stages and studies, newest first", {
  api <- local_fake_api()
  studies <- list(a_study("1", "A", "1990-01-01"), a_study("2", "B", "2000-01-01"))
  api$records$series[[1]] <- a_series("A.1.01.01.002", "Confianza", stages = list("Presencial ", "Telefónica"), surveys = studies)
  res <- get_series("a.1.01.01.002")
  expect_equal(res$studies, c("2 2000-01-01 B", "1 1990-01-01 A"))
  expect_equal(res$stages, "Presencial \nTelefónica")
  expect_match(res$stages_note, "way of collecting the data")
  expect_null(res$studies_note)

  api$records$series[[1]]$surveys <- rep(studies, 100)
  expect_match(get_series("A.1.01.01.002")$studies_note, "200 most recent")
  expect_null(get_series("A.1.01.01.001")$stages)
  expect_error(get_series("A.9.99"), "not in the CIS catalogue")
  expect_error(get_series("../surveys/1"), "is not a series code")
})
