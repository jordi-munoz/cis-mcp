# A study in the user's folder, without network.
local_study <- function(data = make_survey_data(), env = parent.frame()) {
  api <- local_fake_api(env)
  .datasets$items <- list()
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(CIS_MCP_DATA_DIR = dir, .local_envir = env)
  haven::write_sav(data, file.path(dir, "3500.sav"))
  api
}

test_that("without accepting the terms, the tools download nothing and say what to do", {
  cis <- local_fake_cis()
  for (res in list(tool_frequencies("9999", "P1"), tool_list_variables("9999"), tool_describe_variables("9999", "P1"))) {
    expect_match(res@error, "^BLOCKED.*accept_cis_terms")
  }
  expect_false(any(grepl("/documents/", cis$requests)))
  expect_match(tool_available_datasets()$automatic_download, "^off.*must not do it")
  accept()
  expect_equal(tool_frequencies("9999", "P1")$method$weight, "PESO")
  expect_match(tool_available_datasets()$automatic_download, "^on")
  expect_equal(tool_available_datasets()$downloaded[[1]]$study, "9999")
})

test_that("variables are listed and described", {
  local_study()
  res <- tool_list_variables("3500", search = "voto", limit = 1)
  expect_equal(res$weights[[1]]$name, "PESO")
  expect_length(res$variables, 1)
  expect_match(res$note, "Only the first 1")
  described <- tool_describe_variables("3500", list("sexo", "SEXOO"))
  expect_equal(described$variables[[1]]$name, "SEXO")
  expect_equal(described$not_found[[1]]$name, "SEXOO")
  expect_true("SEXO" %in% described$not_found[[1]]$similar)
  expect_match(tool_describe_variables("3500", list())@error, "at least one variable")
  data <- make_survey_data()
  data$PESO <- NULL
  local_study(data)
  expect_match(tool_list_variables("3500")$weights_note, "has no weight")
})

test_that("the tools give the same figures as the functions", {
  local_study()
  ds <- load_study("3500")
  same <- function(tool, fun) expect_equal(tool, compact(fun))
  same(tool_frequencies("3500", "P1", filters = "SEXO=2"), svy_frequencies(ds, "P1", filters = "SEXO=2"))
  same(tool_crosstab("3500", "P1", "SEXO", percent = "row"), svy_crosstab(ds, "P1", "SEXO", percent = "row"))
  same(tool_summarize("3500", "A", by = "SEXO"), svy_mean(ds, "A", by = "SEXO"))
  same(
    tool_summarize("3500", "IDX", index_variables = c("A", "B"), index_min_valid = 1),
    svy_mean(ds, index = list(variables = c("A", "B"), min_valid = 1, name = "IDX"))
  )
  same(tool_compare("3500", "P1", "SEXO", codes = "1"), svy_compare(ds, "P1", "SEXO", codes = "1"))
  same(tool_multiple_response("3500", c("A", "B")), svy_multiple(ds, c("A", "B")))
  expect_match(tool_frequencies("3500", "NOPE")@error, "does not exist")
})

test_that("results on vote intention point to the CIS's own estimate", {
  api <- local_study()
  expect_null(tool_frequencies("3500", "INTENCIONG")$vote_notice$cis_estimate)
  .datasets$items <- list()
  api$records$surveys[[2]]$documents <- list(a_document("3500_Estimacion"), a_document("3500_Estimacion_enlace", "html"))
  estimate <- tool_frequencies("3500", "INTENCIONG")$vote_notice$cis_estimate
  expect_equal(vapply(estimate$documents, `[[`, "", "name"), "3500_Estimacion")
  # Not for recall, nor for other variables.
  expect_null(tool_frequencies("3500", "RECUVOTOG")$vote_notice$cis_estimate)
  expect_null(tool_frequencies("3500", "P1")$vote_notice)
  # Without the catalogue the result is given all the same.
  .datasets$items <- list()
  local_mocked_bindings(catalogue_record = function(...) stop("no connection"))
  res <- tool_frequencies("3500", "INTENCIONG")
  expect_null(res$vote_notice$cis_estimate)
  expect_gt(length(res$rows), 1)
})

test_that("the user's files are listed by name", {
  local_study()
  res <- tool_available_datasets()
  expect_equal(res$user_folder$files, "3500.sav")
  withr::local_envvar(CIS_MCP_DATA_DIR = NA)
  expect_match(tool_available_datasets()$user_folder, "not set")
})
