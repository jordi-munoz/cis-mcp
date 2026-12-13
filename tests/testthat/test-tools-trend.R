test_that("the trend tool chooses studies by number and year", {
  local_merged()
  res <- tool_trend("ideol", statistic = "mean", year_from = 2017, year_to = 2021)
  expect_equal(vapply(res$waves, `[[`, "", "study"), c("102", "104", "105"))
  # What was asked by year is not repeated as a list of studies.
  expect_null(res$method$waves_selected)
  expect_null(res$method$filters)
  # The design is said once.
  expect_null(res$waves[[1]]$design)
  expect_match(res$method$design, "weights only")

  some <- tool_trend("idv", studies = list("em001_106", "107"), filters = "ccaa=1")
  expect_equal(vapply(some$waves, `[[`, "", "study"), c("EM001_106", "107"))
  expect_equal(some$method$filters[[1]]$variable, "ccaa")
  expect_equal(some$method$waves_selected, c(10106, 107))
  expect_equal(tool_trend("idv", filters = "estudio=105,106", year_from = 2022)$waves[[1]]$study, "106")

  years <- tool_trend("ideol", statistic = "mean", by = "year", year_from = 2022)
  expect_equal(vapply(years$waves, `[[`, numeric(1), "wave"), c(2022, 2024, 2025))
  expect_match(years$method$years_note, "pooled")
  expect_null(years$method$filters)

  expect_match(tool_trend("idv", studies = "999")@error, "does not have these studies: 999.*original_files")
  expect_match(tool_trend("idv", year_from = 2030)@error, "from 2016-05-05 to 2025-05-05")
})

test_that("means leave out the non-answers unless told otherwise", {
  local_merged()
  expect_true(tool_trend("ideol", statistic = "mean")$method$dk_na_dropped)
  expect_false(tool_trend("ideol")$method$dk_na_dropped)
  expect_match(tool_trend("ideol", statistic = "mean", drop_dk_na = FALSE)@error, "not answers on its scale")
})

test_that("long lists of studies without the question are cut short", {
  waves <- list(list(design = "a"), list(design = "b"))
  res <- compact_trend(list(waves = waves, waves_without_data = 1:31))
  expect_equal(res$waves_without_data, "31 studies")
  expect_equal(res$waves, waves)
})

test_that("original files are used when asked for", {
  asked <- character()
  local_mocked_bindings(
    load_study = function(code) {
      asked <<- c(asked, code)
      as_cis_dataset(make_survey_data(), code, "Prueba")
    },
    study_list = function() stop("offline")
  )
  res <- tool_trend("P1", studies = list("3001", "CIS 3002"), original_files = TRUE)
  expect_length(res$waves, 2)
  expect_equal(asked, c("3001", "3002"))
  expect_length(tool_trend("3001=P1; 3002=p1", original_files = TRUE)$waves, 2)
  expect_match(tool_trend("3001=P1=2", original_files = TRUE)@error, "Give the names as")
  expect_match(tool_trend("P1", studies = "3001", original_files = TRUE)@error, "two or more studies")
  expect_match(tool_trend("P1", studies = as.list(3000:3030), original_files = TRUE)@error, "at most 24")
})

test_that("the variables of the merged file say what it has and which studies have problems", {
  local_merged()
  res <- tool_list_variables("cislongitudinal", "ideologica")
  expect_equal(res$studies$without_the_weights_they_need, "103")
  expect_equal(res$studies$with_wrong_regions, "104")
  expect_equal(res$variables[[1]][c("name", "studies")], list(name = "ideol", studies = 9L))
  expect_equal(tool_available_datasets()$cislongitudinal, "not downloaded yet")
  dir.create(merged_dir(), showWarnings = FALSE)
  file.create(merged_path())
  write_merged_meta(list(updated = "2026-11-03"))
  expect_equal(tool_available_datasets()$cislongitudinal$file_updated, "2026-11-03")
})
