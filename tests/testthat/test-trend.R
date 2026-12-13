by_study <- function(res, field) stats::setNames(vapply(res$waves, `[[`, numeric(1), field), vapply(res$waves, `[[`, character(1), "study"))

test_that("each study has the estimate it has by itself", {
  ds <- local_merged()
  res <- svy_trend(ds, "ideol", statistic = "mean")
  expect_equal(names(by_study(res, "mean")), setdiff(MERGED_STUDIES, "103"))
  alone <- svy_mean(ds, "ideol", filters = "estudio=107")$overall
  for (field in c("mean", "se", "ci_low", "ci_high", "n_unweighted")) expect_equal(by_study(res, field)[["107"]], alone[[field]], info = field)
  expect_equal(res$studies_left_out$studies[[1]][c("study", "date")], list(study = "103", date = "2018-05-05"))
  expect_equal(res$method$rows_in_file, 1800)
  expect_equal(res$statistic, "mean")

  shares <- svy_trend(ds, "idv")
  alone <- svy_frequencies(ds, "idv", filters = "estudio=107")
  expect_equal(shares$waves[[7]]$percent, vapply(alone$rows, `[[`, numeric(1), "percent"))
  expect_equal(shares$waves[[7]]$ci_low, vapply(alone$rows, `[[`, numeric(1), "ci_low"))
  expect_equal(vapply(shares$categories, `[[`, "", "label"), c("PSOE", "PP", "No sabe"))
  expect_match(shares$vote_notice$notice, "Direct vote intention")
})

test_that("trends by region leave out the studies with wrong regions, and use the regional weight", {
  res <- svy_trend(local_merged(), "ideol", statistic = "mean", filters = "ccaa=1")
  expect_equal(names(by_study(res, "mean")), setdiff(MERGED_STUDIES, c("103", "104")))
  expect_match(res$studies_left_out$studies[[2]]$reason, "wrong names")
  expect_equal(res$method$weight, "peso_ccaa")
})

test_that("questions with several answers count people once for each answer", {
  ds <- local_merged()
  res <- svy_trend(ds, "prob_gen_1, prob_gen_2", filters = "estudio=107,108")
  alone <- svy_multiple(ds, c("prob_gen_1", "prob_gen_2"), filters = "estudio=108")
  housing <- which(vapply(res$categories, `[[`, "", "label") == "La vivienda")
  expect_equal(res$waves[[2]]$percent[housing], Filter(function(r) r$label == "La vivienda", alone$rows)[[1]]$percent)
  expect_length(res$variable, 2)
  expect_error(svy_trend(ds, c("prob_gen_1", "prob_gen_2"), statistic = "mean"), "single variable")
})

test_that("years pool their studies", {
  ds <- local_merged()
  res <- svy_trend(ds, "nuevo", wave = "anyo")
  expect_equal(vapply(res$waves, `[[`, numeric(1), "wave"), c(2022, 2024, 2025))
  # Only one of the two studies of 2022 asked it.
  expect_equal(res$waves[[1]]$studies, 1)
  expect_equal(svy_trend(ds, "idv", wave = "anyo")$waves[[5]]$n_unweighted, 300)
  expect_equal(res$waves_without_data, c(2016, 2017, 2018, 2019, 2021))
})

test_that("the newest waves and the most common answers are shown, and the others are named", {
  ds <- local_merged()
  res <- svy_trend(ds, "siteco_per", limit = 2, max_categories = 2, drop_dk_na = TRUE)
  expect_equal(names(by_study(res, "wave")), c("107", "108"))
  expect_equal(res$waves_not_shown[c("waves", "first", "last")], list(waves = 6L, first = 101, last = 10106))
  expect_length(res$categories, 2)
  expect_length(res$waves[[1]]$percent, 2)
  expect_length(res$other_categories, 1)
  all <- svy_trend(ds, "siteco_per")
  regular <- Filter(function(c) c$code == 5, all$categories)[[1]]
  expect_equal(regular$waves_with_cases, "5 of 8, from 105, 2021-05-05 to 108, 2025-05-05")
  expect_null(all$categories[[1]]$waves_with_cases)
  chosen <- svy_trend(ds, "siteco_per", codes = "5,3")
  expect_equal(vapply(chosen$categories, `[[`, numeric(1), "code"), c(5, 3))
  expect_error(svy_trend(ds, "siteco_per", codes = "77"), "no cases in any wave: 77")
})

test_that("changes that can move the series are marked", {
  ds <- local_merged()
  res <- svy_trend(ds, "val_lider", statistic = "mean")
  expect_equal(vapply(res$breaks, `[[`, "", "date"), c("2020-04-01", "2025-03-01", "2022-05-05"))
  expect_match(res$breaks[[3]]$what, "lowest answer given is 0 from this study and was 1")
  expect_null(svy_trend(ds, "idv", filters = "estudio=105,106")$breaks)
  expect_length(svy_trend(ds, "idv", wave = "anyo")$breaks, 2)
})

# Three studies of the CIS with the same question.
three_studies <- function(...) {
  one <- function(code, labels, label = "Opinión", name = "P1", weight = "PESO") {
    data <- data.frame(x = haven::labelled(rep(c(1, 2, 98), 40), labels, label = label), w = rep(c(0.5, 1.5), 60))
    as_cis_dataset(stats::setNames(data, c(name, weight)), code, paste("Estudio", code))
  }
  same <- c("A favor" = 1, "En contra" = 2, "N.S." = 98)
  studies <- list(list("3003", same), list("3001", same), list("3002", same))
  for (change in list(...)) studies <- c(studies[vapply(studies, `[[`, "", 1) != change[[1]]], list(change))
  lapply(studies, function(s) do.call(one, s))
}

local_dates <- function(env = parent.frame()) {
  dates <- data.frame(code = c("3001", "3002", "3003"), date = c("2019-01-01", "2021-01-01", "2023-01-01"))
  local_mocked_bindings(study_list = function() dates, .package = "cismcp", .env = env)
}

test_that("the CIS's own files make a trend too", {
  local_dates()
  studies <- three_studies()
  res <- svy_trend(studies, "P1")
  expect_equal(by_study(res, "wave"), c("3001" = 3001, "3002" = 3002, "3003" = 3003))
  expect_equal(res$waves[[1]]$percent, vapply(svy_frequencies(studies[[2]], "P1")$rows, `[[`, numeric(1), "percent"))
  expect_match(res$comparability$note, "same label and categories")
  expect_length(res$breaks, 1)
  expect_match(res$source_note, "estudio 3001, 3002, 3003\\.")
  expect_equal(res$method$weight, "PESO")

  local_mocked_bindings(study_list = function() stop("offline"))
  expect_null(svy_trend(studies, "P1")$waves[[1]]$date)
  expect_error(svy_trend(studies[1], "P1"), "two or more different")
  expect_error(svy_trend(studies[c(1, 1)], "P1"), "two or more different")
})

test_that("a variable can have another name in each study", {
  local_dates()
  studies <- three_studies(list("3002", c("A favor" = 1, "En contra" = 2, "N.S." = 98), name = "Q7", weight = "PESO_V2"))
  res <- svy_trend(studies, list("3001" = "P1", "3002" = "Q7", "3003" = "P1"))
  expect_length(res$waves, 3)
  expect_equal(res$method$weight, "PESO / PESO_V2")
  expect_error(svy_trend(studies, list("3001" = "P1", "3003" = "P1")), "missing for: 3002")
})

test_that("codes with other meanings stop the trend, and other changes are told", {
  local_dates()
  expect_error(svy_trend(three_studies(list("3001", c("En contra" = 1, "A favor" = 2, "N.S." = 98))), "P1"), "^BLOCKED.*mean different things")
  res <- svy_trend(three_studies(list("3001", c("Muy a favor" = 1, "En contra" = 2, "Otra" = 3), "Otra pregunta")), "P1")
  expect_equal(res$comparability$compared_with, "3003")
  expect_match(paste(res$comparability$changes[[1]]$differences, collapse = "; "), "muy a favor.*codes 98.*other codes: 3.*Otra pregunta")
})

test_that("studies left without cases by a filter are named, and other errors are not hidden", {
  ds <- local_merged()
  expect_equal(svy_trend(ds, "idv", filters = "siteco_per=5")$waves_without_data, c(101, 102, 104))
  expect_error(svy_trend(ds, "idv", filters = "siteco_per=5; estudio=101,102"), "in any wave")
  expect_error(svy_trend(ds, "idv", weight = "NOPE"), "^BLOCKED")
})

test_that("waves with very few cases are suppressed", {
  data <- merged_data()
  data$ideol[data$estudio == "101"][-(1:5)] <- NA
  expect_match(svy_trend(local_merged(data = data), "ideol")$waves[[1]]$suppressed, "below 10")
})
