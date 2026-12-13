test_that("the merged file has codes and labels like a file of the CIS", {
  ds <- local_merged()
  expect_equal(ds$code, "cislongitudinal")
  expect_equal(ds$n_rows, 1800)
  # Without the identifier and the variables that are always empty.
  expect_false(any(c("id", "vacia") %in% ds$variables))
  expect_equal(value_labels(ds, "ccaa"), c("1" = "Andalucía", "2" = "Aragón", "3" = "Cataluña"))
  expect_equal(value_labels(ds, "idv"), c("1" = "PSOE", "2" = "PP", "3" = "Vox", "4" = "No sabe", "5" = "N.P."))
  expect_equal(variable_label(ds, "idv"), "Intención de voto en elecciones generales (partidos armonizados)")
  expect_equal(variable_label(ds, "val_lider"), "Valoración de lider")
  expect_match(variable_label(ds, "val_min_perez"), "ministro o ministra: perez")
  expect_true(is.na(variable_label(ds, "nuevo")))
  data <- merged_data()
  expect_equal(codes_of(ds_col(ds, "idv")), as.numeric(data$idv))
  expect_equal(unique(codes_of(ds_col(ds, "anyo"))), c(2025, 2024, 2022, 2021, 2019, 2018, 2017, 2016))
  expect_equal(codes_of(ds_col(ds, "fecha"))[1], 20250505)
  expect_equal(unique(codes_of(ds_col(ds, "raking_applied"))), c(1, 0))
  expect_equal(describe_variable(ds, "nuevo")$asked_in, list(studies = 3L, first_date = "2022-05-05", last_date = "2025-05-05"))
  # It is kept in memory.
  expect_identical(load_study(" CISlongitudinal"), ds)
})

test_that("texts that differ only in form are one category, and keep their codes when studies are added", {
  labels <- value_labels(local_merged(), "siteco_per")
  expect_equal(labels, c("1" = "No procede", "2" = "Buena", "3" = "Mala", "4" = "N.S.", "5" = "(NO LEER) Regular"))
  code <- function(x, rank = seq_along(x)) merged_variable("x", x, rank)
  before <- code(c("Sí", "No"))$map
  expect_equal(code(c("Sí", "No", "A veces"))$map[names(before)], before)
  expect_equal(code(c("A", "B"), c(2, 1))$map, c(B = 1, A = 2))
  expect_equal(names(code(c("Superiores {Sup.}", "Superiores"))$labels), "Superiores")
  long <- "Menos de estudios primarios, sabe leer (menos de 6 años de escuela)"
  cut <- substr(long, 1, 60)
  expect_equal(names(code(c(cut, cut, long))$labels), long)
  expect_equal(names(code(c("Secundaria 1Âª etapa", "Âmbar"))$labels), c("Secundaria 1ª etapa", "Âmbar"))
})

test_that("the answers to one question have the same codes in all its variables", {
  ds <- local_merged()
  expect_equal(value_labels(ds, "prob_gen_1"), value_labels(ds, "prob_gen_2"))
  expect_equal(value_labels(ds, "menciones_1_raw"), c("1" = "El paro", "2" = "La vivienda", "3" = "Ninguno"))
  expect_equal(value_labels(ds, "menciones_2_raw"), value_labels(ds, "menciones_1_raw"))
  res <- svy_multiple(ds, c("menciones_1_raw", "menciones_2_raw"), filters = "estudio=101")
  expect_equal(res$rows[[1]][c("label", "percent")], list(label = "La vivienda", percent = 75))
})

test_that("codes that are not answers on a scale are labelled", {
  ds <- local_merged()
  expect_equal(value_labels(ds, "ideol"), c("88" = "N.S.", "97" = "N.C. (\"Ninguna\")", "98" = "N.S.", "99" = "N.C."))
  expect_equal(names(merged_scale_labels("prob_voto", c(1, 77, 96, 98))$labels), c("No procede", "No procede", "N.S."))
  expect_equal(names(merged_scale_labels("val_x", c(77, 97))$labels), c("No conoce", "No conoce"))
  expect_equal(merged_scale_labels("val_x", c(1, NA, 10)), list())
  res <- svy_mean(ds, "ideol", filters = "estudio=101")
  answers <- merged_data()
  answers <- answers$ideol[answers$estudio == "101"]
  expect_equal(res$overall$mean, round(mean(answers[answers <= 10]), 4))
  # A code that nobody has documented is left out too.
  expect_equal(svy_mean(ds, "val_min_perez")$overall$mean, 5)
})

test_that("studies with the wrong sample or regions are found", {
  studies <- local_merged()$studies
  expect_equal(studies$name, MERGED_STUDIES)
  expect_equal(studies$code, c(101:106, 10106, 107, 108))
  expect_equal(studies$problem, c("", "", "weights", "regions", "", "", "", "", ""))
  expect_equal(studies$weighted, rep(c(FALSE, TRUE), c(7, 2)))
})

test_that("figures that would be wrong are refused", {
  ds <- local_merged()
  expect_error(svy_frequencies(ds, "idv"), "^BLOCKED.*more interviews to some regions.*: 103[.]")
  expect_error(svy_frequencies(ds, "idv", weight = "none"), "^BLOCKED")
  expect_no_error(svy_frequencies(ds, "idv", filters = "estudio=101,102,104"))
  expect_error(svy_frequencies(ds, "idv", filters = "estudio=102,104; ccaa=1"), "regions.*wrong names.*: 104[.]")
  expect_error(svy_crosstab(ds, "idv", "ccaa", filters = "estudio=104"), "wrong names")
  expect_no_error(svy_frequencies(ds, "idv", filters = "estudio=101; ccaa=1"))
  # Within a province the weights are not needed.
  left_out <- studies_to_leave_out(ds, rep(TRUE, ds$n_rows), "idv", list(prov = 8))$report$studies
  expect_equal(vapply(left_out, `[[`, "", "study"), "104")
})

test_that("weights are the CIS's, never the author's adjustment", {
  ds <- local_merged()
  expect_equal(svy_frequencies(ds, "idv", filters = "estudio=107")$method$weight, "peso")
  expect_equal(svy_frequencies(ds, "idv", filters = "estudio=107; ccaa=2")$method$weight, "peso_ccaa")
  expect_setequal(vapply(weight_candidates(ds), `[[`, "", "name"), c("peso", "peso_ccaa"))
  expect_equal(svy_frequencies(ds, "idv", filters = "estudio=107", weight = "peso_recuerdo")$method$weight, "peso_recuerdo")
})

test_that("two studies can be compared", {
  ds <- local_merged()
  res <- svy_compare(ds, "ideol", "estudio", statistic = "mean", groups = "107,10106")
  expect_equal(vapply(res$groups, `[[`, "", "study"), c("EM001_106", "107"))
  expect_match(res$source_note, "Héctor Meleiro")
})

test_that("a file that is not cislongitudinal is refused, and the index is kept", {
  expect_error(local_merged(data = data.frame(estudio = "1", peso = 1)), "^BLOCKED.*has no fecha, ccaa")
  ds <- local_merged()
  local_mocked_bindings(build_merged_index = function(path) stop("built again"))
  expect_equal(merged_index(ds$path)$n_rows, 1800)
  Sys.setFileTime(ds$path, Sys.time() - 1000)
  expect_error(merged_index(ds$path), "built again")
})

# The site of cislongitudinal, with a manifest and the file.
local_merged_site <- function(env = parent.frame()) {
  withr::local_envvar(CIS_MCP_DATA_DIR = NA, CIS_MCP_CACHE_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  .datasets$items <- list()
  site <- new.env()
  site$file <- write_merged(withr::local_tempdir(.local_envir = env))
  site$status <- 200
  site$asked <- character()
  site$manifest <- function() {
    list(
      parquet_url = paste0("https://", MERGED_HOST, "/x.parquet"), updated_at = "2026-11-03T17:42:49+0100", version = "v1.0.0",
      sha256 = digest::digest(file = site$file, algo = "sha256")
    )
  }
  local_mocked_bindings(
    http_get_json = function(url, ...) {
      site$asked <- c(site$asked, url)
      if (isTRUE(site$down)) stop("Could not reach it", call. = FALSE)
      site$manifest()
    },
    http_download = function(url, path) {
      site$asked <- c(site$asked, url)
      file.copy(site$file, path)
      list(status = site$status)
    }, .package = "cismcp", .env = env
  )
  site
}

make_stale <- function() {
  meta <- read_merged_meta()
  writeLines(jsonlite::toJSON(utils::modifyList(meta, list(checked_at = 0)), auto_unbox = TRUE), file.path(merged_dir(), "meta.json"))
}

test_that("the file is downloaded once, only after the user accepts the conditions", {
  site <- local_merged_site()
  expect_error(load_study("cislongitudinal"), "^BLOCKED.*accept_cis_terms.*Do not run it for them")
  expect_length(site$asked, 0)
  accept()
  ds <- load_study("cislongitudinal")
  expect_equal(ds$updated, "2026-11-03")
  expect_length(site$asked, 2)
  .datasets$items <- list()
  load_study("cislongitudinal")
  expect_length(site$asked, 2)
})

test_that("a damaged or unexpected file is not used", {
  site <- local_merged_site()
  accept()
  good <- site$manifest
  site$manifest <- function() utils::modifyList(good(), list(sha256 = strrep("0", 64)))
  expect_error(load_study("cislongitudinal"), "checksum")
  expect_false(file.exists(merged_path()))
  for (change in list(list(sha256 = "no"), list(parquet_url = "https://example.com/x.parquet"))) {
    site$manifest <- function() utils::modifyList(good(), change)
    expect_error(load_study("cislongitudinal"), "not as expected")
  }
  site$manifest <- good
  site$status <- 500
  expect_error(load_study("cislongitudinal"), "HTTP 500")
})

test_that("new versions are looked for once a day, and the old one is used if they fail", {
  site <- local_merged_site()
  accept()
  locate_merged()
  make_stale()
  expect_null(locate_merged()$notes)
  expect_equal(sum(endsWith(site$asked, ".parquet")), 1)

  make_stale()
  site$down <- TRUE
  expect_match(locate_merged()$notes, "Could not check")
  site$down <- FALSE

  data <- merged_data()
  nanoparquet::write_parquet(data[data$estudio != "101", ], site$file)
  site$status <- 503
  expect_match(locate_merged()$notes, "newer version.*HTTP 503")
  revoke_cis_terms()
  expect_match(locate_merged()$notes, "has not accepted")
  accept()
  site$status <- 200
  expect_null(locate_merged()$notes)
  expect_equal(load_study("cislongitudinal")$n_rows, 1600)
})

test_that("dates become numbers, with the missing ones", {
  x <- as.Date(c("2024-03-05", NA, "1999-12-31", "2024-03-05"))
  expect_equal(date_number(x, "%Y"), c(2024, NA, 1999, 2024))
  expect_equal(date_number(x, "%Y%m%d"), c(20240305, NA, 19991231, 20240305))
  expect_equal(date_number(x[0], "%Y"), numeric())
})
