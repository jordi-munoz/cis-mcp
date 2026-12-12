test_that("a query keeps its words and phrases, without stopwords or operators", {
  expect_equal(query_terms("la confianza en los partidos"), c("confianza", "partidos"))
  expect_equal(query_terms("\"lucha contra el paro\" jóvenes"), c("lucha contra el paro", "jóvenes"))
  expect_equal(query_terms("+voto* AND (title:x) ~ \\ !"), c("voto", "AND", "title x"))
  expect_equal(query_terms("COVID-19 -paro paro"), c("COVID-19", "paro"))
  expect_equal(query_terms(" de la \"\" - "), character())
})

test_that("the API query requires every word and quotes phrases", {
  expect_equal(api_query(c("paro", "lucha contra")), "+paro +\"lucha contra\"")
  expect_equal(api_query(c("paro", "COVID-19"), all = FALSE), "paro \"COVID-19\"")
})

test_that("years become a filter on the start of fieldwork", {
  expect_null(year_filter())
  expect_equal(year_filter(2020, 2021), "dateBdeCreated ge 2020-01-01 and dateBdeCreated lt 2022-01-01")
  expect_equal(year_filter(year_to = "1999"), "dateBdeCreated lt 2000-01-01")
  expect_error(year_filter("abc"), "BLOCKED: year_from must be a year")
  expect_error(year_filter(year_to = 20), "year_to must be a year")
  expect_error(year_filter(c(2000, 2001)), "must be a year")
  expect_error(year_filter(2021, 2020), "cannot be later")
})

test_that("limits are numbers between 1 and the maximum", {
  expect_equal(clean_limit(0), 1)
  expect_equal(clean_limit("7"), 7)
  expect_equal(clean_limit(1e4), 100)
  expect_error(clean_limit("x"), "must be a number")
})

test_that("words match by their beginning, without accents", {
  expect_equal(term_share("inmigrante", "Actitudes ante la INMIGRACIÓN"), 1)
  expect_equal(term_share(c("partidos", "confianza"), "Partido preferido"), 0.5)
  expect_equal(term_share("lucha contra", "Contra la droga"), 0)
  # Only the beginning: "paro" is not in "reparo".
  expect_equal(term_share("paro", "Sin reparo"), 0)
})

test_that("searches go page by page up to the number asked for", {
  api <- local_fake_api()
  api$records$questions <- lapply(1:250, function(i) a_question(paste0("1/0/", i), "Voto"))
  res <- api_search("questions", "+voto", max_items = 150)
  expect_length(res$items, 150)
  expect_equal(res$total, 250)
  expect_equal(vapply(api$bodies, `[[`, numeric(1), "page"), 1:2)
  expect_length(api_search("questions", "+voto", max_items = Inf)$items, 250)
})

test_that("titles with all the words come first", {
  local_fake_api()
  res <- fused_search("questions", "confianza en los partidos políticos")
  expect_equal(res$items[[length(res$items)]]$code, "3500/0/0003")
  expect_false(is.unsorted(-res$scores))
  expect_equal(res$searches[[1]], list(query = "confianza en los partidos políticos", matches = 4L, read = 4L, words_required = "all"))
})

test_that("alternative phrasings are merged", {
  local_fake_api()
  res <- fused_search("questions", "inmigrantes", list("extranjeros", "inmigrantes", "opinión inmigrantes"))
  expect_equal(vapply(res$items, `[[`, "", "code"), c("2900/0/0001", "7777/0/0001"))
  expect_equal(res$found_by[[1]], c("inmigrantes", "opinión inmigrantes"))
  expect_length(res$searches, 3)
})

test_that("when no record has all the words, any of them will do", {
  local_fake_api()
  res <- fused_search("questions", "vivienda marciana")
  expect_equal(res$searches[[1]]$words_required, "any")
  expect_equal(res$items[[1]]$code, "2900/0/0002")
  expect_error(fused_search("questions", "de la"), "at least one word")
})
