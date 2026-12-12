tool_names <- function() vapply(cis_tools(), function(t) t@name, character(1))

test_that("every tool is read-only, described and has its arguments documented", {
  for (tool in cis_tools()) {
    expect_true(tool@annotations$read_only_hint, info = tool@name)
    expect_gt(nchar(tool@description), 80)
    expect_setequal(as.character(names(tool@arguments@properties)), as.character(names(formals(tool))))
  }
  expect_equal(anyDuplicated(tool_names()), 0)
})

test_that("no tool can accept the CIS's terms", {
  expect_false(any(grepl("accept|terms|download", tool_names())))
  # No function of the package calls it: messages only mention it to the user.
  package <- asNamespace("cismcp")
  functions <- Filter(is.function, mget(ls(package, all.names = TRUE), envir = package))
  calls <- vapply(functions, function(f) "accept_cis_terms" %in% all.names(body(f)), logical(1))
  expect_equal(names(functions)[calls], character())
})

test_that("tools give results without empty fields", {
  local_fake_api()
  res <- tool_search_studies("vivienda", limit = 1)
  expect_equal(res$returned, 1)
  expect_false("found_by" %in% names(res$studies[[1]]))
  expect_equal(tool_get_study("2900")$title, "Inmigración y vivienda")
  expect_equal(tool_search_questions("inmigrantes")$returned, 1)
  expect_equal(tool_search_series("confianza")$returned, 2)
  expect_equal(tool_get_series("A.1.01.01.001")$points, 400)
})

test_that("errors are tool results the model can read", {
  local_fake_api()
  res <- tool_get_study("4321")
  expect_true(S7::S7_inherits(res, ellmer::ContentToolResult))
  expect_match(res@error, "^BLOCKED: Study 4321")
  expect_match(tool_read_document("2900", max_chars = "x")@error, "max_chars must be a number")
  expect_match(tool_read_document("2900")@error, "no document 'questionnaire'")
})

test_that("the server is started with these tools over stdio or HTTP", {
  local_mocked_bindings(mcp_server = function(...) list(...), .package = "mcptools")
  args <- serve()
  expect_equal(args$type, "stdio")
  expect_false(args$session_tools)
  expect_length(args$tools, length(cis_tools()))
  expect_equal(serve("http", port = 1)[c("type", "port")], list(type = "http", port = 1))
})

test_that("check() reports on one study", {
  api <- local_fake_api()
  api$records$surveys[[1]]$documents <- c(api$records$surveys[[1]]$documents, list(a_document("Ft3000")))
  api$files$Ft3000 <- pdf_bytes("Ficha")
  out <- utils::capture.output(check("3000"))
  expect_match(out, "Study 3000: Barómetro de marzo 2013 (2013-03-01)", fixed = TRUE, all = FALSE)
  expect_match(out, "technical sheet: 1 pages", all = FALSE)
  expect_match(out, "not accepted yet", all = FALSE)
  expect_match(utils::capture.output(check("2900")), "not published", all = FALSE)
})
