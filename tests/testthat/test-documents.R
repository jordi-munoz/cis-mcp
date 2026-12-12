test_that("document types follow the CIS's names", {
  types <- c(
    cues3505 = "questionnaire", "Cues3580.pdf" = "questionnaire", FT3505 = "technical_sheet", es3505mar = "results",
    e263900html = "results", "3505-multi_enlace" = "tables", "3205-0-multi" = "tables", "3505_Estimacion" = "vote_estimate",
    cru3480_enlace = "crosstabs", es1038cru_spdf = "crosstabs", MD3505 = "microdata", "CL3000-1" = "transcripts",
    NotaInvestigacion0006 = "note", ICC_05 = "report", Convocatoria = "other"
  )
  expect_equal(vapply(names(types), document_type, character(1)), types)
  expect_equal(document_type("X1", "Ficha técnica del estudio"), "technical_sheet")
})

test_that("the format comes from the address, and otherwise from the type", {
  expect_equal(document_format("https://x/cues1.pdf/uuid?t=1"), "pdf")
  expect_equal(document_format("https://x/ES1.HTM"), "html")
  expect_equal(document_format("https://x/cues1.pdf.zip/uuid"), "zip")
  expect_equal(document_format("https://x/y", "application/pdf"), "pdf")
  expect_equal(document_format("https://x/y", "application/xhtml+xml"), "html")
  expect_equal(document_format("https://x/y"), "other")
})

test_that("a document is chosen by name, or the main one of its type", {
  docs <- study_documents(list(documents = list(
    a_document("es1_mapa", "html"), a_document("es1marhtml", "html"), a_document("es1mar_Girona"), a_document("es1marpdf"),
    a_document("MD1", "zip")
  )))
  expect_equal(pick_document(docs, "results")$name, "es1marpdf")
  expect_equal(pick_document(docs, "Marginales")$name, "es1marpdf")
  expect_equal(pick_document(docs, "ES1mar.html")$name, "es1marhtml")
  advance <- study_documents(list(documents = list(a_document("Es1mar_Apdf"), a_document("e100html", "html"))))
  expect_equal(pick_document(advance, "results")$name, "e100html")
  expect_error(pick_document(docs, "ficha técnica"), "Available: es1_mapa, es1marhtml, es1mar_Girona, es1marpdf\\.")
  expect_error(pick_document(docs[5], "results"), "Available: none")
})

test_that("old pages in Windows-1252 are read", {
  expect_equal(bytes_to_text(as.raw(c(0x61, 0xf1, 0x6f))), "año")
  expect_equal(bytes_to_text(charToRaw("﻿año")), "año")
})

test_that("HTML tables become rows of cells", {
  html <- paste0(
    "<html><head><title>No</title><style>p{}</style></head><body><!-- <p>no</p> --><h1>T&iacute;tulo</h1>",
    "<table><tr><td><p>S&iacute;</p></td><td>&nbsp;12,5</td></tr>\n<tr><td></td><td> </td></tr>",
    "<tr><td></td><td>Total</td></tr></table>Uno<br/>Dos &lt; 3</body></html>"
  )
  lines <- html_lines(html)
  expect_equal(lines[grepl("[A-Za-z]", lines)], c("Título", "Sí | 12,5 |", "| Total |", "Uno", "Dos < 3"))
  pages <- table_pages(html_lines(html), "page")
  expect_match(pages, "^\\[page, rows 1-5\\]\nTítulo\nSí \\| 12,5")
  expect_length(table_pages(rep("a", 61), "page"), 2)
  expect_equal(table_pages(c("", " | "), "page"), character())
})

test_that("spreadsheet cells become text", {
  expect_equal(cell_text(3.8999999999999999), "3.9")
  expect_equal(cell_text(1e6), "1000000")
  expect_equal(cell_text(" a\n b "), "a b")
  expect_equal(cell_text(NA), "")
  expect_equal(cell_text(NULL), "")
})

test_that("pages are returned up to the number of characters", {
  pages <- c("aaaa", "bbbb", strrep("c", 50))
  res <- read_pages(pages, 1, 8)
  expect_equal(res$pages_returned, c(1, 2))
  expect_equal(res$next_start_page, 3)
  last <- read_pages(pages, 3, 10)
  expect_match(last$text, "c{10}\n\\[page truncated\\]$")
  expect_null(last$next_start_page)
  for (bad in list(0, 4, "x", NULL)) expect_error(read_pages(pages, bad), "between 1 and 3")
})

test_that("searching in pages ignores accents and case", {
  hits <- search_pages(c("nada", "La SITUACIÓN económica"), "situacion", context_chars = 4)
  expect_equal(hits, list(list(page = 2L, snippet = "a SITUACIÓN e")))
  expect_length(search_pages(strrep("a ", 100), "a"), 15)
})

# -------------------------------------------------------------- whole reading

study_with <- function(api, ...) {
  api$records$surveys <- list(a_study("3000", "Barómetro", "2013-03-01", documents = list(...)))
}

test_that("a PDF is read, searched and kept", {
  api <- local_fake_api()
  study_with(api, a_document("Ft3000"), a_document("Ft3000_2"))
  api$files$Ft3000 <- pdf_bytes(c("Muestra de 2500 entrevistas", "Error muestral"))
  res <- read_document("3000", "technical_sheet")
  expect_equal(res$pages_total, 2)
  expect_match(res$text, "Muestra de 2500 entrevistas")
  expect_equal(res$others_of_this_type, "Ft3000_2")
  expect_match(res$table_warning, "does not keep the layout")
  found <- read_document("3000", "technical_sheet", search = "ERROR")
  expect_equal(found$hits[[1]]$page, 2)
  expect_match(read_document("3000", "technical_sheet", search = "zzz")$note, "Not found")
  expect_length(api$downloads, 1)
})

test_that("a scanned questionnaire points to the questions of the study", {
  api <- local_fake_api()
  study_with(api, a_document("cues3000"))
  api$files$cues3000 <- pdf_bytes("")
  res <- read_document("3000")
  expect_match(res$warning, "cis_search_questions with study=\"3000\"")
  expect_null(res$text)
})

test_that("questionnaires in a ZIP are read one after another", {
  api <- local_fake_api()
  zip <- withr::local_tempfile(fileext = ".zip")
  write_zip(zip, list("a/uno.pdf" = pdf_bytes(c("Pregunta 1", "")), "leame.txt" = charToRaw("x")))
  study_with(api, a_document("cues3000", "zip"))
  api$files$cues3000 <- readBin(zip, "raw", file.size(zip))
  res <- read_document("3000")
  expect_equal(res$pages_total, 2)
  expect_match(res$text, "[uno.pdf]\n", fixed = TRUE)

  old_name <- rawToChar(c(charToRaw("Andaluc"), as.raw(0xa1), charToRaw("a.pdf")))
  write_zip(zip, stats::setNames(list(pdf_bytes("Uno")), old_name))
  expect_match(expect_no_warning(zip_pages(zip)), "[Andaluc_a.pdf]", fixed = TRUE)

  write_zip(zip, list("leame.txt" = charToRaw("x")))
  expect_error(zip_pages(zip), "no PDF documents")
  writeLines("x", zip)
  expect_error(zip_pages(zip), "Could not read the ZIP")
  write_zip(zip, list("uno.pdf" = pdf_bytes("x")))
  local_mocked_bindings(max_download_bytes = function() 10)
  expect_error(zip_pages(zip), "too large")
})

test_that("spreadsheets are read sheet by sheet", {
  path <- readxl::readxl_example("datasets.xlsx")
  pages <- spreadsheet_pages(path)
  expect_match(pages, "[sheet: mtcars, rows 1-33]\n", fixed = TRUE, all = FALSE)
  expect_match(pages, "21 | 6 | 160 | 110 | 3.9 | 2.62", fixed = TRUE, all = FALSE)
  bad <- withr::local_tempfile(fileext = ".xlsx", lines = "x")
  expect_error(suppressWarnings(spreadsheet_pages(bad)), "Could not read the spreadsheet")
})

test_that("pages of links say which documents they lead to", {
  api <- local_fake_api()
  study_with(api, a_document("es3000_mapa", "html"), a_document("es3000marhtml", "html"), a_document("cru3000sexohtml", "html"))
  api$files$es3000_mapa <- "<html><a href=\"../x/es3000mar.html\">a</a><area href=\"/visor?fichero=cru3000sexohtml-html\"></html>"
  expect_equal(read_document("3000", "es3000_mapa")$leads_to, c("es3000marhtml", "cru3000sexohtml"))
  study_with(api, a_document("es3000_mapa", "html"))
  res <- read_document("3000", "results")
  expect_length(res$leads_to, 0)
  expect_match(res$note, "not in the catalogue")
})

test_that("documents that cannot be read say why", {
  api <- local_fake_api()
  study_with(
    api, a_document("MD3000", "zip"), a_document("cues3000"), a_document("nota", "docx"),
    list(name = "es3000", downloadURL = "https://example.com/es3000.pdf")
  )
  expect_error(read_document("3000", "microdata"), "is a data file")
  expect_error(read_document("3000", "results"), "no address the server can use")
  expect_error(read_document("3000", "cues3000"), "Could not download 'cues3000' \\(HTTP 200\\)")
  api$files$cues3000 <- paste0("<html>", strrep("x", 2000))
  expect_error(read_document("3000", "cues3000"), "Could not download")
  api$files$cues3000 <- "<html><head><meta http-equiv=\"refresh\" content=\"0; url=/cis/x.pdf\"></head></html>"
  expect_error(read_document("3000", "cues3000"), "no longer has 'cues3000'")
  api$files$cues3000 <- "not a pdf"
  expect_error(suppressWarnings(read_document("3000", "cues3000")), "Could not read the PDF")
  api$files$nota <- "x"
  expect_error(read_document("3000", "nota"), "not .docx")
  withr::local_envvar(CIS_MCP_CACHE_DIR = withr::local_tempdir())
  local_mocked_bindings(max_download_bytes = function() 1)
  expect_error(read_document("3000", "cues3000"), "over the size limit")
})

test_that("a challenge stops the reading and nothing is kept", {
  api <- local_fake_api()
  study_with(api, a_document("cues3000"), a_document("es3000", "html"))
  api$files$cues3000 <- api$files$es3000 <- "<html><script>__cis_antibot()</script></html>"
  for (document in c("cues3000", "es3000")) {
    expect_error(read_document("3000", document), "does not try to get around it")
  }
  expect_length(list.files(file.path(cache_dir(), "documents"), recursive = TRUE, all.files = TRUE), 0)
  # A page about captchas is not a challenge.
  api$files$es3000 <- "<html><p>Encuesta sobre el captcha</p></html>"
  expect_match(read_document("3000", "es3000")$text, "captcha")
})
