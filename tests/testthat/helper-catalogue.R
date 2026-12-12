# A fake catalogue API with a few studies, questions and series. It finds words
# as the real one does: "+word" is required, the others are alternatives, and a
# "quoted phrase" goes together. Tests read what was asked in `api$bodies`.

a_study <- function(code, title, date, ...) {
  list(code = code, title = title, dateBdeCreated = paste0(date, "T00:00:00Z"), sampleSize = 2500, summary = "", ...)
}

a_question <- function(code, title, text = title) list(code = code, title = title, text = text)

a_series <- function(code, title, points = 10, ...) {
  list(
    code = code, title = title, question = paste0("¿", title, "?"), dateStart = "1990-01-01T00:00:00Z",
    dateEnd = "2020-01-01T00:00:00Z", points = points, sample = "Nacional ", seriesURL = paste0("https://www.cis.es/serie/", code), ...
  )
}

a_document <- function(name, ext = "pdf", mime = "", ...) {
  list(name = name, description = "", mimeType = mime, downloadURL = sprintf("https://www.cis.es/documents/1/2/%s.%s/uuid", name, ext), ...)
}

FAKE_STUDIES <- list(
  a_study("3000", "Barómetro de marzo 2013", "2013-03-01", documents = list(
    list(name = "MD3000", description = "Fichero de datos", downloadURL = "https://www.cis.es/estudios/x?showModal=true")
  )),
  a_study("3500", "Barómetro de enero 2025", "2025-01-03"),
  a_study("2900", "Inmigración y vivienda", "2011-05-20"),
  a_study("11", "Vivienda", "1965-01-01")
)

FAKE_QUESTIONS <- list(
  a_question("3000/0/0001", "Grado de confianza en los partidos políticos", "¿Hasta qué punto confía en los partidos?"),
  a_question("3500/0/0001", "CUEST/1 Grado de confianza en los partidos políticos", "Texto nuevo"),
  a_question("3500/0/0002", "Grado de confianza en los partidos políticos [recodificada]"),
  a_question("3500/0/0003", "Simpatía", "Confianza que le inspiran los partidos políticos"),
  a_question("2900/0/0001", "Opinión sobre los inmigrantes"),
  a_question("2900/0/0002", "2900/0/0002", "¿Tiene usted vivienda en propiedad?"),
  a_question("7777/0/0001", "Opinión sobre los extranjeros")
)

FAKE_SERIES <- list(
  a_series("A.1.01.01.002", "Confianza en los partidos (Sevilla)", 3),
  a_series("A.1.01.01.001", "Confianza en los partidos", 400)
)

fake_search <- function(records, body) {
  words <- if (is.null(body$search)) character() else regmatches(body$search, gregexpr("[+]?(\"[^\"]*\"|\\S+)", body$search))[[1]]
  required <- startsWith(words, "+")
  words <- normalise_text(gsub("[+\"]", "", words))
  found <- Filter(function(r) {
    text <- normalise_text(paste(r$title, r$text, r$question))
    has <- vapply(words, grepl, logical(1), x = text, fixed = TRUE)
    !length(words) || (if (any(required)) all(has[required]) else any(has))
  }, records)
  if (!is.null(body$sort)) {
    dates <- vapply(found, `[[`, character(1), "dateBdeCreated")
    found <- found[order(dates, decreasing = grepl("desc", body$sort))]
  }
  from <- (body$page - 1) * body$pageSize
  list(items = utils::head(utils::tail(found, max(0, length(found) - from)), body$pageSize), total = length(found))
}

local_fake_api <- function(env = parent.frame()) {
  withr::local_envvar(CIS_MCP_CACHE_DIR = withr::local_tempdir(.local_envir = env), CIS_MCP_DATA_DIR = NA, .local_envir = env)
  api <- new.env()
  api$records <- list(surveys = FAKE_STUDIES, questions = FAKE_QUESTIONS, series = FAKE_SERIES)
  api$bodies <- list()
  api$downloads <- character()
  api$status <- 200
  # What a download gives: raw bytes by the start of the document's name.
  api$files <- list()
  # How many requests went to one resource.
  api$count <- function(resource) sum(vapply(api$bodies, function(b) b$resource == resource, logical(1)))
  local_mocked_bindings(
    http_post_json = function(url, body) {
      resource <- basename(dirname(url))
      api$bodies <- c(api$bodies, list(c(list(resource = resource), body)))
      if (isTRUE(api$down)) stop("Could not reach the CIS: timeout", call. = FALSE)
      found <- fake_search(api$records[[resource]], body)
      out <- list(found$items, totalCount = found$total, lastPage = max(1, ceiling(found$total / body$pageSize)))
      stats::setNames(out, c(resource, "totalCount", "lastPage"))
    },
    http_get_json = function(url, query = list()) {
      hit <- Filter(function(r) r$code == basename(url), api$records[[basename(dirname(url))]])
      if (length(hit)) hit[[1]]
    },
    http_download = function(url, path) {
      api$downloads <- c(api$downloads, url)
      name <- sub("[.].*$", "", basename(dirname(url)))
      content <- api$files[[name]]
      writeBin(if (is.character(content)) charToRaw(enc2utf8(content)) else content %||% raw(), path)
      list(status = api$status)
    },
    .package = "cismcp", .env = env
  )
  api
}

# A PDF with one line of text on each page; "" makes a blank page, like a scan.
pdf_bytes <- function(pages) {
  path <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  for (text in pages) {
    graphics::plot.new()
    if (nzchar(text)) graphics::text(0.5, 0.5, text)
  }
  grDevices::dev.off()
  readBin(path, "raw", file.size(path))
}
