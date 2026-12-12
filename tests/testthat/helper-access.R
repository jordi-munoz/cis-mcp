# A fake CIS: the catalogue record of study 9999, its page with the address of
# the ZIP, and the ZIP itself. Tests change `cis$...` to alter what it answers.

ZIP_URL <- "https://www.cis.es/documents/20117/13445319/MD9999.zip/aaaa-bbbb?version=1.0&t=1"
PAGE_URL <- "https://www.cis.es/estudios/prueba-9999"

study_page <- function(url = ZIP_URL) {
  paste0(
    "<html><a href=\"https://www.cis.es/documents/20117/1/Es9999mar.pdf/cccc?t=1\">Cuestionario</a>",
    "<data-file url=\"", gsub("&", "&amp;", url, fixed = TRUE), "\"></data-file></html>"
  )
}

# An uncompressed ZIP with the given members (names may hold any path), written
# here because not every computer has a zip program.
write_zip <- function(path, members) {
  int <- function(x, size) writeBin(as.integer(x), raw(), size = size, endian = "little")
  body <- raw()
  directory <- raw()
  for (name in names(members)) {
    data <- members[[name]]
    crc <- formatC(digest::digest(data, algo = "crc32", serialize = FALSE), width = 8, flag = "0")
    crc <- rev(as.raw(strtoi(substring(crc, c(1, 3, 5, 7), c(2, 4, 6, 8)), 16L)))
    # version, flags, method, time, date (1 January 2025)
    sizes <- c(int(rep(length(data), 2), 4), int(nchar(name, "bytes"), 2), int(0, 2))
    common <- c(int(20, 2), int(0, 2), int(0, 2), int(0, 2), int(23073, 2), crc, sizes)
    directory <- c(
      directory, as.raw(c(0x50, 0x4b, 1, 2)), int(20, 2), common, int(c(0, 0, 0), 2), int(c(0, length(body)), 4), charToRaw(name)
    )
    body <- c(body, as.raw(c(0x50, 0x4b, 3, 4)), common, charToRaw(name), data)
  }
  n <- length(members)
  end <- c(as.raw(c(0x50, 0x4b, 5, 6)), int(c(0, 0, n, n), 2), int(c(length(directory), length(body)), 4), int(0, 2))
  writeBin(c(body, directory, end), path)
  path
}

sav_bytes <- function(data = make_survey_data()) {
  path <- withr::local_tempfile(fileext = ".sav")
  haven::write_sav(data, path)
  readBin(path, "raw", file.size(path))
}

make_zip <- function(path, data = make_survey_data(), sav = "9999.sav", others = character()) {
  members <- c(
    stats::setNames(rep(list(sav_bytes(data)), length(sav)), sav),
    stats::setNames(rep(list(charToRaw("x")), length(others)), others)
  )
  write_zip(path, members)
}

local_fake_cis <- function(env = parent.frame()) {
  withr::local_envvar(CIS_MCP_CACHE_DIR = withr::local_tempdir(.local_envir = env), CIS_MCP_DATA_DIR = NA, .local_envir = env)
  .datasets$items <- list()
  cis <- new.env()
  cis$updated <- "07/10/2025"
  cis$page <- list(status = 200, text = study_page())
  cis$file <- make_zip(withr::local_tempfile(fileext = ".zip", .local_envir = env), others = "FT9999.pdf")
  cis$status <- 200
  cis$requests <- character()
  cis$documents <- function() {
    list(
      list(name = "Es9999mar", description = "Cuestionario", downloadURL = "https://www.cis.es/documents/1/Es9999mar.pdf"),
      list(
        name = "MD9999", description = paste("Fichero de datos. Última actualización", cis$updated),
        downloadURL = paste0(PAGE_URL, "?showModal=true")
      )
    )
  }
  local_mocked_bindings(
    http_get_json = function(url, query = list()) {
      cis$requests <- c(cis$requests, url)
      if (isTRUE(cis$down)) stop("Could not reach the CIS: timeout", call. = FALSE)
      if (!endsWith(url, "/surveys/9999")) return(NULL)
      list(code = "9999", title = "Barómetro de prueba", surveyURL = PAGE_URL, documents = cis$documents())
    },
    http_get_page = function(url) {
      cis$requests <- c(cis$requests, url)
      cis$page
    },
    http_download = function(url, path) {
      cis$requests <- c(cis$requests, url)
      file.copy(cis$file, path, overwrite = TRUE)
      list(status = cis$status)
    },
    .package = "cismcp", .env = env
  )
  cis
}

accept <- function() utils::capture.output(accept_cis_terms(TRUE))
