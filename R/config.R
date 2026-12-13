# Addresses, settings and small helpers. Every setting can be overridden with
# an environment variable, so that the server can be configured from an MCP
# client's JSON configuration block.

# Names used inside survey's formulas and subsets.
utils::globalVariables(c(".g", ".keep"))

CIS_HOST <- "www.cis.es"
MERGED_HOST <- "data.spainelectoralproject.com"
API_URL <- paste0("https://", CIS_HOST, "/o/opendata/v1.0")
TERMS_URL <- paste0("https://", CIS_HOST, "/es/condiciones-reutilizaci%C3%B3n-datos-del-cis")

setting <- function(name, default) {
  value <- Sys.getenv(name)
  if (!nzchar(value)) {
    return(default)
  }
  if (is.numeric(default)) as.numeric(value) else value
}

# On Windows R's "~" is Documents; the cache lives in the user profile, out of
# folders that are synchronised to the cloud.
cache_dir <- function() {
  dir <- setting("CIS_MCP_CACHE_DIR", "")
  if (nzchar(dir)) {
    return(path.expand(dir))
  }
  base <- setting("XDG_CACHE_HOME", "")
  if (!nzchar(base)) {
    home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else path.expand("~")
    base <- file.path(home, ".cache")
  }
  file.path(base, "cis-mcp")
}

# Optional folder with files the user has downloaded from the CIS website.
data_dir <- function() {
  dir <- setting("CIS_MCP_DATA_DIR", "")
  if (nzchar(dir)) path.expand(dir) else NULL
}

http_timeout <- function() setting("CIS_MCP_HTTP_TIMEOUT", 60)
download_timeout <- function() setting("CIS_MCP_DOWNLOAD_TIMEOUT", 300)
max_download_bytes <- function() setting("CIS_MCP_MAX_DOWNLOAD_MB", 200) * 1024^2
microdata_refresh <- function() setting("CIS_MCP_MICRODATA_REFRESH", 7 * 86400)
max_datasets <- function() max(1L, as.integer(setting("CIS_MCP_MAX_DATASETS", 4)))

# -------------------------------------------------------------------- helpers

`%||%` <- function(a, b) if (is.null(a)) b else a

# Errors the assistant can act on: the message says what to do next.
blocked <- function(fmt, ...) {
  msg <- paste0("BLOCKED: ", sprintf(fmt, ...))
  stop(structure(class = c("cis_blocked", "error", "condition"), list(message = msg, call = NULL)))
}

# trimws() is slow on long texts; PCRE is not.
trim <- function(x) gsub("^\\s+|\\s+$", "", x, perl = TRUE)

# Lower case without accents, one character for one character.
normalise_text_keep_length <- function(x) {
  chartr(
    paste0(
      "\u00e0\u00e1\u00e2\u00e4\u00e8\u00e9\u00ea\u00eb",
      "\u00ec\u00ed\u00ee\u00ef\u00f2\u00f3\u00f4\u00f6\u00f9\u00fa\u00fb\u00fc\u00e7\u00f1\u00b7\u2019"
    ),
    "aaaaeeeeiiiioooouuuucn.'", tolower(enc2utf8(as.character(x)))
  )
}

normalise_text <- function(x) trim(normalise_text_keep_length(x))

normalise_code <- function(code) {
  s <- sub("^(CIS|ESTUDIO|MD)\\s*", "", toupper(trimws(format(code, scientific = FALSE))))
  s <- sub("^0+(?=.)", "", s, perl = TRUE)
  if (length(s) != 1 || !grepl("^[0-9]{1,5}$", s)) {
    blocked("'%s' is not a valid CIS study code, such as 3505.", paste(code, collapse = ", "))
  }
  s
}
