# Entry points.

#' Run the MCP server
#'
#' Clients start it with `Rscript -e "cismcp::serve()"`.
#'
#' @param type `"stdio"` (default) for a client on the same computer, or `"http"`.
#' @param ... Passed to [mcptools::mcp_server()], for example `port` with `"http"`.
#' @return Does not return while the server runs.
#' @export
serve <- function(type = c("stdio", "http"), ...) {
  mcptools::mcp_server(tools = cis_tools(), type = match.arg(type), session_tools = FALSE, ...)
}

#' Check the installation
#'
#' Looks up a study in the CIS catalogue and reads its technical sheet. It does
#' not download microdata.
#'
#' @param study Study number.
#' @return The study's details, invisibly.
#' @export
check <- function(study = "3505") {
  cat("Cache directory:", cache_dir(), "\n")
  record <- get_study(study)
  cat(sprintf("Study %s: %s (%s)\n", record$code, record$title, record$date %||% "no date"))
  cat("  documents:", paste(names(record$documents), collapse = ", "), "\n")
  cat("  microdata:", if (record$microdata$published) "published" else "not published")
  cat(if (record$microdata$on_this_computer) ", on this computer\n" else "\n")
  if (length(record$documents$technical_sheet)) {
    sheet <- read_document(study, "technical_sheet")
    cat(sprintf("  technical sheet: %d pages\n", sheet$pages_total %||% 0L))
  }
  cat("Terms of use for microdata:", if (terms_accepted()) "accepted\n" else "not accepted yet (see ?accept_cis_terms)\n")
  invisible(record)
}
