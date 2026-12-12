# The tests never read or write the user's cache, settings or downloaded
# files, and never contact the CIS.
withr::local_envvar(
  CIS_MCP_CACHE_DIR = withr::local_tempdir(.local_envir = testthat::teardown_env()),
  CIS_MCP_DATA_DIR = NA, CIS_MCP_MIN_BASE = NA, CIS_MCP_SUPPRESS_BASE = NA,
  .local_envir = testthat::teardown_env()
)
