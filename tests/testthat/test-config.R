test_that("settings come from the environment, with their type", {
  withr::local_envvar(CIS_MCP_HTTP_TIMEOUT = "5", CIS_MCP_MAX_DATASETS = "0")
  expect_equal(http_timeout(), 5)
  expect_equal(max_datasets(), 1)
  withr::local_envvar(CIS_MCP_HTTP_TIMEOUT = NA)
  expect_equal(http_timeout(), 60)
})

test_that("the cache is in the user's profile unless set", {
  withr::local_envvar(CIS_MCP_CACHE_DIR = "/tmp/cis")
  expect_equal(cache_dir(), "/tmp/cis")
  withr::local_envvar(CIS_MCP_CACHE_DIR = NA, XDG_CACHE_HOME = "/x")
  expect_equal(cache_dir(), "/x/cis-mcp")
  withr::local_envvar(XDG_CACHE_HOME = NA)
  expect_match(cache_dir(), "[.]cache/cis-mcp$")
})

test_that("study codes are normalised, and anything else is refused", {
  expect_equal(normalise_code("CIS 03505"), "3505")
  expect_equal(normalise_code(3505), "3505")
  expect_equal(normalise_code("MD3505"), "3505")
  expect_equal(normalise_code("estudio 3505"), "3505")
  for (bad in list("abc", "", "3505/..", "123456", c("1", "2"), NA)) expect_error(normalise_code(bad), "^BLOCKED")
})

test_that("text is compared without accents or case", {
  expect_equal(normalise_text("  Intención de VOTO "), "intencion de voto")
})
