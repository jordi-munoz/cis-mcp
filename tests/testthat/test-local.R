# Checks on real barometers, run only where CIS_MCP_TEST_DATA points to a folder
# that holds them. The expected values were calculated outside the package.

local_barometer <- function(code, env = parent.frame()) {
  dir <- Sys.getenv("CIS_MCP_TEST_DATA")
  skip_if(!nzchar(dir), "CIS_MCP_TEST_DATA is not set")
  withr::local_envvar(CIS_MCP_DATA_DIR = dir, .local_envir = env)
  skip_if(is.null(user_file(code)), paste("study", code, "is not in the folder"))
  load_study(code)
}

test_that("study 3505 gives the right mean ideology and vote intention by default", {
  ds <- local_barometer("3505")
  res <- svy_mean(ds, "ESCIDEOL")
  expect_equal(res$overall$mean, 4.7777)
  expect_equal(res$overall$n_unweighted, 3872)
  expect_equal(res$method$weight, "PESO")
  vote <- svy_frequencies(ds, "INTENCIONG")
  expect_equal(round(vapply(vote$rows[1:3], `[[`, numeric(1), "percent"), 1), c(23.5, 18.5, 11.2))
  expect_false(is.null(vote$vote_notice))
})

test_that("the weight is found in the barometers that ceo-mcp's rules missed", {
  for (code in c("3510", "3514", "3517", "3524", "3546", "3577", "3582")) {
    expect_equal(detect_weight(local_barometer(code)), "PESO")
  }
  expect_equal(detect_weight(local_barometer("3528")), "PESO_V2")
})

test_that("vote intention by autonomous community gives a table", {
  res <- svy_crosstab(local_barometer("3505"), "INTENCIONGR", "CCAA")
  expect_gt(length(res$columns), 16)
  expect_false(is.null(res$association$note))
})
