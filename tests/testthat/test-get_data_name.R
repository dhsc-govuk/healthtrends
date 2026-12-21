# Helper: write a temporary config file and point the config package at it,
# activating "production" as set_config() does. local_envvar restores
# R_CONFIG_FILE / R_CONFIG_ACTIVE when the test ends.
local_test_config <- function(production_lines, env = parent.frame()) {
  config_path <- withr::local_tempfile(fileext = ".yaml", .local_envir = env)

  writeLines(
    c(
      "default:",
      "  placeholder: TRUE",
      "production:",
      "  api_url: \"https://fingertips.phe.org.uk/api/\"",
      "  output_path: \"./output\"",
      production_lines
    ),
    config_path
  )

  withr::local_envvar(
    R_CONFIG_FILE = config_path,
    R_CONFIG_ACTIVE = "production",
    .local_envir = env
  )

  config_path
}

test_that("data_name is read from the config", {
  local_test_config("  data_name: \"test_data.rds\"")

  expect_equal(get_data_name(), "test_data.rds")
})

test_that("data_name defaults to health_trends_data.rds when not in config", {
  local_test_config(character())

  expect_equal(get_data_name(), "health_trends_data.rds")
})

test_that("get_data_path() uses data_name from the config by default", {
  local_test_config("  data_name: \"test_data.rds\"")

  expect_equal(get_data_path(), file.path("./output", "test_data.rds"))
})

test_that("data_name without .rds extension errors", {
  local_test_config("  data_name: \"test_data.csv\"")

  expect_error(get_data_name(), "must be a single file name ending in")
})

test_that("data_name that is a path errors", {
  local_test_config("  data_name: \"data/test_data.rds\"")

  expect_error(get_data_name(), "must be a single file name ending in")
})

test_that("data_name with more than one value errors", {
  local_test_config(c(
    "  data_name:",
    "    - \"a.rds\"",
    "    - \"b.rds\""
  ))

  expect_error(get_data_name(), "must be a single file name ending in")
})

test_that("get_data() no longer has a data_name argument", {
  expect_false("data_name" %in% names(formals(get_data)))
})
