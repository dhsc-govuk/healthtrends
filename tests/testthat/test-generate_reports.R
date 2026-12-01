# ---------------------------------------------------------------------------- #
# Deleting spotlight chart SVGs ----
# ---------------------------------------------------------------------------- #
# Every test here runs in a temporary directory (local_test_dir() is in
# helper-functions.R), so the fake SVGs never land in tests/testthat.

images_dir <- file.path("healthtrendsfiles", "Images")

# Creates empty files in the Images folder, standing in for the charts
# spotlight_chart() saves during a render
make_images <- function(file_names) {
  dir.create(images_dir, recursive = TRUE, showWarnings = FALSE)
  file.create(file.path(images_dir, file_names))
  invisible(file_names)
}

remaining_images <- function() {
  list.files(images_dir)
}

## delete_spotlight_svgs -------------------------------------------------------
test_that("delete_spotlight_svgs deletes only the charts for the given area", {
  local_test_dir()

  make_images(c(
    "North_East_90362_Persons.svg",
    "North_East_90366_Male.svg",
    "North_East_Lincolnshire_90362_Persons.svg", # different area, same start
    "London_90362_Persons.svg",                  # different area
    "North_East_logo.svg",                       # no indicator ID, not a chart
    "North_East_90362_Persons.png"               # not an SVG
  ))

  deleted <- delete_spotlight_svgs("North East")

  expect_setequal(
    basename(deleted),
    c("North_East_90362_Persons.svg", "North_East_90366_Male.svg")
  )
  expect_setequal(
    remaining_images(),
    c(
      "North_East_Lincolnshire_90362_Persons.svg",
      "London_90362_Persons.svg",
      "North_East_logo.svg",
      "North_East_90362_Persons.png"
    )
  )
})

test_that("delete_spotlight_svgs matches area names with punctuation as plain text", {
  local_test_dir()

  make_images(c(
    "St._Helens_90362_Persons.svg",
    "StX_Helens_90362_Persons.svg", # would match if "." were treated as regex
    "Bristol,_City_of_90362_Persons.svg"
  ))

  delete_spotlight_svgs("St. Helens")
  delete_spotlight_svgs("Bristol, City of")

  expect_equal(remaining_images(), "StX_Helens_90362_Persons.svg")
})

test_that("delete_spotlight_svgs does nothing when there are no charts", {
  local_test_dir()

  expect_no_error(
    deleted <- delete_spotlight_svgs("North East", images_dir = "not_a_folder")
  )
  expect_length(deleted, 0)
})


## try_catch_summary_page ------------------------------------------------------
# quarto_render() is mocked: the fake render saves two chart SVGs, as
# spotlight_chart() would, then either writes the page or fails.
fake_render <- function(fail = FALSE) {
  function(...) {
    make_images(c("North_East_90362_Persons.svg", "North_East_90366_Male.svg"))

    if (fail) {
      stop("render failed")
    }

    writeLines("<html></html>", file.path("healthtrendsfiles", "output.html"))
    invisible(NULL)
  }
}

run_summary_page <- function() {
  try_catch_summary_page(
    area_code = "E12000001",
    area_name = "North East",
    output_path = "output",
    data_name = "health_trends_data.rds"
  )
}

test_that("try_catch_summary_page deletes the chart SVGs after rendering", {
  local_test_dir()
  dir.create("output")
  make_images("London_90362_Persons.svg") # another area's chart, must stay

  testthat::local_mocked_bindings(
    quarto_render = fake_render(),
    .package = "quarto"
  )

  expect_output(result <- run_summary_page(), "completed")

  expect_true(result)
  expect_true(file.exists(file.path("output", "North_East", "overview.html")))
  expect_equal(remaining_images(), "London_90362_Persons.svg")
})

test_that("try_catch_summary_page deletes the chart SVGs when the render fails", {
  local_test_dir()
  dir.create("output")

  testthat::local_mocked_bindings(
    quarto_render = fake_render(fail = TRUE),
    .package = "quarto"
  )

  result <- run_summary_page()

  # the error is returned as a row for error_list.csv, not thrown
  expect_type(result, "character")
  expect_equal(result[1:2], c("Summary", "E12000001"))
  expect_match(result[3], "render failed")

  expect_length(remaining_images(), 0)
})
