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

## delete_spotlight_svgs -------------------------------------------------------
test_that("delete_spotlight_svgs deletes every SVG in the Images folder", {
  local_test_dir()

  make_images(c(
    "North_East_90362_Persons.svg",
    "North_East_90366_Male.svg",
    "London_90362_Persons.svg"
  ))

  deleted <- delete_spotlight_svgs()

  expect_length(deleted, 3)
  expect_length(list.files(images_dir), 0)
})

test_that("delete_spotlight_svgs leaves the Images folder in place", {
  local_test_dir()

  make_images("North_East_90362_Persons.svg")

  delete_spotlight_svgs()

  expect_true(dir.exists(images_dir))
})

test_that("delete_spotlight_svgs does nothing when there are no SVGs", {
  local_test_dir()

  expect_no_error(
    deleted <- delete_spotlight_svgs(images_dir = "not_a_folder")
  )
  expect_length(deleted, 0)
})
