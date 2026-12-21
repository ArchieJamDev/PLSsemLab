# Packaging rules of 1.3.0, from the jamovi reviews of the sibling modules.
# ES: Reglas de empaquetado de 1.3.0, tomadas de las revisiones de jamovi.

manifest <- function() {
  p <- testthat::test_path("..", "..", "jamovi", "0000.yaml")
  readLines(p, warn = FALSE, encoding = "UTF-8")
}

test_that("the menu icon is declared only under menuIcons", {
  lines <- manifest()
  expect_false(any(grepl("^icon:", lines)))
  expect_true(any(grepl("^menuIcons:", lines)))
  icon_line <- grep("^\\s+PLS-SEM Lab:", lines, value = TRUE)
  expect_length(icon_line, 1)
  icon_path <- sub("^\\s+PLS-SEM Lab:\\s*", "", icon_line)
  expect_true(file.exists(file.path(testthat::test_path("..", "..", "jamovi"), icon_path)))
})

test_that("the PNG icon is no longer packaged", {
  expect_false(file.exists(testthat::test_path("..", "..", "jamovi", "assets", "plssemlab-icon.png")))
})

test_that("minApp is 28.14.0 (Svg, Text and vector images need 28.3)", {
  expect_true(any(grepl("^minApp: 28\\.14\\.0$", manifest())))
})

test_that("the version is the same in every file that carries it", {
  root <- testthat::test_path("..", "..")
  v_desc <- sub("^Version:\\s*", "", grep("^Version:", readLines(file.path(root, "DESCRIPTION")), value = TRUE))
  v_manifest <- sub("^version:\\s*", "", grep("^version:", manifest(), value = TRUE)[1])
  v_analysis <- gsub("'", "", sub("^version:\\s*", "", grep("^version:", readLines(file.path(root, "jamovi", "plssem.a.yaml")), value = TRUE)))
  expect_equal(v_desc, v_manifest)
  expect_equal(v_desc, v_analysis)
})

test_that("the module description stays under 500 characters", {
  lines <- manifest()
  start <- grep("^description: >", lines)[1]
  body <- character()
  for (ln in lines[-seq_len(start)]) {
    if (!grepl("^  ", ln)) break
    body <- c(body, trimws(ln))
  }
  expect_lt(nchar(paste(body, collapse = " ")), 500)
})
