# Numbers stay numbers (jamovi's review of AssumptionsLab and EGAnetLab): a value
# that cannot be computed leaves an empty cell and a footnote says why; no dash
# is written into a numeric column.
# ES: Los números siguen siendo números: un valor que no se puede calcular deja la
# celda vacía y una nota explica por qué; no se escribe una raya en una columna numérica.

source_lines <- function(file) {
  readLines(testthat::test_path("..", "..", "R", file), warn = FALSE, encoding = "UTF-8")
}

test_that("no dash is written into a numeric cell", {
  b <- source_lines("plssem.b.R")
  dashed <- grep("\"\\\\u2014\"", b, value = TRUE)
  # only the text columns keep a dash: pathSig (NCA) and preferred (comparison)
  expect_true(all(grepl("pathSig|preferred", dashed)), info = paste(dashed, collapse = "\n"))
})

test_that("each empty numeric cell has its footnote", {
  b <- paste(source_lines("plssem.b.R"), collapse = "\n")
  t <- paste(source_lines("texts.R"), collapse = "\n")
  expect_match(b, "med_no_direct", fixed = TRUE)
  expect_match(t, "med_no_direct", fixed = TRUE)
  expect_match(t, "An empty cell: the path is left out of the competing model", fixed = TRUE)
  expect_match(t, "no seed and no blocks are needed", fixed = TRUE)
})

test_that("the new notes are in the Spanish catalogue", {
  po <- paste(readLines(testthat::test_path("..", "..", "jamovi", "i18n", "es.po"),
                        warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(po, "Celda vac\u00eda en Directo", fixed = TRUE)
  expect_match(po, "Celda vac\u00eda: la ruta queda fuera", fixed = TRUE)
  expect_match(po, "no hacen falta semilla ni bloques", fixed = TRUE)
})
