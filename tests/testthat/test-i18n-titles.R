# Every title and label the user sees must have its own entry in es.po:
# jamovi translates with the exact string, capital letters included, so
# "Key findings" is not found when only "Key Findings" is listed. Eight option
# titles reached 1.3.0 in English in the options panel for that reason.
# ES: Cada título y etiqueta visible debe tener su entrada en es.po: jamovi
# traduce con la cadena exacta, mayúsculas incluidas. Ocho títulos de opciones
# llegaron en inglés al panel por eso.

test_that("every option, result and interface title has a Spanish entry", {
  po <- readLines(testthat::test_path("..", "..", "jamovi", "i18n", "es.po"),
                  warn = FALSE, encoding = "UTF-8")
  ids <- sub('^msgid "(.*)"$', "\\1", grep('^msgid "', po, value = TRUE))
  titles <- function(file) {
    x <- readLines(testthat::test_path("..", "..", "jamovi", file),
                   warn = FALSE, encoding = "UTF-8")
    x <- grep("^\\s*(- )?(title|label): ", x, value = TRUE)
    x <- sub("^\\s*(- )?(title|label): ", "", x)
    x <- trimws(gsub("^['\"]|['\"]$", "", trimws(x)))
    unique(x[nzchar(x) & !grepl("^\\$", x)])
  }
  for (f in c("plssem.a.yaml", "plssem.r.yaml", "plssem.u.yaml")) {
    missing <- setdiff(titles(f), ids)
    expect_equal(missing, character(0), info = paste0(f, ": ", paste(missing, collapse = " | ")))
  }
})

test_that("es.po has no repeated entry", {
  po <- readLines(testthat::test_path("..", "..", "jamovi", "i18n", "es.po"),
                  warn = FALSE, encoding = "UTF-8")
  ids <- grep('^msgid "', po, value = TRUE)
  expect_equal(ids[duplicated(ids)], character(0))
})

# Archie, 2026-12-21: one acronym in Spanish, AFCMG (análisis factorial
# confirmatorio multigrupo); MGCFA stays in English only.
# ES: una sola sigla en español, AFCMG; MGCFA queda solo en inglés.
test_that("the Spanish texts say AFCMG, never MGCFA", {
    po <- readLines(testthat::test_path("..", "..", "jamovi", "i18n", "es.po"), encoding = "UTF-8", warn = FALSE)
    expect_length(grep("^msgstr .*MGCFA", po, value = TRUE), 0)
})
