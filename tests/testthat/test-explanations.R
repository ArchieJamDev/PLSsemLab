# The Explanations option (AssumptionsLab's rule): on by default, and every
# explanation block follows it in plssem.r.yaml.
# ES: La opción Explicaciones: activada por defecto, y cada bloque de explicación
# la sigue en plssem.r.yaml.

read_jamovi <- function(file) {
  readLines(testthat::test_path("..", "..", "jamovi", file), warn = FALSE, encoding = "UTF-8")
}

test_that("showExplanations exists and is on by default", {
  a <- read_jamovi("plssem.a.yaml")
  i <- grep("^  - name: showExplanations$", a)
  expect_length(i, 1)
  expect_true(any(grepl("^    default: true$", a[i:(i + 3)])))
})

test_that("the interface offers the Explanations checkbox", {
  expect_true(any(grepl("name: showExplanations", read_jamovi("plssem.u.yaml"))))
})

test_that("the introduction and every guide block follow Explanations", {
  r <- paste(read_jamovi("plssem.r.yaml"), collapse = "\n")
  # No guide block may depend on showGuides alone any more.
  # ES: Ningún bloque de guía depende solo de showGuides.
  expect_false(grepl("visible: \\(showGuides", r))
  n_follow <- lengths(regmatches(r, gregexpr("visible: \\(showExplanations && showGuides", r)))
  expect_equal(n_follow, 16)
  expect_match(r, "visible: \\(showExplanations && showChoicesGuide\\)")
  # The introduction says what is missing, so it never depends on Explanations.
  # ES: la introducción dice qué falta, así que no depende de Explicaciones.
  expect_match(r, "name: intro\\n    title: PLS-SEM\\n    type: Html\\n\\n")
})

test_that("an incomplete model is explained even with Explanations off", {
  b <- paste(readLines(testthat::test_path("..", "..", "R", "plssem.b.R"), warn = FALSE, encoding = "UTF-8"),
             collapse = "\n")
  # The welcome text follows Explanations; the sentence of what is missing does not.
  # ES: el texto de bienvenida sigue a Explicaciones; la frase de lo que falta, no.
  expect_true(grepl("if (isTRUE(self$options$showExplanations))\n                    paste0(.pl_html_block(txt(\"what\"))", b, fixed = TRUE))
  expect_true(grepl("\"<p><strong>\", .pl_html_escape(txt(need))", b, fixed = TRUE))
})

test_that("Explanations is translated to Spanish", {
  po <- paste(read_jamovi(file.path("i18n", "es.po")), collapse = "\n")
  expect_match(po, 'msgid "Explanations"\nmsgstr "Explicaciones"', fixed = FALSE)
})
