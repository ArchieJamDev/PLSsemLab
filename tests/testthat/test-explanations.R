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
  expect_match(r, "name: intro\\n    title: PLS-SEM\\n    type: Text\\n\\n")
})

test_that("an incomplete model is explained even with Explanations off", {
  b <- paste(readLines(testthat::test_path("..", "..", "R", "plssem.b.R"), warn = FALSE, encoding = "UTF-8"),
             collapse = "\n")
  # The welcome text follows Explanations; the sentence of what is missing does not.
  # ES: el texto de bienvenida sigue a Explicaciones; la frase de lo que falta, no.
  expect_true(grepl("if (isTRUE(self$options$showExplanations))\n                    .pl_md_join(.pl_md_block(txt(\"what\"))", b, fixed = TRUE))
  expect_true(grepl(".pl_md_strong(txt(need))", b, fixed = TRUE))
})

test_that("Explanations is translated to Spanish", {
  po <- paste(read_jamovi(file.path("i18n", "es.po")), collapse = "\n")
  expect_match(po, 'msgid "Explanations"\nmsgstr "Explicaciones"', fixed = FALSE)
})

test_that("the prose results are native Text with Markdown, no HTML", {
  r <- read_jamovi("plssem.r.yaml")
  type_of <- function(nm) {
    i <- grep(paste0("^\\s*- name:\\s+", nm, "\\s*$"), r)[1]
    sub("^\\s*type:\\s+", "", r[i + grep("^\\s*type:", r[(i + 1):(i + 6)])[1]])
  }
  for (nm in c("intro", "keySummary", "bootStatus", "choicesGuide", "modelGuide", "measurementGuide",
               "reliabilityGuide", "htmtGuide", "vifGuide", "hocGuide", "pathsGuide", "structuralGuide",
               "mediationGuide", "moderationGuide", "fitGuide", "predictGuide", "compareGuide", "ipmaGuide",
               "ncaGuide", "mgaGuide", "interpretation", "reproducibility"))
    expect_equal(type_of(nm), "Text", info = nm)
  # The state caches stay Html: they hold data, not prose.
  expect_equal(type_of("cacheStore"), "Html")
  md <- get(".pl_md_escape", envir = asNamespace("PLSsemLab"))
  expect_equal(md("rho_A * f^2 <x>"), "rho\\_A \\* f^2 &lt;x>")
  expect_equal(md("- item"), "\\- item")
  desc <- readLines(testthat::test_path("..", "..", "DESCRIPTION"), warn = FALSE)
  expect_match(desc[grep("jmvcore", desc)[1]], "28.3")
})

test_that("the prose of a run is Markdown", {
  a <- runPlssem(corpRepData(), simpleModel())
  for (x in list(a$results$keySummary$content, a$results$interpretation$content,
                 a$results$choicesGuide$content))
    expect_false(grepl("<p>|<strong>|<li>|<ul>|<h3>|<div>", x))
  expect_match(a$results$keySummary$content, "^\\*\\*")
  expect_match(a$results$keySummary$content, "\n- ", fixed = FALSE)
})
