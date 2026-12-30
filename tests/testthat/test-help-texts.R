# The Help texts option: every fixed text of the report (the one that does not
# change with the data) follows it, and it is off by default.
# ES: La opción Ayudas: todo texto fijo del informe (el que no cambia con los
# datos) la sigue, y está desactivada por defecto.

read_jamovi <- function(file) {
  readLines(testthat::test_path("..", "..", "jamovi", file), warn = FALSE, encoding = "UTF-8")
}

test_that("Help texts is one checkbox of Report Content, off by default", {
  a <- read_jamovi("plssem.a.yaml")
  i <- grep("^  - name: showHelp$", a)
  expect_length(i, 1)
  expect_true(any(grepl("^    default: false$", a[i:(i + 3)])))
  u <- read_jamovi("plssem.u.yaml")
  expect_gt(grep("name: showHelp", u), grep("label: Report Content", u))
  expect_false(any(grepl("showGuides|showExplanations", c(a, u, read_jamovi("plssem.r.yaml")))))
})

test_that("every guide block follows Help texts, and the choices have their own option", {
  r <- paste(read_jamovi("plssem.r.yaml"), collapse = "\n")
  expect_equal(lengths(regmatches(r, gregexpr("Guide\n +title: [^\n]+\n +type: Text\n +visible: \\(showHelp", r))), 17)
  expect_match(r, "visible: \\(showChoicesGuide\\)")
  # The introduction says what is missing, so its block is always there.
  # ES: la introducción dice qué falta, así que su bloque siempre está.
  expect_match(r, "name: intro\n    title: PLS-SEM\n    type: Text\n\n")
})

test_that("an incomplete model always says what is missing; the welcome text is a help text", {
  one <- list(reflective = list(block("COMP", paste0("comp_", 1:3))), formative = list(), structural = list())
  intro <- function(...) runPlssem(corpRepData(), one, ...)$results$intro$content
  expect_match(intro(), "Define at least two constructs")
  expect_no_match(intro(), "estimates relationships between constructs")
  expect_match(intro(showHelp = TRUE), "Define at least two constructs")
  expect_match(intro(showHelp = TRUE), "estimates relationships between constructs")
})

test_that("Help texts adds the fixed texts and changes nothing else", {
  fixed <- c("Common misreading", "As a rough guide", "The map is descriptive", "Next step: for the priority",
             "Predictive power and explanatory power")
  run <- function(...) runPlssem(corpRepData(), simpleModel(), ipma = TRUE, predictRun = TRUE, predictReps = 1, ...)
  off <- run(); on <- run(showHelp = TRUE)
  text <- function(a) a$results$interpretation$content
  for (f in fixed) {
    expect_no_match(text(off), f)
    expect_match(text(on), f)
  }
  # what depends on the data is in both
  # ES: lo que depende de los datos está en ambos
  for (f in c("The largest path is", "What to Do Now")) {
    expect_match(text(off), f)
    expect_match(text(on), f)
  }
  expect_identical(off$results$keySummary$content, on$results$keySummary$content)
  notes <- function(a) names(a$results$predictSection$predict$notes)
  expect_setequal(setdiff(notes(on), notes(off)), "q2")
  expect_true(all(c("cv", "metric") %in% notes(off)))
  expect_false(off$results$reproducibility$visible)
  expect_true(off$results$reproducibilityCode$visible)
  expect_true(on$results$reproducibility$visible)
})

test_that("the Spanish names are the ones Archie asked for", {
  po <- paste(read_jamovi(file.path("i18n", "es.po")), collapse = "\n")
  expect_match(po, 'msgid "Help texts"\nmsgstr "Ayudas"', fixed = TRUE)
  expect_match(po, 'msgid "Report Content"\nmsgstr "Contenido del reporte"', fixed = TRUE)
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
               "ncaGuide", "cipmaGuide", "mgaGuide", "interpretation", "reproducibility"))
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
  a <- runPlssem(corpRepData(), simpleModel(), showChoicesGuide = TRUE)
  for (x in list(a$results$keySummary$content, a$results$interpretation$content,
                 a$results$choicesGuide$content))
    expect_false(grepl("<p>|<strong>|<li>|<ul>|<h3>|<div>", x))
  expect_match(a$results$keySummary$content, "^\\*\\*")
  expect_match(a$results$keySummary$content, "\n- ", fixed = FALSE)
})
