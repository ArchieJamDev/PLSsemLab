# -----------------------------------------------------------------------------
# PLSsemLab
# A jamovi module for partial least squares structural equation modeling and
# evidence-based methodological decision support.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of PLSsemLab, licensed under the GNU General Public
# License, version 3 or later. See https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Regression tests for the findings of jamovi's audits of the earlier modules
# of the suite (EGAnetLab, MokkenLab), applied to PLSsemLab before its own
# review: the restart signal is never swallowed, long resampling calls stop
# in the middle, tables keep their shape, whole translatable sentences.
# ES: Pruebas de regresión de los hallazgos de las auditorías de jamovi a
# los módulos anteriores de la suite, aplicados a PLSsemLab antes de su
# propia revisión.
# -----------------------------------------------------------------------------

# jamovi's checkpoint serializes the results with RProtoBuf when it flushes;
# outside jamovi a stub is enough.
# ES: El checkpoint de jamovi serializa con RProtoBuf; fuera de jamovi basta
# un sustituto.
RProtoBuf_serialize <- function(...) raw(0)
assign("RProtoBuf_serialize", RProtoBuf_serialize, envir = globalenv())

learnFirstModel <- function() list(
    reflective = lapply(c("LEAD", "AUT", "ENG", "PERF", "INT"), learnBlock),
    formative = list(learnBlock("RES")),
    structural = list(srow("ENG", "LEAD", "RES", "AUT"), srow("PERF", "ENG", "LEAD"), srow("INT", "ENG", "LEAD")))

# Runs .run() with a checkpoint that asks for a restart after `after` calls.
# ES: Corre .run() con un checkpoint que pide reiniciar tras `after` llamadas.
runWithRestart <- function(extra, after = 1) {
    m <- learnFirstModel()
    cls <- get("plssemClass", envir = asNamespace("PLSsemLab"))
    opts <- get("plssemOptions", envir = asNamespace("PLSsemLab"))
    a <- cls$new(options = do.call(opts$new, c(list(reflective = m$reflective, formative = m$formative,
                                                    structural = asRows(m)), extra)),
                 data = bundled("plssemlab_learning.csv"))
    a$init()
    calls <- 0
    a$.__enclos_env__$private$.checkpointCB <- function(results) {
        calls <<- calls + 1
        if (calls >= after) "restart" else NULL
    }
    err <- tryCatch({ a$run(); NULL }, error = function(e) e)
    list(error = err, calls = calls, analysis = a)
}

test_that(".pl_capture() lets jamovi's restart signal through", {
    restart <- jmvcore::createError("restarting", "restart")
    expect_error(PLSsemLab:::.pl_capture(stop(restart)), "restarting")
    r <- PLSsemLab:::.pl_capture(stop("a cSEM failure"))
    expect_equal(r$error, "a cSEM failure")
})

test_that("every long computation stops when jamovi asks for a restart", {
    skip_on_cran()
    cases <- list(
        bootstrap = list(bootstrap = TRUE, bootReps = 400),
        fit = list(fitTest = TRUE, fitReps = 199),
        predict = list(predictRun = TRUE, predictFolds = 5, predictReps = 2),
        multigroup = list(groupVar = "sector", mgaRun = TRUE, mgaPerm = 199, mgaBoot = 199))
    for (nm in names(cases)) {
        r <- runWithRestart(cases[[nm]])
        expect_true(inherits(r$error, "error"), info = nm)
        expect_true(PLSsemLab:::.pl_is_restart(r$error), info = nm)
    }
})

test_that("a restarted run is not cached", {
    skip_on_cran()
    r <- runWithRestart(list(fitTest = TRUE, fitReps = 199))
    st <- r$analysis$results$fitCacheStore$state
    expect_true(is.null(st) || length(st) == 0)
})

test_that("long cSEM resampling calls check in at every resample, with the same results", {
    skip_on_cran()
    d <- stats::na.omit(corpRepData())
    model <- "COMP <~ comp_1 + comp_2 + comp_3\nLIKE <~ like_1 + like_2 + like_3\nCUSL <~ cusl_1 + cusl_2 + cusl_3\nCUSL ~ COMP + LIKE"
    fit <- withDefaultRng(cSEM::csem(d, model, .PLS_modes = "modeA", .disattenuate = FALSE))
    ticks <- 0
    with_ticks <- withDefaultRng(PLSsemLab:::.pl_with_ticks(cSEM::testOMF(fit, .R = 60, .seed = 3),
                                                            function() ticks <<- ticks + 1, every = 0))
    plain <- withDefaultRng(cSEM::testOMF(fit, .R = 60, .seed = 3))
    expect_equal(ticks, 60)
    expect_identical(with_ticks$Information$Bootstrap_values, plain$Information$Bootstrap_values)
    expect_identical(with_ticks$Critical_value, plain$Critical_value)
    # a restart thrown from a tick stops cSEM in the middle
    # ES: un reinicio lanzado desde un tick detiene a cSEM a mitad de camino
    n <- 0
    expect_error(PLSsemLab:::.pl_with_ticks(cSEM::testOMF(fit, .R = 200, .seed = 3), function() {
        n <<- n + 1
        if (n == 5) stop(jmvcore::createError("restarting", "restart"))
    }, every = 0), "restarting")
    expect_lt(n, 200)
    # progressr's options are restored
    # ES: las opciones de progressr se restauran
    expect_null(getOption("progressr.handlers"))
})

test_that("tables have their final rows when .init() sees only the header of the data", {
    skip_on_cran()
    m <- learnFirstModel()
    d <- bundled("plssemlab_learning.csv")
    cls <- get("plssemClass", envir = asNamespace("PLSsemLab"))
    opts <- get("plssemOptions", envir = asNamespace("PLSsemLab"))
    args <- list(reflective = m$reflective, formative = m$formative, structural = asRows(m),
                 bootstrap = TRUE, bootReps = 100, fitTest = TRUE, fitReps = 99,
                 predictRun = TRUE, predictFolds = 5, predictReps = 1, ipma = TRUE,
                 groupVar = "sector", mgaRun = TRUE, mgaPerm = 99, mgaBoot = 99)
    tables <- function(g, path = "") {
        out <- list()
        for (it in g$items) {
            nm <- paste0(path, it$name)
            if (inherits(it, "Table")) out[[nm]] <- it$rowCount
            else if (inherits(it, "Group")) out <- c(out, tables(it, paste0(nm, "/")))
        }
        out
    }
    a0 <- cls$new(options = do.call(opts$new, args), data = d[0, , drop = FALSE])
    a0$init()
    a1 <- cls$new(options = do.call(opts$new, args), data = d)
    a1$init()
    a1$run()
    expect_equal(tables(a0$results), tables(a1$results))
})

test_that("the IPMA quadrant is one translatable sentence, also when not significant", {
    keys <- c("q_priority", "q_keep", "q_overkill", "q_low")
    lang <- PLSsemLab:::.pl_lang(get("plssemOptions", envir = asNamespace("PLSsemLab"))$new())
    for (k in keys) {
        whole <- PLSsemLab:::.pl_text(lang, "labels", paste0(k, "_ns"))
        expect_match(whole, "total effect not significant", fixed = TRUE)
        expect_true(startsWith(whole, PLSsemLab:::.pl_text(lang, "labels", k)))
    }
    src <- testthat::test_path("..", "..", "R", "plssem.b.R")
    if (file.exists(src)) expect_false(any(grepl("ipma_ns_suffix", readLines(src), fixed = TRUE)))
})

test_that("the reading guides are off by default and plot settings wait for their plot", {
    opts <- get("plssemOptions", envir = asNamespace("PLSsemLab"))$new()
    expect_false(opts$showHelp)
    expect_false(opts$showChoicesGuide)
    skip_if_not_installed("yaml")
    ui <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi", "plssem.u.yaml"))
    flat <- function(x) if (is.list(x)) c(list(x), unlist(lapply(x, flat), recursive = FALSE)) else list()
    nodes <- Filter(function(n) is.list(n) && !is.null(n$name), flat(ui))
    diagram <- c("diagramLayout", "diagramTitle", "diagramIndicators", "latentSize", "edgeLabels")
    for (n in nodes) if (isTRUE(n$name %in% diagram)) expect_match(n$enable, "pathDiagram", info = n$name)
})

test_that("the bootstrap record is also a numeric table", {
    skip_on_cran()
    m <- learnFirstModel()
    a <- runPlssem(bundled("plssemlab_learning.csv"), m, bootstrap = TRUE, bootReps = 300, bootSeed = 11)
    bs <- a$results$bootSummary$asDF
    expect_equal(nrow(bs), 1)
    expect_equal(bs$requested, 300)
    expect_equal(bs$seed, 11)
    expect_equal(bs$block, 200)
    expect_equal(bs$level, 0.95)
    expect_true(bs$admissible <= bs$drawn && bs$admissible > 0)
    expect_false(a$results$bootStatus$visible)  # the record is the table (jamovi review)
})

test_that("the caches stay small: entries and bytes are capped", {
    fake <- new.env()
    fake$state <- NULL
    fake$setState <- function(x) fake$state <- x
    big <- function(i) function() list(summary = list(i = i, x = stats::runif(40000)))  # ~0.3 MB each
    for (i in 1:6) PLSsemLab:::.pl_cached_bootstrap(fake, list("k", i), big(i),
                                                    max_entries = PLSsemLab:::.PL_CACHE_BOOT$entries,
                                                    max_bytes = PLSsemLab:::.PL_CACHE_BOOT$bytes)
    expect_lte(length(fake$state), 3)
    expect_lte(length(serialize(fake$state, NULL)), 1.5 * 1024^2)
    # the newest entries are the ones kept
    # ES: se conservan las entradas más recientes
    expect_equal(fake$state[[length(fake$state)]]$summary$i, 6)
    expect_lte(PLSsemLab:::.PL_CACHE_BOOT$bytes + 3 * PLSsemLab:::.PL_CACHE_SMALL$bytes, 2 * 1024^2)
})

test_that("column super-titles follow jamovi's language", {
    skip_on_cran()
    withr::local_envvar(c(LANGUAGE = "es"))
    a <- runPlssem(corpRepData(), simpleModel(), bootstrap = TRUE, bootReps = 100)
    cols <- a$results$measurementSection$measurement$columns
    st <- unlist(lapply(cols, function(c) if (length(c$superTitle)) c$superTitle))
    expect_true("IC de la carga" %in% st)
    expect_false("Loading CI" %in% st)
})

test_that("every reference the module cites is in docs/Bibliography.md", {
    refs_file <- testthat::test_path("..", "..", "jamovi", "00refs.yaml")
    bib_file <- testthat::test_path("..", "..", "docs", "Bibliography.md")
    skip_if_not(file.exists(refs_file) && file.exists(bib_file))
    skip_if_not_installed("yaml")
    refs <- yaml::read_yaml(refs_file)$refs
    bib <- tolower(paste(readLines(bib_file, encoding = "UTF-8"), collapse = " "))
    doi <- vapply(refs, function(r) tolower(sub("^https?://(dx\\.)?doi\\.org/", "", r$url)), "")
    expect_true(all(vapply(doi, function(d) grepl(d, bib, fixed = TRUE), TRUE)),
                info = paste(names(doi)[!vapply(doi, function(d) grepl(d, bib, fixed = TRUE), TRUE)], collapse = ", "))
})

# -----------------------------------------------------------------------------
# 1.3.0: the findings of jamovi's reviews of AssumptionsLab, EGAnetLab,
# MokkenLab, FiabilityLab and ItemSemanticLab that applied here, one test each.
# ES: 1.3.0: los hallazgos de las revisiones de jamovi a los módulos hermanos
# que aplicaban aquí, una prueba por hallazgo.
# -----------------------------------------------------------------------------

repoFile <- function(...) testthat::test_path("..", "..", ...)
rSources <- function() {
    files <- setdiff(list.files(repoFile("R"), pattern = "\\.R$", full.names = TRUE),
                     c(repoFile("R", "plssem.h.R"), repoFile("R", "00jmv.R")))
    unlist(lapply(files, readLines, encoding = "UTF-8", warn = FALSE))
}
# Every result declared in plssem.r.yaml, nested ones included.
# ES: Cada resultado declarado en plssem.r.yaml, también los anidados.
flatResults <- function(items) {
    out <- list()
    for (it in items) out <- c(out, list(it), if (is.list(it$items)) flatResults(it$items))
    out
}
# Name of every visible element that is not a notice. jamovi hides a Group that
# was switched off, but its `visible` field in R only looks at its children.
# ES: Nombre de cada elemento visible que no es un aviso. jamovi oculta un Group
# apagado, pero su campo `visible` en R solo mira a sus hijos.
off <- function(it) identical(it$.__enclos_env__$private$.visibleExpr, "FALSE")
shown <- function(group) {
    out <- character(0)
    for (it in group$items) {
        if (!isTRUE(it$visible) || off(it) || inherits(it, "Notice")) next
        out <- c(out, it$name, if (inherits(it, "Group")) shown(it))
    }
    out
}

test_that("before the model is complete only the introduction shows (EGAnetLab, ItemSemanticLab 1.7.0)", {
    one <- list(reflective = list(block("COMP", paste0("comp_", 1:3))), formative = list(), structural = list())
    two <- list(reflective = list(block("COMP", paste0("comp_", 1:3)), block("LIKE", paste0("like_", 1:3))),
                formative = list(), structural = list())
    for (m in list(one, two)) {
        a <- runPlssem(corpRepData(), m, bootstrap = TRUE, ipma = TRUE, pathDiagram = TRUE, showHelp = TRUE, showRepro = TRUE)
        expect_equal(setdiff(shown(a$results), "scoresOut"), "intro")
    }
})

test_that("visibility is only ever switched off from R, so nobody sees a guide they did not ask for (AssumptionsLab 1.8.1)", {
    code <- grep("^\\s*#", rSources(), value = TRUE, invert = TRUE)
    on <- grep("setVisible\\((TRUE|has_|any\\()", code, value = TRUE)
    expect_length(on, 0)
    a <- runPlssem(corpRepData(), extendedModel())
    expect_false(any(grepl("Guide$", setdiff(shown(a$results), "choicesGuide"))))
    b <- runPlssem(corpRepData(), extendedModel(), showHelp = TRUE)
    expect_true(all(c("reliabilityGuide", "htmtGuide", "vifGuide", "mediationGuide") %in% shown(b$results)))
})

test_that("a section that lacks a choice, or a table the settings rule out, is hidden with its reason (ItemSemanticLab 1.7.0)", {
    d <- corpRepData()
    d$servicetype <- factor(d$servicetype)
    a <- runPlssem(d, simpleModel(), missing = "mean", mgaRun = TRUE, mgcfa = TRUE, compareRun = TRUE)
    s <- shown(a$results)
    expect_false(any(c("mgaGroups", "micom", "mgcfa", "mga", "compare", "comparePaths") %in% s))
    # the headings stay, over the notice
    # ES: los títulos quedan, sobre el aviso
    expect_true(all(c("mgaSection", "compareSection") %in% s))
    expect_match(notApplyNotice(a, "mgaSection", "mgaGuide"), "Grouping Variable")
    expect_match(notApplyNotice(a, "compareSection", "compareGuide"), "two different models")
    b <- runPlssem(d, simpleModel(), missing = "mean", weightApproach = "maxvar", groupVar = "servicetype",
                   mgaRun = TRUE, mgcfa = TRUE)
    s <- shown(b$results)
    expect_false(any(c("micom", "mga") %in% s))
    expect_true(all(c("mgaGroups", "mgcfa") %in% s))
    expect_match(notApplyNotice(b, "mgaSection", "micom"), "MAXVAR")
})

test_that("every table and plot is cleared by all it depends on (ItemSemanticLab 1.3.0, AssumptionsLab 1.8.1)", {
    skip_if_not_installed("yaml")
    model <- c("reflective", "formative", "reflectiveHoc", "formativeHoc", "hocApproach", "structural",
               "estimator", "innerScheme", "weightApproach", "indicatorScale", "missing")
    flat <- flatResults(yaml::read_yaml(repoFile("jamovi", "plssem.r.yaml"))$items)
    names(flat) <- vapply(flat, `[[`, "", "name")
    cw <- function(it) unlist(if (is.null(it$template)) it$clearWith else it$template$clearWith)
    # Mardia's measures use the data only, not the estimation settings
    # ES: las medidas de Mardia usan solo los datos
    for (it in Filter(function(x) x$type %in% c("Table", "Image", "Array") && x$name != "mardia", flat))
        expect_true(all(model %in% cw(it)), info = it$name)
    # the reading of the IPMA says whether the total effect is significant
    # ES: la lectura del IPMA dice si el efecto total es significativo
    expect_true(all(c("bootstrap", "bootReps", "resampleMethod", "bootSeed", "ciLevel") %in% cw(flat$ipmaTable)))
})

test_that("bottleneck tables hold numbers; NN and NA are marks of empty cells (AssumptionsLab 1.7.1, EGAnetLab 1.0.1)", {
    a <- runPlssem(corpRepData(), simpleModel(), ncaRun = TRUE, ncaPerm = 99, ncaBottleneck = TRUE)
    t <- a$results$ncaSection$ncaBottlenecks$items[[2]]
    expect_equal(t$getColumn("c1")$type, "number")
    cells <- lapply(seq_len(t$rowCount), function(i) t$getCell(rowNo = i, col = "c1"))
    marked <- vapply(cells, function(x) length(x$symbols) > 0, TRUE)
    expect_true(any(marked) && any(!marked))
    for (x in cells[marked]) { expect_equal(x$value, ""); expect_true(x$symbols %in% c("NN", "NA")) }
    for (x in cells[!marked]) expect_true(is.numeric(x$value) && is.finite(x$value))
})

test_that("no text for the user names an R function or argument (MokkenLab 1.0.4)", {
    po <- readLines(repoFile("jamovi", "i18n", "es.po"), encoding = "UTF-8", warn = FALSE)
    texts <- c(grep("^msg(id|str) ", po, value = TRUE), grep("\\.\\(\"", readLines(repoFile("R", "texts.R"), encoding = "UTF-8"), value = TRUE))
    expect_length(grep("[A-Za-z0-9_.]+\\(\\)|calculate[A-Z0-9]|\\.PLS_modes|\\.disattenuate", texts, value = TRUE), 0)
})

test_that("no translatable text carries HTML and no package of Imports is checked at run time (AssumptionsLab 1.8.1)", {
    src <- rSources()
    literals <- unlist(regmatches(src, gregexpr("\\.\\(\"([^\"\\\\]|\\\\.)*\"\\)", src)))
    expect_gt(length(literals), 500)
    expect_length(grep("<[a-zA-Z/][^>]*>", literals, value = TRUE), 0)
    checks <- grep("requireNamespace\\(", src, value = TRUE)
    expect_true(all(grepl("jmvcore", checks)), info = paste(checks, collapse = "\n"))
})

test_that("the compiled catalogue is the one of es.po, with nothing untranslated (AssumptionsLab 1.7.0)", {
    skip_if_not_installed("jsonlite")
    js <- jsonlite::fromJSON(repoFile("inst", "i18n", "es.json"), simplifyVector = FALSE)$locale_data$messages
    js <- js[names(js) != ""]
    po <- readLines(repoFile("jamovi", "i18n", "es.po"), encoding = "UTF-8", warn = FALSE)
    text <- function(key) {
        x <- grep(paste0("^", key, " "), po, value = TRUE)
        vapply(sub(paste0("^", key, " "), "", x), function(s) jsonlite::fromJSON(paste0("[", s, "]"), simplifyVector = FALSE)[[1]], "", USE.NAMES = FALSE)
    }
    id <- text("msgid"); str <- text("msgstr")
    keep <- nzchar(id)
    expect_true(all(nzchar(str[keep])))
    expect_setequal(names(js), id[keep])
    expect_equal(unname(vapply(js[id[keep]], function(x) x[[1]], "")), str[keep])
})

test_that("citation() gives the installed version (EGAnetLab 1.0.8, AssumptionsLab 1.8.1)", {
    v <- as.character(utils::packageVersion("PLSsemLab"))
    cit <- utils::citation("PLSsemLab")
    expect_match(cit$note, v, fixed = TRUE)
    expect_match(format(cit, style = "text"), "10.5281/zenodo.24259622", fixed = TRUE)
    expect_match(cit$textVersion, v, fixed = TRUE)
})

test_that("every reference declared is attached to a result (AssumptionsLab 1.8.0)", {
    skip_if_not_installed("yaml")
    keys <- names(yaml::read_yaml(repoFile("jamovi", "00refs.yaml"))$refs)
    flat <- flatResults(yaml::read_yaml(repoFile("jamovi", "plssem.r.yaml"))$items)
    used <- unique(unlist(lapply(flat, function(x) c(x$refs, x$template$refs))))
    expect_equal(sort(setdiff(keys, used)), character(0))
    expect_equal(sort(setdiff(used, keys)), character(0))
})

test_that("the menu icon has one source and clean strokes of 2 to 4 (MokkenLab 1.0.5)", {
    expect_false(file.exists(repoFile("docs", "logo", "analysis-plssemlab.svg")))
    svg <- paste(readLines(repoFile("jamovi", "icons", "plssemlab.svg"), warn = FALSE), collapse = "\n")
    expect_false(grepl("metadata|c2pa|inkscape|sodipodi", svg))
    w <- as.numeric(regmatches(svg, gregexpr("(?<=stroke-width=\")[0-9.]+", svg, perl = TRUE))[[1]])
    expect_true(all(w >= 2 & w <= 4))
})

test_that("no method of the analysis is very long (EGAnetLab and MokkenLab audits)", {
    src <- readLines(repoFile("R", "plssem.b.R"), encoding = "UTF-8", warn = FALSE)
    starts <- grep("^        \\.[A-Za-z]+ = function", src)
    len <- diff(c(starts, length(src)))
    names(len) <- sub("^\\s+(\\.[A-Za-z]+) = function.*", "\\1", src[starts])
    expect_true(all(len <= 200), info = paste(names(len)[len > 200], collapse = ", "))
})

# Archie, 2026-12-22: 50 resamples in the fit test replaced the whole report
# with "fitReps must be between 99 and 1e+05 (is 50)". A number outside its
# limits leaves out its own section only, and the report says which one.
# ES: 50 réplicas en la prueba de ajuste sustituían todo el informe por un
# error. Un número fuera de sus límites deja fuera solo su propia sección.
limitText <- function(section, key)
    PLSsemLab:::.pl_text(PLSsemLab:::.pl_lang(get("plssemOptions", envir = asNamespace("PLSsemLab"))$new()), section, key)

allSections <- function(...) {
    args <- utils::modifyList(list(bootstrap = TRUE, bootReps = 100, fitTest = TRUE, fitReps = 99,
                                   predictRun = TRUE, predictFolds = 5, predictReps = 1,
                                   ncaRun = TRUE, ncaPerm = 99), list(...))
    do.call(runPlssem, c(list(corpRepData(), simpleModel()), args))
}

test_that("a number of resamples below its least leaves out its section only", {
    a <- allSections(fitReps = 50)
    expect_equal(a$status, "complete")
    r <- a$results
    expect_true(all(is.finite(r$structuralSection$paths$asDF$estimate)))
    expect_true(all(is.finite(r$structuralSection$paths$asDF$lower)))
    fit <- r$fitSection$fit
    expect_equal(fit$rowCount, 8)
    expect_true(all(fit$asDF$decision == "Not computable"))
    why <- fit$notes[["reason"]]$note
    expect_match(why, "between 99 and 100000 resamples", fixed = TRUE)
    expect_match(why, "the panel has 50.", fixed = TRUE)
    expect_equal(sum(noticesOf(a) == why), 1)
    expect_false(any(grepl("fitReps", noticesOf(a))))
})

test_that("99 is a valid number of resamples for the fit test", {
    a <- runPlssem(corpRepData(), simpleModel(), fitTest = TRUE, fitReps = 99)
    expect_true(all(is.finite(a$results$fitSection$fit$asDF$critical)))
    expect_null(a$results$fitSection$fit$notes[["reason"]])
})

test_that("every number with limits stops its own section and says so", {
    a <- allSections(bootReps = 99, fitLevel = 95, predictFolds = 1, predictReps = 0, ncaPerm = 98, showRepro = TRUE)
    expect_equal(a$status, "complete")
    expected <- c(sprintf(limitText("limits", "bootReps"), "100", "100000", "99"),
                  sprintf(limitText("limits", "fitLevel"), "0.8", "0.999", "95"),
                  sprintf(limitText("limits", "predictFolds"), "2", "20", "1"),
                  sprintf(limitText("limits", "predictReps"), "1", "100", "0"),
                  sprintf(limitText("limits", "ncaPerm"), "99", "100000", "98"))
    expect_true(all(expected %in% noticesOf(a)))
    r <- a$results
    expect_true(all(is.finite(r$structuralSection$paths$asDF$estimate)))
    expect_true(all(is.na(r$structuralSection$paths$asDF$lower)))
    expect_true(all(r$predictSection$cvpat$asDF$decision == "Not computable"))
    expect_true(all(r$ncaSection$ncaTable$asDF$verdict == "Not computable"))
    expect_equal(r$bootSummary$notes[["limits"]]$note, expected[1])
    # the reproducibility code leaves out what was not computed
    # ES: el código de reproducibilidad omite lo que no se calculó
    code <- r$reproducibilityCode$content
    expect_match(code, "cSEM::csem", fixed = TRUE)
    expect_no_match(code, "testOMF|nca_analysis|# Bootstrap:")
})

test_that("a number outside its limits does nothing while its analysis is not ticked", {
    a <- runPlssem(corpRepData(), simpleModel(), bootReps = 10, ciLevel = 95, fitReps = 50, fitLevel = 95,
                   predictFolds = 1, ncaPerm = 5, mgaPerm = 5, mgaBoot = 5)
    b <- runPlssem(corpRepData(), simpleModel())
    expect_equal(a$status, "complete")
    expect_equal(noticesOf(a), noticesOf(b))
    expect_equal(a$results$structuralSection$paths$asDF, b$results$structuralSection$paths$asDF)
})

test_that("the multigroup analysis keeps the invariance models with too few permutations", {
    a <- runPlssem(corpRepData(), simpleModel(), groupVar = "servicetype", mgaRun = TRUE, mgcfa = TRUE,
                   mgaPerm = 98, mgaBoot = 98)
    expect_equal(a$status, "complete")
    s <- a$results$mgaSection
    expect_true(all(s$mga$asDF$decision == "Not computable"))
    expect_true(any(is.finite(s$mgcfa$asDF$cfi)))
    expect_equal(sum(grepl("between 99 and 100000", noticesOf(a), fixed = TRUE)), 2)
})

test_that("the confidence level is checked for the jackknife, the number of resamples is not", {
    reason <- PLSsemLab:::.pl_limits_reason
    expect_null(reason("boot", list(resampleMethod = "jackknife", bootReps = 5, ciLevel = 0.95), limitText))
    expect_length(reason("boot", list(resampleMethod = "jackknife", bootReps = 5, ciLevel = 95), limitText), 1)
    expect_length(reason("boot", list(resampleMethod = "bootstrap", bootReps = 5, ciLevel = 95), limitText), 2)
})

# -----------------------------------------------------------------------------
# jamovi's audit of 1.3.1 (2026-12-24): the options panel and the texts that
# name the resampling.
# ES: Auditoría de jamovi de la 1.3.1: el panel de opciones y los textos que
# nombran el remuestreo.
# -----------------------------------------------------------------------------
test_that("no collapse box sits inside another, and the model comparison has its own", {
    path <- testthat::test_path("..", "..", "jamovi", "plssem.u.yaml")
    skip_if_not(file.exists(path))
    u <- readLines(path, warn = FALSE)
    boxes <- grep("type: CollapseBox", u)
    expect_true(all(grepl("^  - type: CollapseBox", u[boxes])))
    box_of <- function(name) {
        k <- grep(paste0("name: ", name, "$"), u)
        sub("^ *label: ", "", u[max(boxes[boxes < k]) + 1])
    }
    expect_equal(box_of("compareRun"), "Model Comparison")
    expect_equal(box_of("cvpatDrop"), "Model Comparison")
    expect_equal(box_of("predictRun"), "Prediction")
    expect_equal(box_of("diagramLayout"), "Plots")
})

test_that("every text that names the jackknife is a sentence of its own", {
    skip_if_not(dir.exists(testthat::test_path("..", "..", "R")))
    src <- unlist(lapply(list.files(testthat::test_path("..", "..", "R"), "[.]R$", full.names = TRUE), readLines, warn = FALSE))
    expect_false(any(grepl('sub("bootstrap"', src, fixed = TRUE)))
    # each key asked for with .pl_jk() exists in both versions
    # ES: cada clave pedida con .pl_jk() existe en sus dos versiones
    keys <- unique(unlist(regmatches(src, gregexpr('(?<=[.]pl_jk[(]")[a-z0-9_]+', src, perl = TRUE))))
    expect_gt(length(keys), 20)
    text_of <- function(key) grep(paste0("^ +", key, " = [.][(]"), src, value = TRUE)
    for (k in keys) {
        expect_gte(length(text_of(k)), 1)
        expect_match(text_of(paste0(k, "_jk")), "jackknife|leave-one-out", info = k)
    }
    jk <- PLSsemLab:::.pl_jk
    expect_equal(jk("med", NULL), "med")
    expect_equal(jk("med", list(method = "bootstrap")), "med")
    expect_equal(jk("med", list(method = "jackknife")), "med_jk")
})
