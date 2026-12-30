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

# Combined importance-performance map (cIPMA; Hauff et al., 2024): the level
# each construct needs for the target, the cases below it, and the readings.
# validation/nca_equivalence.R compares levels and percentages with the NCA
# package.
# ES: Mapa importancia-desempeño combinado (cIPMA): el nivel que necesita cada
# constructo para el objetivo, los casos por debajo y las lecturas.
# validation/nca_equivalence.R compara niveles y porcentajes con el paquete NCA.

ns <- function(name) get(name, envir = asNamespace("PLSsemLab"))

cipmaRun <- function(..., model = simpleModel()) {
    args <- utils::modifyList(list(cipmaRun = TRUE, ncaPerm = 199, bootSeed = 11, ipmaRange = "manual",
                                   ipmaMin = 1, ipmaMax = 7), list(...))
    do.call(runPlssem, c(list(corpRepData(), model), args))
}

# COMP reaches CUSL only through CUSA.
# ES: COMP llega a CUSL solo a través de CUSA.
chainModel <- function() {
    m <- simpleModel()
    m$structural <- list(srow("CUSA", "COMP", "LIKE"), srow("CUSL", "CUSA"), srow("COMP"), srow("LIKE"))
    m
}

test_that("the needed level is an actual score, and cases are counted strictly below it", {
    x <- c(20, 40, 60, 30, 70, 80)
    y <- c(50, 70, 90, 20, 40, 60)
    # peers (20, 50), (40, 70), (60, 90): CR-FDH is y = x + 30
    # ES: picos (20, 50), (40, 70), (60, 90): CR-FDH es y = x + 30
    r <- ns(".pl_nca_outcome")(data.frame(X = x, Y = y), "Y", "X", 0)$X
    level <- ns(".pl_cipma_level")
    expect_equal(level(r, "ce", 60), 40)
    expect_equal(level(r, "cr", 60), 30)
    expect_equal(ns(".pl_cipma_below")(x, 40), 100 * 2 / 6)
    expect_equal(ns(".pl_cipma_below")(x, 30), 100 * 1 / 6)
    # nothing needed: a level the lowest score of X already allows
    # ES: no hace falta nada: un nivel que ya permite la X más baja
    expect_equal(level(r, "ce", 50), -Inf)
    expect_equal(level(r, "cr", 45), -Inf)
    expect_equal(level(r, "ce", 5), -Inf)
    expect_equal(ns(".pl_cipma_below")(x, -Inf), 0)
    # beyond the data
    # ES: más allá de los datos
    expect_true(is.na(level(r, "ce", 95)) && is.na(level(r, "cr", 95)))
    expect_true(is.na(ns(".pl_cipma_below")(x, NA_real_)))
    # one peer: no ceiling zone, nothing needed
    # ES: un solo pico: sin zona techo, no hace falta nada
    one <- ns(".pl_nca_outcome")(data.frame(X = c(0, 50, 100), Y = c(90, 40, 20)), "Y", "X", 0)$X
    expect_equal(level(one, "ce", 80), -Inf)
    expect_equal(level(one, "cr", 80), -Inf)
})

test_that("importance and performance are the IPMA's, and d and p the NCA's", {
    a <- cipmaRun(ipma = TRUE, ncaRun = TRUE, cipmaLevel = 85)
    tab <- a$results$cipmaSection$cipmaTable$asDF
    ip <- a$results$ipmaSection$ipmaTable$asDF
    expect_equal(tab[c("target", "construct", "importance", "performance")], ip[c("target", "construct", "importance", "performance")])
    nc <- a$results$ncaSection$ncaTable$asDF
    nc <- nc[nc$ceiling == "CR-FDH", ]
    k <- match(paste(nc$target, nc$condition), paste(tab$target, tab$construct))
    expect_equal(tab$d[k], nc$d)
    expect_equal(tab$p[k], nc$p)
    # alone, the combined map gives the same numbers as next to the NCA
    # ES: solo, el mapa combinado da los mismos números que junto al NCA
    b <- cipmaRun(cipmaLevel = 85)
    expect_equal(b$results$cipmaSection$cipmaTable$asDF, tab)
    expect_false(b$results$ncaSection$visible)
})

test_that("level and cases below follow the ceiling line and the target chosen", {
    a <- cipmaRun(ncaRun = TRUE, ncaCeiling = "ce_fdh", cipmaLevel = 85, cipmaBottleneck = TRUE)
    s <- a$results$cipmaSection
    tab <- s$cipmaTable$asDF
    k <- which(tab$target == "CUSL" & tab$construct == "CUSA")
    pts <- a$results$ncaSection$ncaPlots$get(key = "CUSA \u2192 CUSL")$state
    # CE-FDH: the lowest CUSA among the cases with a CUSL of 85 or more
    # ES: CE-FDH: la CUSA más baja entre los casos con CUSL de 85 o más
    need <- min(pts$x[pts$y >= 85 - 1e-9])
    expect_equal(tab$level[k], need)
    expect_equal(tab$below[k], 100 * mean(pts$x < need - 1e-9))
    expect_match(tab$reading[k], "^Must-have with cases below")
    # the bottleneck table has a row for the target, with the same values
    # ES: la tabla de cuellos de botella tiene una fila para el objetivo
    bt <- s$cipmaBottlenecks$get(key = "CUSL")$asDF
    expect_equal(bt$level, sort(c(seq(0, 100, 10), 85)))
    expect_true(tab$level[k] %in% unlist(bt[bt$level == 85, grep("^l[0-9]", names(bt))]))
    expect_true(tab$below[k] %in% unlist(bt[bt$level == 85, grep("^b[0-9]", names(bt))]))
    expect_false("ceiling" %in% names(s$cipmaTable$notes))
    # with CR-FDH the report says that the article uses the other line
    # ES: con CR-FDH el informe dice que el artículo usa la otra línea
    b <- cipmaRun(cipmaLevel = 85)
    expect_match(b$results$cipmaSection$cipmaTable$notes[["ceiling"]]$note, "CE-FDH", fixed = TRUE)
    expect_length(b$results$cipmaSection$cipmaBottlenecks$items, 0)
})

test_that("constructs with an indirect effect only are tested and marked", {
    a <- cipmaRun(model = chainModel(), ncaRun = TRUE)
    tab <- a$results$cipmaSection$cipmaTable$asDF
    k <- tab$target == "CUSL"
    expect_setequal(tab$construct[k & tab$effect == "Indirect only"], c("COMP", "LIKE"))
    expect_equal(tab$construct[k & tab$effect == "Direct"], "CUSA")
    expect_true(all(is.finite(tab$d)) && all(is.finite(tab$p)))
    expect_true("indirect" %in% names(a$results$cipmaSection$cipmaTable$notes))
    # the NCA section keeps the direct paths only
    # ES: la sección del NCA conserva solo las rutas directas
    expect_equal(nrow(a$results$ncaSection$ncaCombined$asDF), 3)
    b <- cipmaRun()
    expect_false("indirect" %in% names(b$results$cipmaSection$cipmaTable$notes))
})

test_that("a target no case reaches is explained, not invented", {
    # half the scale: CUSA and CUSL stop at 50
    # ES: media escala: CUSA y CUSL llegan a 50
    a <- cipmaRun(ipmaMax = 13, cipmaLevel = 90)
    s <- a$results$cipmaSection
    tab <- s$cipmaTable$asDF
    expect_true(all(is.na(tab$level)) && all(is.na(tab$below)))
    expect_match(s$cipmaTable$notes[["over"]]$note, "CUSL (50", fixed = TRUE)
    expect_match(a$results$interpretation$content, "no case reaches 90", fixed = TRUE)
})

test_that("a target outside its limits leaves out the combined map only", {
    a <- cipmaRun(ncaRun = TRUE, cipmaLevel = 120)
    expect_equal(a$status, "complete")
    expect_true(all(a$results$cipmaSection$cipmaTable$asDF$reading == "Not computable"))
    expect_true(all(is.finite(a$results$ncaSection$ncaTable$asDF$d)))
    expect_equal(sum(grepl("target level between 1 and 100", noticesOf(a), fixed = TRUE)), 1)
    # the map keeps its place (jamovi's audit of 1.3.1)
    # ES: el mapa conserva su sitio (auditoría de jamovi de la 1.3.1)
    expect_true(a$results$cipmaSection$cipmaPlots$visible)
    # too few permutations stop both sections with one notice
    # ES: muy pocas permutaciones detienen ambas secciones con un solo aviso
    b <- cipmaRun(ncaRun = TRUE, ncaPerm = 5)
    expect_equal(sum(grepl("permutations and the panel has 5", noticesOf(b), fixed = TRUE)), 1)
})

test_that("the combined map is hidden, with a notice, when the model rules it out", {
    a <- cipmaRun(estimator = "plsc")
    expect_false(a$results$cipmaSection$cipmaTable$visible)
    expect_false(a$results$cipmaSection$cipmaPlots$visible)
    expect_match(notApplyNotice(a, "cipmaSection", "cipmaGuide"), "consistent PLS")
})

test_that("the reading puts necessity first, then importance, sign and test", {
    reading <- ns(".pl_cipma_reading")
    row <- function(...) utils::modifyList(list(d = 0.3, necessary = TRUE, level = 50, below = 20, sig = TRUE,
                                                importance = 0.4, important = TRUE), list(...))
    expect_equal(reading(row()), "c_gap_high")
    expect_equal(reading(row(important = FALSE)), "c_gap_low")
    expect_equal(reading(row(sig = FALSE)), "c_gap_ns")
    expect_equal(reading(row(importance = -0.4)), "c_gap_neg")
    expect_equal(reading(row(sig = NA)), "c_gap_high")
    expect_equal(reading(row(below = 0)), "c_must_ok")
    expect_equal(reading(row(level = -Inf, below = 0)), "c_must_nn")
    expect_equal(reading(row(level = NA, below = NA)), "c_must_na")
    expect_equal(reading(row(necessary = FALSE)), "c_no_high")
    expect_equal(reading(row(necessary = FALSE, importance = -0.4)), "c_no_neg")
    expect_equal(reading(row(d = NA, necessary = FALSE)), "c_nca_na")
})

test_that("the interpretation names the must-haves that hold cases back, most cases first", {
    a <- cipmaRun(ncaCeiling = "ce_fdh", cipmaLevel = 85, bootstrap = TRUE, bootReps = 100)
    text <- plainMd(a$results$interpretation$content)
    expect_match(text, "Combined Importance-Performance Map (cIPMA)", fixed = TRUE)
    expect_match(text, "these must-haves still have cases below their minimum", fixed = TRUE)
    expect_match(plainMd(a$results$keySummary$content), "Combined map (cIPMA, target 85)", fixed = TRUE)
    tab <- a$results$cipmaSection$cipmaTable$asDF
    st <- a$results$cipmaSection$cipmaPlots$get(key = "CUSL")$state$points
    k <- match(st$construct, tab$construct[tab$target == "CUSL"])
    expect_equal(st$below, tab$below[tab$target == "CUSL"][k])
    expect_equal(grepl("%", st$label), st$necessary)
})

test_that("the map draws for every mix of necessary and other constructs", {
    theme <- list(color = c("#333333", "#6F9AFF"))
    pts <- data.frame(construct = c("A", "B", "C"), importance = c(0.4, 0.1, -0.2), performance = c(60, 61, 80),
                      necessary = c(TRUE, TRUE, FALSE), below = c(40, NA, 0), label = c("A (40%)", "B (NA)", "C"))
    state <- list(points = pts, kinds = c("Necessary", "Not necessary"), title = "t", x_lab = "x", y_lab = "y", caption = "c")
    draw <- function(s) ggplot2::ggplotGrob(ns(".pl_plot_cipma")(s, ggplot2::theme_minimal(), theme))
    expect_s3_class(draw(state), "gtable")
    for (nec in c(TRUE, FALSE)) {
        state$points$necessary <- nec
        expect_no_warning(draw(state))
    }
    # the area of the bubble grows with the cases below
    # ES: el área de la burbuja crece con los casos por debajo
    state$points <- transform(pts, necessary = TRUE, below = c(40, 5, 90))
    b <- ggplot2::ggplot_build(ns(".pl_plot_cipma")(state, ggplot2::theme_minimal(), theme))
    sizes <- unlist(lapply(b$data, function(d) if ("shape" %in% names(d) && nrow(d) == 3) d$size))
    expect_equal(order(sizes), c(2, 1, 3))
})

test_that("the equivalent R code gives the needed levels and the cases below", {
    skip_if_not_installed("NCA")
    a <- cipmaRun(ncaCeiling = "ce_fdh", cipmaLevel = 85, ncaPerm = 99)
    code <- strsplit(reproCode(a), "\n")[[1]]
    env <- new.env(); env$data <- corpRepData()
    out <- utils::capture.output(suppressWarnings(suppressMessages(
        eval(parse(text = sub("test.rep = 99", "test.rep = 0", code, fixed = TRUE)), envir = env))))
    tab <- a$results$cipmaSection$cipmaTable$asDF
    tab <- tab[tab$target == "CUSL", ]
    cm <- c(COMP = "C1", LIKE = "C2", CUSA = "C3")
    need <- env$need[cm[tab$construct]]
    expect_equal(unname(need), ifelse(is.na(tab$level), NA, tab$level), tolerance = 0.01)
})
