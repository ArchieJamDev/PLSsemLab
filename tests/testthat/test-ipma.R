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

# IPMA (phase 6): importance equals cSEM::doIPMA()'s, and performance is its
# performance rescaled to 0-100 with the scale range.
# ES: IPMA (fase 6): la importancia es la de cSEM::doIPMA() y el desempeño es
# el suyo reescalado a 0-100 con el rango de la escala.

test_that("IPMA equals cSEM::doIPMA rescaled to 0-100", {
    a <- runPlssem(corpRepData(), simpleModel(), ipma = TRUE, ipmaRange = "manual", ipmaMin = 1, ipmaMax = 7)
    tab <- a$results$ipmaSection$ipmaTable$asDF
    env <- new.env(); env$data <- corpRepData()
    utils::capture.output(eval(parse(text = reproCode(a)), envir = env))
    ip <- cSEM::doIPMA(env$fit)
    cm <- c(COMP = "C1", LIKE = "C2", CUSA = "C3", CUSL = "C4")
    for (k in seq_len(nrow(tab))) {
        expect_equal(tab$importance[k], ip$Construct$Importance[cm[[tab$target[k]]], cm[[tab$construct[k]]]],
                     tolerance = 1e-10)
        expect_equal(tab$performance[k], 100 * (ip$Construct$Performance[[cm[[tab$construct[k]]]]] - 1) / 6,
                     tolerance = 1e-10)
    }
    expect_equal(length(a$results$ipmaSection$ipmaPlots$items), 2)
})

test_that("IPMA with consistent PLS stays as not computable", {
    a <- runPlssem(corpRepData(), simpleModel(), ipma = TRUE, estimator = "plsc")
    expect_true(all(a$results$ipmaSection$ipmaTable$asDF$quadrant == "Not computable"))
})

test_that("IPMA warns without the bootstrap and tests importance with it", {
    a <- runPlssem(corpRepData(), simpleModel(), ipma = TRUE)
    expect_true("sig" %in% names(a$results$ipmaSection$ipmaTable$notes))
    b <- runPlssem(corpRepData(), simpleModel(), ipma = TRUE, bootstrap = TRUE, bootReps = 100, bootSeed = 1)
    expect_match(gsub("<[^>]+>", " ", b$results$interpretation$content), "Importance-Performance Map")
    expect_false(grepl("These priorities are untested", b$results$interpretation$content, fixed = TRUE))
})

# Hidden when the definition rules it out; kept, with its reason, when the data
# or a setting fail: a value that is invalid for a moment while the user types
# must not make the maps come and go (jamovi's audit of 1.3.1).
# ES: Oculta cuando la definición lo descarta; con su motivo cuando fallan los
# datos o un ajuste: un valor no válido por un momento, mientras se escribe, no
# debe hacer que los mapas aparezcan y desaparezcan (auditoría de la 1.3.1).
test_that("IPMA is hidden when it cannot apply and keeps its table when the data fail", {
    a <- runPlssem(corpRepData(), simpleModel(), ipma = TRUE, estimator = "plsc")
    expect_false(a$results$ipmaSection$ipmaTable$visible)
    expect_false(a$results$ipmaSection$ipmaPlots$visible)
    expect_true(any(grepl("Notice", vapply(a$results$ipmaSection$items, function(i) i$name, ""))))

    ok <- runPlssem(corpRepData(), simpleModel(), ipma = TRUE)
    expect_true(ok$results$ipmaSection$ipmaTable$visible)
    expect_false(any(grepl("Notice", vapply(ok$results$ipmaSection$items, function(i) i$name, ""))))

    bad <- runPlssem(corpRepData(), simpleModel(), ipma = TRUE, ipmaRange = "manual", ipmaMin = 3, ipmaMax = 3)
    expect_true(bad$results$ipmaSection$ipmaTable$visible)
    expect_true("reason" %in% names(bad$results$ipmaSection$ipmaTable$notes))
    expect_true(all(bad$results$ipmaSection$ipmaTable$asDF$quadrant == "Not computable"))
    expect_true(bad$results$ipmaSection$ipmaPlots$visible)
    expect_true(all(vapply(bad$results$ipmaSection$ipmaPlots$items, function(i) i$visible, TRUE)))
    expect_true(any(grepl("maximum of the scale must be larger", noticesOf(bad))))
    expect_match(bad$results$interpretation$content, "was not computed")
})
