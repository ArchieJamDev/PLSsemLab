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
# Phase 2: quality of the measurement model. Every value equals a direct cSEM
# call on the common-factor syntax (the textbook specification), the values
# of COMP reported in the design experiment E1 are reproduced, the tables
# keep their shape, and what cannot be computed stays as a row with its
# reason.
# ES: Fase 2: calidad del modelo de medida. Cada valor es igual a una llamada
# directa a cSEM con la sintaxis de factor común, se reproducen los valores
# de COMP del experimento E1, las tablas conservan su forma y lo que no se
# puede calcular se queda como fila con su razón.
# -----------------------------------------------------------------------------

meanReplace <- function(d) {
    for (v in names(d)) if (is.numeric(d[[v]])) d[[v]][is.na(d[[v]])] <- mean(d[[v]], na.rm = TRUE)
    d
}

extendedSyntax <- "
  QUAL <~ qual_1 + qual_2 + qual_3 + qual_4 + qual_5 + qual_6 + qual_7 + qual_8
  PERF <~ perf_1 + perf_2 + perf_3 + perf_4 + perf_5
  CSOR <~ csor_1 + csor_2 + csor_3 + csor_4 + csor_5
  ATTR <~ attr_1 + attr_2 + attr_3
  COMP =~ comp_1 + comp_2 + comp_3
  LIKE =~ like_1 + like_2 + like_3
  CUSA =~ cusa
  CUSL =~ cusl_1 + cusl_2 + cusl_3
  COMP ~ QUAL + PERF + CSOR + ATTR
  LIKE ~ QUAL + PERF + CSOR + ATTR
  CUSA ~ COMP + LIKE
  CUSL ~ COMP + LIKE + CUSA"

byRow <- function(df, key) stats::setNames(df[[key]], df$construct)

test_that("reliability, AVE, HTMT and VIF of the extended model equal direct cSEM calls", {
    data <- corpRepData()
    a <- runPlssem(data, extendedModel(), missing = "mean")
    d <- meanReplace(data[, -c(1, 2)])
    ref <- cSEM::csem(d, extendedSyntax, .disattenuate = FALSE)
    ref_c <- cSEM::csem(d, extendedSyntax, .disattenuate = TRUE)

    rel <- a$results$measurementSection$reliability$asDF
    multi <- c("COMP", "LIKE", "CUSL")
    expect_equal(rel$construct, c("COMP", "LIKE", "CUSA", "CUSL"))
    expect_equal(byRow(rel, "alpha")[multi], cSEM::calculateRhoT(ref)[multi], tolerance = 1e-10)
    expect_equal(byRow(rel, "rhoC")[multi], cSEM::calculateRhoC(ref)[multi], tolerance = 1e-10)
    expect_equal(byRow(rel, "ave")[multi], cSEM::calculateAVE(ref)[multi], tolerance = 1e-10)
    expect_equal(byRow(rel, "rhoA")[multi], ref_c$Estimates$Reliabilities[multi], tolerance = 1e-10)

    # Design experiment E1, COMP: alpha 0.776, rho_A 0.786, rho_C 0.869, AVE 0.688.
    # ES: Experimento E1, COMP.
    expect_equal(round(unlist(rel[1, c("alpha", "rhoA", "rhoC", "ave")]), 3),
                 c(alpha = 0.776, rhoA = 0.786, rhoC = 0.869, ave = 0.688))

    h <- a$results$measurementSection$htmt$asDF
    href <- cSEM::calculateHTMT(ref)$htmts
    h2ref <- cSEM::calculateHTMT(ref, .type_htmt = "htmt2")$htmts
    expect_equal(nrow(h), 6)
    for (k in seq_len(nrow(h))) {
        expect_equal(h$htmt[k], max(href[h$c1[k], h$c2[k]], href[h$c2[k], h$c1[k]]), tolerance = 1e-10)
        expect_equal(h$htmt2[k], max(h2ref[h$c1[k], h$c2[k]], h2ref[h$c2[k], h$c1[k]]), tolerance = 1e-10)
    }
    expect_equal(round(h$htmt[h$c1 == "COMP" & h$c2 == "LIKE"], 3), 0.780)

    v <- a$results$measurementSection$vif$asDF
    vref <- cSEM::calculateVIFModeB(ref)
    expect_equal(nrow(v), 21)
    for (k in seq_len(nrow(v)))
        expect_equal(v$vif[k], vref[v$construct[k], v$indicator[k]], tolerance = 1e-10)
})

test_that("with PLSc, rho_A and rho_C come from the consistent estimation", {
    data <- corpRepData()
    a <- runPlssem(data, simpleModel(), missing = "mean", estimator = "plsc")
    d <- meanReplace(data[, -c(1, 2)])
    ref <- cSEM::csem(d, "
      COMP =~ comp_1 + comp_2 + comp_3
      LIKE =~ like_1 + like_2 + like_3
      CUSA =~ cusa
      CUSL =~ cusl_1 + cusl_2 + cusl_3
      CUSA ~ COMP + LIKE
      CUSL ~ COMP + LIKE + CUSA", .disattenuate = TRUE)
    rel <- a$results$measurementSection$reliability$asDF
    multi <- c("COMP", "LIKE", "CUSL")
    expect_equal(byRow(rel, "rhoA")[multi], ref$Estimates$Reliabilities[multi], tolerance = 1e-10)
    expect_equal(byRow(rel, "rhoC")[multi], cSEM::calculateRhoC(ref)[multi], tolerance = 1e-10)
})

test_that("a single-indicator construct keeps its row, marked as not computable", {
    a <- runPlssem(corpRepData(), simpleModel())
    rel <- a$results$measurementSection$reliability$asDF
    cusa <- rel[rel$construct == "CUSA", ]
    expect_equal(cusa$assessment, "Not computable")
    expect_true(is.na(cusa$rhoC) || identical(cusa$rhoC, ""))
    # The HTMT of CUSA is shown, with a footnote: it is a lower bound.
    # ES: El HTMT de CUSA se muestra, con una nota: es un límite inferior.
    h <- a$results$measurementSection$htmt$asDF
    expect_true(all(is.finite(h$htmt)))
})

test_that("tables the model does not use are hidden; ones that apply keep their place", {
    a <- runPlssem(corpRepData(), simpleModel())
    # not used by this model: hidden, no notice (jamovi review)
    # ES: no usadas por este modelo: ocultas, sin aviso (revisión de jamovi)
    expect_false(a$results$measurementSection$vif$visible)
    expect_false(a$results$measurementSection$hocMeasurement$visible)
    expect_false(a$results$structuralSection$simpleSlopes$visible)
    expect_null(notApplyNotice(a, "measurementSection", "vif"))
    expect_null(notApplyNotice(a, "measurementSection", "hocMeasurement"))
    expect_null(notApplyNotice(a, "structuralSection", "simpleSlopes"))
    # applies to the model: kept, and no notice when it can be computed
    # ES: aplica al modelo: se conserva, y sin aviso si se puede calcular
    expect_null(notApplyNotice(a, "measurementSection", "htmt"))
    expect_true(a$results$structuralSection$mediation$visible)
    expect_null(notApplyNotice(a, "structuralSection", "mediation"))
    expect_false(a$results$measurementSection$fornell$visible)
    expect_true(a$results$measurementSection$htmt$visible)

    b <- runPlssem(corpRepData(), simpleModel(), fornellLarcker = TRUE)
    fl <- b$results$measurementSection$fornell$asDF
    expect_equal(dim(fl), c(4, 5))
    ave <- byRow(b$results$measurementSection$reliability$asDF, "ave")
    expect_equal(fl$c1[1], sqrt(ave[["COMP"]]), tolerance = 1e-10)
})

test_that("a reverse-coded indicator is caught: negative alpha and HTMT not computable", {
    data <- corpRepData()
    data$comp_2 <- 8 - data$comp_2
    a <- runPlssem(data, simpleModel())
    rel <- a$results$measurementSection$reliability$asDF
    expect_lt(rel$alpha[rel$construct == "COMP"], 0)
    h <- a$results$measurementSection$htmt$asDF
    comp <- h[h$c1 == "COMP" | h$c2 == "COMP", ]
    expect_true(all(comp$assessment == "Not computable"))
    expect_false(any(grepl("monotrait|Intra-block", noticesOf(a))))
})

test_that("a model without reflective constructs explains why there is no reliability", {
    m <- list(reflective = list(),
              formative = list(block("QUAL", paste0("qual_", 1:8)), block("PERF", paste0("perf_", 1:5))),
              structural = list(srow("PERF", "QUAL"), srow("QUAL")))
    a <- runPlssem(corpRepData(), m)
    # reliability and HTMT do not apply: hidden, no notice (jamovi review)
    # ES: fiabilidad y HTMT no aplican: ocultas, sin aviso (revisión de jamovi)
    expect_false(a$results$measurementSection$reliability$visible)
    expect_false(a$results$measurementSection$htmt$visible)
    expect_null(notApplyNotice(a, "measurementSection", "reliability"))
    expect_null(notApplyNotice(a, "measurementSection", "htmt"))
    expect_false(a$results$structuralSection$mediation$visible)
    expect_null(notApplyNotice(a, "structuralSection", "mediation"))
    expect_equal(nrow(a$results$measurementSection$vif$asDF), 13)
    # the plots that do not apply are hidden, with a notice
    # ES: los gráficos que no aplican se ocultan, con un aviso
    b <- runPlssem(corpRepData(), m, loadingsPlot = TRUE, htmtPlot = TRUE)
    expect_false(b$results$plotsSection$loadingsPlot$visible)
    expect_false(b$results$plotsSection$htmtPlot$visible)
    expect_match(notApplyNotice(b, "plotsSection", "loadingsPlot"), "has none")
    expect_match(notApplyNotice(b, "plotsSection", "htmtPlot"), "at least two")
})

test_that("the reproducibility code reproduces reliability, rho_A and HTMT", {
    data <- corpRepData()
    a <- runPlssem(data, extendedModel())
    env <- new.env()
    env$data <- data
    out <- utils::capture.output(eval(parse(text = reproCode(a)), envir = env))
    rel <- a$results$measurementSection$reliability$asDF
    rhoC <- cSEM::calculateRhoC(env$fit, .only_common_factors = FALSE)
    expect_equal(unname(rhoC[c("C1", "C2", "C4")]), rel$rhoC[c(1, 2, 4)], tolerance = 1e-10)
    expect_equal(unname(env$fit_c$Estimates$Reliabilities[c("C1", "C2", "C4")]), rel$rhoA[c(1, 2, 4)],
                 tolerance = 1e-10)
})

test_that("the measurement report is translated", {
    withr::local_envvar(c(LANGUAGE = "es"))
    a <- runPlssem(corpRepData(), simpleModel())
    expect_match(a$results$interpretation$content, "Fiabilidad")
    expect_equal(a$results$measurementSection$reliability$asDF$assessment[2], "fiabilidad satisfactoria; AVE adecuada")
})

# -----------------------------------------------------------------------------
# McDonald's omega (one-factor CFA) and ordinal indicators.
# ES: Omega de McDonald (AFC de un factor) e indicadores ordinales.
# -----------------------------------------------------------------------------

omegaDirect <- function(x, ordinal) {
    f <- lavaan::cfa(paste("F =~", paste(names(x), collapse = " + ")), data = x, std.lv = TRUE,
                     ordered = if (ordinal) names(x) else NULL)
    l <- lavaan::lavInspect(f, "std")$lambda[, 1]
    sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
}

test_that("omega equals a direct one-factor CFA, continuous and ordinal", {
    data <- corpRepData()
    comp <- data[stats::complete.cases(data[, -c(1, 2)]), paste0("comp_", 1:3)]
    for (scale in c("continuous", "ordinal")) {
        a <- runPlssem(data, simpleModel(), omegaCfa = TRUE, indicatorScale = scale)
        rel <- a$results$measurementSection$reliability$asDF
        expect_equal(rel$omega[rel$construct == "COMP"], omegaDirect(comp, scale == "ordinal"),
                     tolerance = 1e-8, info = scale)
    }
    # E1 values: omega close to rho_C of consistent PLS, below rho_C of PLS.
    # ES: omega cerca de rho_C de PLSc y por debajo de rho_C de PLS.
    a <- runPlssem(data, simpleModel(), omegaCfa = TRUE)
    rel <- a$results$measurementSection$reliability$asDF
    expect_equal(round(rel$omega[1], 3), 0.784)
    expect_true(all(rel$rhoC[-3] > rel$omega[-3]))
    expect_match(a$results$interpretation$content, "exceeds the")
})

test_that("omega of a two-indicator construct is not computable, with its reason", {
    m <- simpleModel()
    m$reflective[[1]] <- block("COMP", c("comp_1", "comp_2"))
    a <- runPlssem(corpRepData(), m, omegaCfa = TRUE)
    rel <- a$results$measurementSection$reliability$asDF
    expect_true(is.na(rel$omega[1]) || identical(rel$omega[1], ""))
    expect_true(is.finite(rel$omega[2]))
})

test_that("ordinal indicators use polychoric correlations in every criterion", {
    data <- corpRepData()
    a <- runPlssem(data, extendedModel(), indicatorScale = "ordinal")
    d <- data[stats::complete.cases(data[, -c(1, 2)]), -c(1, 2)]
    for (v in names(d)) d[[v]] <- ordered(d[[v]])
    ref <- cSEM::csem(d, extendedSyntax, .disattenuate = FALSE)
    expect_equal(ref$Information$Type_of_indicator_correlation, "polychoric")
    rel <- a$results$measurementSection$reliability$asDF
    multi <- c("COMP", "LIKE", "CUSL")
    expect_equal(byRow(rel, "alpha")[multi], cSEM::calculateRhoT(ref)[multi], tolerance = 1e-8)
    expect_equal(byRow(rel, "rhoC")[multi], cSEM::calculateRhoC(ref)[multi], tolerance = 1e-8)
    p <- a$results$structuralSection$paths$asDF
    expect_equal(p$estimate[p$from == "QUAL" & p$to == "COMP"], ref$Estimates$Path_estimates["COMP", "QUAL"],
                 tolerance = 1e-8)
    # VIF from the polychoric correlations, not from the raw category codes.
    # ES: VIF desde las policóricas, no desde los códigos crudos.
    q <- paste0("qual_", 1:8)
    v <- a$results$measurementSection$vif$asDF
    expect_equal(v$vif[v$construct == "QUAL"], unname(diag(solve(ref$Estimates$Indicator_VCV[q, q]))),
                 tolerance = 1e-8)
    expect_true(all(v$vif[v$construct == "QUAL"] > cSEM::calculateVIFModeB(ref)["QUAL", q]))
    expect_match(a$results$measurementSection$reliability$notes$ordinal$note, "polychoric")
})

test_that("ordinal indicators with mean replacement are refused with the reason", {
    expect_error(runPlssem(corpRepData(), simpleModel(), indicatorScale = "ordinal", missing = "mean"),
                 "Mean replacement cannot be used with ordinal indicators")
})

test_that("few categories treated as continuous are pointed out", {
    data <- corpRepData()
    for (v in paste0("comp_", 1:3)) data[[v]] <- cut(data[[v]], c(0, 3, 5, 7), labels = FALSE)
    a <- runPlssem(data, simpleModel())
    expect_true(any(grepl("5 categories or fewer.*comp_1, comp_2, comp_3", noticesOf(a))))
    b <- runPlssem(data, simpleModel(), indicatorScale = "ordinal")
    expect_false(any(grepl("5 categories or fewer", noticesOf(b))))
})

test_that("reverse-coded items left unrecoded are warned by name", {
    data <- corpRepData()
    data$comp_2 <- 8 - data$comp_2
    a <- runPlssem(data, simpleModel())
    expect_true(any(grepl("negative loading: comp_2 \\(COMP", noticesOf(a))))
    expect_match(a$results$keySummary$content, "negative loading")
})

test_that("long item names are shortened to their code in running text", {
    data <- corpRepData()
    names(data)[names(data) == "comp_1"] <- "C01.- Es una empresa de primer nivel en su sector"
    m <- simpleModel()
    m$reflective[[1]] <- block("COMP", c("C01.- Es una empresa de primer nivel en su sector", "comp_2", "comp_3"))
    a <- runPlssem(data, m)
    expect_false(grepl("primer nivel", a$results$interpretation$content))
})

test_that("the bundled bank data run with formative and reflective constructs", {
    path <- system.file("extdata", "plssemlab_bank.csv", package = "PLSsemLab")
    if (!nzchar(path)) path <- testthat::test_path("..", "..", "data", "plssemlab_bank.csv")
    bank <- utils::read.csv(path)
    v <- function(p, n) paste0(p, "_", n)
    m <- list(
        reflective = list(block("LIKE", v("like", 1:2)), block("COMP", v("comp", 1:3)), block("TRUST", v("trust", 1:4)),
                          block("SAT", v("sat", 1:3)), block("LOY", v("loy", 1:3))),
        formative = list(block("QUAL", v("qual", c(1, 2, 4:7))), block("PERF", v("perf", 1:5)),
                         block("CSOR", v("csor", 1:5)), block("ATTR", v("attr", 1:4))),
        structural = list(srow("COMP", "QUAL", "PERF", "CSOR", "ATTR"), srow("LIKE", "QUAL", "PERF", "CSOR", "ATTR"),
                          srow("TRUST", "COMP", "LIKE"), srow("SAT", "COMP", "LIKE"),
                          srow("LOY", "TRUST", "SAT", "COMP", "LIKE")))
    a <- runPlssem(bank, m)
    expect_true(any(grepl("3 case\\(s\\) with missing values were excluded; 672", noticesOf(a))))
    expect_equal(nrow(a$results$measurementSection$vif$asDF), 20)
    expect_equal(round(a$results$structuralSection$r2$asDF$r2[a$results$structuralSection$r2$asDF$construct == "COMP"], 3), 0.742)
})
