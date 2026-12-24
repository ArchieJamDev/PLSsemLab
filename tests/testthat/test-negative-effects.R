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
# Models with negative relationships: turning a scale around changes the sign
# of its correlations, never how distinct or how important a construct is.
# ES: Modelos con relaciones negativas: dar la vuelta a una escala cambia el
# signo de sus correlaciones, nunca lo distinto o importante que es.
# -----------------------------------------------------------------------------

negData <- function(n = 300, flip = character(0)) {
    withr::with_seed(7, {
        A <- stats::rnorm(n)
        B <- stats::rnorm(n)
        M <- 0.5 * A + sqrt(0.75) * stats::rnorm(n)
        Y <- 0.9 * M + 0.2 * B + 0.25 * stats::rnorm(n)
        items <- function(f, nm) stats::setNames(as.data.frame(
            sapply(1:3, function(i) 0.85 * f + sqrt(1 - 0.85^2) * stats::rnorm(n))), paste0(nm, 1:3))
        d <- cbind(items(A, "a"), items(B, "b"), items(M, "m"), items(Y, "y"))
    })
    for (nm in flip) d[paste0(nm, 1:3)] <- -d[paste0(nm, 1:3)]
    d
}

negModel <- function() list(
    reflective = list(block("A", paste0("a", 1:3)), block("B", paste0("b", 1:3)),
                      block("M", paste0("m", 1:3)), block("Y", paste0("y", 1:3))),
    formative = list(),
    structural = list(srow("A"), srow("B"), srow("M", "A"), srow("Y", "M", "B")))

plain <- function(html) gsub("<[^>]+>", " ", html)

test_that("the HTMT bound of a negative pair is that of the same pair with the scale turned around", {
    skip_on_cran()
    for (method in c("bootstrap", "jackknife")) {
        run <- function(d) runPlssem(d, negModel(), bootstrap = TRUE, resampleMethod = method, bootReps = 100, bootSeed = 3)
        pos <- run(negData(n = 120))$results$measurementSection$htmt$asDF
        a <- run(negData(n = 120, flip = "y"))
        neg <- a$results$measurementSection$htmt$asDF
        expect_equal(neg$htmt, pos$htmt, tolerance = 1e-8)
        expect_equal(neg$htmtUpper, pos$htmtUpper, tolerance = 1e-8)
        expect_true(all(neg$htmtUpper >= neg$htmt))
        expect_equal(neg$assessment, pos$assessment)
        # M and Y are nearly the same construct: the sign must not hide it
        k <- neg$c1 == "M" & neg$c2 == "Y"
        expect_gt(neg$htmtUpper[k], 0.90)
        expect_match(a$results$keySummary$content, "Not yet", fixed = TRUE)
    }
})

test_that("the IPMA judges importance by size and never advises raising a negative effect", {
    skip_on_cran()
    a <- runPlssem(negData(flip = "y"), negModel(), ipma = TRUE)
    tab <- a$results$ipmaSection$ipmaTable$asDF
    y <- tab[tab$target == "Y", ]
    expect_true(all(y$importance[y$construct %in% c("A", "M")] < 0))
    expect_match(y$quadrant[y$construct == "M"], "^Important, negative effect")
    expect_true("effect" %in% names(a$results$ipmaSection$ipmaTable$notes))
    txt <- plain(a$results$interpretation$content)
    expect_match(txt, "The most important construct is M (total effect -", fixed = TRUE)
    expect_match(txt, "lowers Y by that amount", fixed = TRUE)
    b <- runPlssem(negData(), negModel(), ipma = TRUE)
    expect_false("effect" %in% names(b$results$ipmaSection$ipmaTable$notes))
    expect_match(plain(b$results$interpretation$content), "raises Y by that amount", fixed = TRUE)
})

test_that("a significant negative path is never a should-have", {
    skip_on_cran()
    a <- runPlssem(negData(flip = "y"), negModel(), ncaRun = TRUE, ncaPerm = 100, bootstrap = TRUE, bootReps = 100, bootSeed = 3)
    cb <- a$results$ncaSection$ncaCombined$asDF
    neg <- cb$path < 0 & cb$pathSig == "Yes"
    expect_true(any(neg))
    expect_true(all(grepl("negative path", cb$reading[neg])))
    expect_false(any(grepl("negative path", cb$reading[!neg])))
    expect_match(plain(a$results$interpretation$content), "lowers the outcome on average", fixed = TRUE)
})

test_that("the fit reading names the structural model when only it breaks the 0.08 rule", {
    cls <- get("plssemClass", envir = asNamespace("PLSsemLab"))
    a <- cls$new(options = get("plssemOptions", envir = asNamespace("PLSsemLab"))$new(), data = data.frame())
    txt <- function(k) PLSsemLab:::.pl_text(PLSsemLab:::.pl_lang(a$options), "interp", k)
    fit <- function(est, sat) list(level = 0.95, same = FALSE, table = data.frame(
        model = c("estimated", "saturated"), measure = "SRMR", value = c(est, sat), critical = c(0.039, 0.033),
        reject = TRUE, stringsAsFactors = FALSE))
    lines <- function(...) paste(a$.__enclos_env__$private$.fitLines(txt, fit(...)), collapse = " ")
    expect_match(lines(0.116, 0.034), "most of the misfit comes from the structural model", fixed = TRUE)
    expect_match(lines(0.116, 0.095), "already present in the measurement model", fixed = TRUE)
    expect_match(lines(0.060, 0.050), "already present in the measurement model", fixed = TRUE)
})

test_that("CVPAT says when a benchmark predicts significantly better", {
    cls <- get("plssemClass", envir = asNamespace("PLSsemLab"))
    a <- cls$new(options = get("plssemOptions", envir = asNamespace("PLSsemLab"))$new(), data = data.frame())
    txt <- function(k) PLSsemLab:::.pl_text(PLSsemLab:::.pl_lang(a$options), "interp", k)
    prd <- function(diff, t, p) list(
        metrics = data.frame(indicator = "y1", q2 = 0.1, pls_better = FALSE, metric = "RMSE"),
        cvpat = data.frame(group = "all", bench = c("IA", "LM"), diff = c(-0.1, diff), t = c(-5, t), p = c(1e-6, p)))
    lines <- function(...) paste(a$.__enclos_env__$private$.predictLines(txt, prd(...)), collapse = " ")
    expect_match(lines(0.109, 4.174, 0.99998), "significantly worse than the linear model (LM)", fixed = TRUE)
    expect_match(lines(0.011, 0.415, 0.661), "no evidence that the model predicts better than the linear model (LM)", fixed = TRUE)
})
