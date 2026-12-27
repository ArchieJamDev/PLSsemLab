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
# Mardia's (1970) multivariate skewness and kurtosis of the indicators (1.2.0).
# PLS-SEM does not assume normality, but the measures describe how far the
# data are from it, which matters for the maximum-likelihood steps of the
# module (the multigroup CFA) and for reading bootstrap intervals; Cain,
# Zhang and Yuan (2017) recommend reporting them.
#   b1 = (1 / n^2) sum_ij (z_i' S^-1 z_j)^3,  n b1 / 6 ~ chi2 with
#        p (p + 1) (p + 2) / 6 df
#   b2 = (1 / n) sum_i (z_i' S^-1 z_i)^2,     (b2 - p (p + 2)) /
#        sqrt(8 p (p + 2) / n) ~ N(0, 1)
# S is the covariance matrix with denominator n (Mardia's definition), as in
# MVN::mvn(); psych::mardia() uses denominator n - 1, so its b1 and b2 are

# Interpretation block (1.3.0): reading, findings, uncertainties, warnings,
# the bootstrap record, the NCA ceiling and the common misreadings.
# ES: Bloque de interpretación (1.3.0).

corpRep <- function() {
    d <- corpRepRaw()
    d[d == -99] <- NA
    d
}
part <- function(a, from, to = NULL) {
    x <- sub(paste0(".*\\*\\*", from, "\\*\\*"), "", a$results$keySummary$content)
    if (is.null(to)) x else sub(paste0("\\*\\*", to, "\\*\\*.*"), "", x)
}

test_that("thresholds are compared with the value shown", {
    expect_equal(PLSsemLab:::.pl_band_reliability(0.6996), "rel_ok")
    expect_equal(PLSsemLab:::.pl_band_reliability(0.6994), "rel_exploratory")
    expect_equal(PLSsemLab:::.pl_band_htmt(0.8496), "htmt_similar")
    expect_equal(PLSsemLab:::.pl_band_vif(NA), NA_character_)
    q <- list(reliability = data.frame(rhoC = 0.95, ave = 0.4996, omega = NA))
    s <- PLSsemLab:::.pl_shown_results(data.frame(loading = 0.7079), data.frame(r2 = 0.2), q, NULL, NULL, NULL)
    expect_false(s$quality$reliability$ave < 0.50)
    expect_false(s$loadings$loading < 0.708)
    expect_null(s$sm)
})

test_that("a share of resamples never rounds up to 100", {
    expect_equal(PLSsemLab:::.pl_pct(1999, 2000), "99")
    expect_equal(PLSsemLab:::.pl_pct(2000, 2000), "100")
})

test_that("borderline paths are those another seed could change", {
    # the rule against the real spread of the limit over many bootstraps of a
    # normal estimate
    # ES: la regla frente a la dispersión real del límite
    set.seed(1)
    lim <- replicate(2000, stats::quantile(stats::rnorm(1000), 0.025, names = FALSE))
    mc <- sqrt(0.025 * 0.975 / 1000) / stats::dnorm(stats::qnorm(0.025))
    expect_equal(stats::sd(lim), mc, tolerance = 0.1)
    pt <- data.frame(lower = c(1.9, 2.1, -0.5, NA) * mc, upper = c(1, 1, 1, NA), se = c(1, 1, 1, NA))
    expect_equal(PLSsemLab:::.pl_borderline(pt, 1000, 0.95), c(TRUE, FALSE, TRUE, FALSE))
    # more resamples, fewer borderline paths
    # ES: más réplicas, menos rutas límite
    expect_false(PLSsemLab:::.pl_borderline(pt[1, ], 10000, 0.95))
})

test_that("the detectable path follows Kock and Hadaya (2018)", {
    # their one-sided .05 constant is 2.486, that is, level = .90 here
    # ES: su constante unilateral al .05 es 2.486, es decir, level = .90 aquí
    expect_equal(PLSsemLab:::.pl_detectable_path(100, 0.90), 0.2486, tolerance = 1e-3)
    expect_gt(PLSsemLab:::.pl_detectable_path(100, 0.95), 0.2486)
})

test_that("the key findings say whether the paths can be read, and what stays open", {
    a <- runPlssem(corpRep(), simpleModel(), missing = "mean", showHelp = TRUE, bootstrap = TRUE, bootReps = 200,
                   ncaRun = TRUE, ncaPerm = 199)
    k <- a$results$keySummary$content
    expect_match(k, "Can the Paths Be Interpreted")
    expect_match(k, "The strongest is CUSA \u2192 CUSL")
    u <- part(a, "Uncertainties", "Warnings")
    expect_match(u, "200 resamples are too few")
    expect_match(u, "does not show that the path is 0: COMP \u2192 CUSL")
    expect_match(u, "about 0.151 or larger")
    note <- paste(vapply(a$results$bootSummary$notes, function(n) n$note, ""), collapse = " ")
    expect_match(note, "100% of the resamples were admissible")
    expect_match(note, "recommend 10000 resamples")
    # NCA: robust to the ceiling, and CUSA (single item) has few levels
    # ES: NCA: estable con el otro techo; CUSA (un ítem) tiene pocos niveles
    i <- a$results$interpretation$content
    expect_match(i, "The verdicts are the same with the other ceiling line \\(CE-FDH\\)")
    expect_match(i, "few distinct values: CUSA")
    expect_equal(lengths(regmatches(i, gregexpr("Common misreading:", i))), 4)
})

test_that("Help texts off removes the misreadings and keeps the interpretation", {
    a <- runPlssem(corpRep(), simpleModel(), missing = "mean")
    expect_no_match(a$results$interpretation$content, "Common misreading")
    expect_match(a$results$interpretation$content, "The largest path is")
    expect_match(a$results$keySummary$content, "only descriptive")
})

test_that("a section without results has no misreading", {
    a <- runPlssem(corpRep(), simpleModel(), missing = "mean", showHelp = TRUE)
    expect_match(a$results$interpretation$content, "need the bootstrap")
    expect_no_match(a$results$interpretation$content, "full mediation leaves no other")
})

test_that("unmet criteria are warnings with the constructs involved", {
    d <- corpRep()
    set.seed(3)
    for (v in c("comp_2", "comp_3")) d[[v]] <- stats::rnorm(nrow(d))
    a <- runPlssem(d, simpleModel(), missing = "mean")
    w <- part(a, "Warnings")
    expect_match(w, "AVE below 0.50: COMP")
    expect_no_match(w, "None\\.")
    # two copies of an indicator: critical collinearity
    # ES: dos copias de un indicador: colinealidad crítica
    m <- extendedModel()
    d <- corpRep()
    d$attr_3 <- d$attr_2 + stats::rnorm(nrow(d), sd = 0.1)
    a <- runPlssem(d, m, missing = "mean")
    expect_match(part(a, "Warnings"), "Critical collinearity.*attr")
})

test_that("the jackknife is named as such in the key findings", {
    d <- corpRep()[1:120, ]
    a <- runPlssem(d, simpleModel(), missing = "mean", bootstrap = TRUE, resampleMethod = "jackknife")
    k <- a$results$keySummary$content
    expect_match(k, "jackknife intervals approximate the bootstrap")
    expect_match(k, "jackknife interval excludes 0")
    expect_no_match(k, "another seed")
})
