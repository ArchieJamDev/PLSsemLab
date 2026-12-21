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

# -----------------------------------------------------------------------------
# Evidence behind the key findings and the interpretation (1.3.0).
#
# Pure functions: which paths are significant, which are too close to the
# limit to trust one bootstrap, how large a path the sample can detect, and
# the HTMT pairs with the value that decides them.
# ES: Evidencia de los hallazgos clave y la interpretación (1.3.0): qué rutas
# son significativas, cuáles están demasiado cerca del límite, qué tamaño de
# ruta puede detectar la muestra y los pares HTMT con el valor que decide.
# -----------------------------------------------------------------------------

# Resamples recommended for reported results (Hair et al., 2021).
# ES: Remuestras recomendadas para los resultados que se informan.
.PL_BOOT_REPORT <- 10000L

# Scores with this many distinct values or fewer are read as "few levels"
# for the choice of the NCA ceiling (a rule of thumb of this module).
# ES: Con estos valores distintos o menos, las puntuaciones tienen "pocos
# niveles" para elegir el techo del NCA (regla práctica de este módulo).
.PL_NCA_FEW <- 10L

# A value as the report shows it. Thresholds are compared on it, so an AVE
# shown as 0.500 is never called "below 0.50".
# ES: Un valor como lo muestra el informe. Los umbrales se comparan con él:
# un AVE que se muestra como 0.500 nunca se califica de "menor de 0.50".
.pl_shown <- function(x) round(x, 3)

# The results the texts read, with every value that is compared with a
# threshold rounded as shown. The interval limits of the paths stay exact:
# whether they exclude 0 must not depend on rounding.
# ES: Los resultados que leen los textos, con los valores que se comparan con
# un umbral redondeados como se muestran. Los límites de los intervalos de las
# rutas quedan exactos.
.pl_shown_results <- function(loadings, r2, quality, structural, sm, hocq) {
    shown <- function(df, cols) {
        for (col in intersect(cols, names(df))) df[[col]] <- .pl_shown(df[[col]])
        df
    }
    if (!is.null(quality$reliability)) {
        quality$reliability$gap <- quality$reliability$rhoC - quality$reliability$omega
        quality$reliability <- shown(quality$reliability, c("rhoC", "ave"))
    }
    if (!is.null(quality$htmt)) quality$htmt <- shown(quality$htmt, "htmt")
    if (!is.null(quality$vif)) quality$vif <- shown(quality$vif, "vif")
    if (!is.null(structural$f2)) structural$f2 <- shown(structural$f2, "f2")
    if (!is.null(structural$vif)) structural$vif <- shown(structural$vif, "vif")
    if (!is.null(sm$HTMT)) sm$HTMT <- shown(sm$HTMT, "upper")
    if (!is.null(sm$hoc_htmt)) sm$hoc_htmt <- shown(sm$hoc_htmt, "upper")
    if (!is.null(hocq$measurement)) hocq$measurement <- shown(hocq$measurement, c("loading", "vif"))
    if (!is.null(hocq$reliability)) hocq$reliability <- shown(hocq$reliability, c("rhoC", "ave"))
    if (!is.null(hocq$htmt)) hocq$htmt <- shown(hocq$htmt, "htmt")
    list(loadings = shown(loadings, "loading"), r2 = shown(r2, "r2"), quality = quality,
         structural = structural, sm = sm, hocq = hocq)
}

# A percentage without decimals that never rounds up to 100 (199 of 200 is
# "99", not "100").
# ES: Un porcentaje sin decimales que nunca redondea a 100.
.pl_pct <- function(part, total) {
    format(if (part == total) 100 else floor(100 * part / total))
}

# Each path with its interval and whether it excludes 0.
# ES: Cada ruta con su intervalo y si excluye el 0.
.pl_path_evidence <- function(paths, sm, model, level) {
    k <- match(paste(unlist(model$cmap[paths$to]), "~", unlist(model$cmap[paths$from])), sm$paths$name)
    r <- sm$paths[k, , drop = FALSE]
    data.frame(label = paste(paths$from, paths$to, sep = " \u2192 "), estimate = r$estimate,
               lower = r$lower, upper = r$upper, se = r$se,
               sig = is.finite(r$lower) & (r$lower > 0 | r$upper < 0),
               interaction = grepl(.PL_X, paths$from, fixed = TRUE), stringsAsFactors = FALSE)
}

# Paths whose decision another seed could change: 0 lies within two Monte
# Carlo standard errors of the nearest interval limit. The limit is the
# a-quantile of B draws, whose standard error is sqrt(a (1 - a) / B) / f(q),
# with f the normal density of the bootstrap distribution (sd = se).
# ES: Rutas cuya decisión podría cambiar con otra semilla: el 0 está a menos
# de dos errores estándar de Monte Carlo del límite más cercano. El error del
# cuantil a de B remuestras es sqrt(a (1 - a) / B) / f(q).
.pl_borderline <- function(pt, draws, level) {
    a <- (1 - level) / 2
    mc <- pt$se * sqrt(a * (1 - a) / draws) / stats::dnorm(stats::qnorm(a))
    gap <- pmin(abs(pt$lower), abs(pt$upper))
    is.finite(gap) & is.finite(mc) & gap < 2 * mc
}

# Smallest path detected with 80% power (inverse square root method; Kock &
# Hadaya, 2018), two-sided at the confidence level of the intervals.
# ES: La ruta más pequeña que se detecta con potencia del 80% (método de la
# raíz cuadrada inversa), bilateral al nivel de confianza de los intervalos.
.pl_detectable_path <- function(n, level, power = 0.80) {
    (stats::qnorm(1 - (1 - level) / 2) + stats::qnorm(power)) / sqrt(n)
}

# Every HTMT pair, those of the higher-order constructs (stage 2) included,
# with the value that decides it: the upper bound with the resampling, the
# estimate without it.
# ES: Cada par HTMT, incluidos los de orden superior (etapa 2), con el valor
# que lo decide: el límite superior con remuestreo; si no, la estimación.
.pl_htmt_pairs <- function(quality, sm, model, hocq) {
    decide <- function(estimate, table, names) {
        if (is.null(sm)) return(estimate)
        if (is.null(table)) return(rep(NA_real_, length(names)))
        table$upper[match(names, table$name)]
    }
    h <- quality$htmt
    hp <- hocq$htmt
    cm <- if (is.null(model$mcmap)) model$cmap else model$mcmap
    rbind(data.frame(label = character(0), value = numeric(0), stringsAsFactors = FALSE),
          if (!is.null(h) && nrow(h))
              data.frame(label = paste(h$c1, h$c2, sep = "\u2013"),
                         value = decide(h$htmt, sm$HTMT, paste(unlist(cm[h$c1]), unlist(cm[h$c2]), sep = "~")),
                         stringsAsFactors = FALSE),
          if (!is.null(hp) && nrow(hp))
              data.frame(label = paste(hp$hoc, hp$other, sep = "\u2013"),
                         value = decide(hp$htmt, sm$hoc_htmt, paste(hp$a, hp$b, sep = "~")),
                         stringsAsFactors = FALSE))
}

# Number of distinct values of a score, apart from rounding noise.
# ES: Número de valores distintos de una puntuación, sin ruido de redondeo.
.pl_levels <- function(x) length(unique(round(x[is.finite(x)], 6)))
