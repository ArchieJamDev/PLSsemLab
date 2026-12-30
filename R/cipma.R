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
# Combined importance-performance map analysis (cIPMA; Hauff, Richter,
# Sarstedt & Ringle, 2024): the IPMA (importance = total effect, performance =
# mean 0-100 score) and the NCA on one map. For a target level of the outcome
# that the user sets (0-100), the ceiling line gives the level of each
# construct that is needed to reach it, in actual values of the 0-100 scores,
# and the percentage of cases strictly below that level is the size of the
# bubble of the necessary constructs.
#
# Two choices differ from the article and are declared in the report: the
# ceiling line is the one chosen for the NCA (CR-FDH by default; the article's
# example uses CE-FDH), and constructs whose only effect on the target is
# indirect are tested too (the article tests the direct antecedents).
#
# ES: Mapa importancia-desempeño combinado (cIPMA): el IPMA (importancia =
# efecto total, desempeño = media de la puntuación 0-100) y el NCA en un solo
# mapa. Para un nivel objetivo del resultado que fija el usuario (0-100), la
# línea de techo da el nivel que hace falta de cada constructo, en valores
# reales de las puntuaciones 0-100, y el porcentaje de casos estrictamente por
# debajo de ese nivel es el tamaño de la burbuja de los constructos
# necesarios. Dos decisiones difieren del artículo y se declaran en el
# informe: el techo es el elegido para el NCA (CR-FDH por defecto; el ejemplo
# del artículo usa CE-FDH), y también se prueban los constructos cuyo único
# efecto sobre el objetivo es indirecto (el artículo prueba los antecedentes
# directos).
# -----------------------------------------------------------------------------

# Every construct with an effect on each endogenous construct; direct: whether
# there is a path between the two.
# ES: Todo constructo con efecto sobre cada constructo endógeno; direct: si hay
# una ruta entre ambos.
.pl_cipma_pairs <- function(paths) {
    direct <- .pl_nca_pairs(paths)
    p <- .pl_effect_pairs(paths)
    p <- p[p$to %in% direct$to, , drop = FALSE]
    p$direct <- paste(p$from, p$to, sep = "::") %in% paste(direct$from, direct$to, sep = "::")
    rownames(p) <- NULL
    p
}

# Levels of the outcome in the bottleneck table: steps of 10 and the target.
# ES: Niveles del resultado en la tabla: pasos de 10 y el objetivo.
.pl_cipma_steps <- function(target) sort(unique(c(.PL_NCA_STEPS, target)))

# Level of the condition needed for one level of the outcome, both in actual
# 0-100 scores: -Inf = not necessary at that level ("NN"), NA = beyond the data
# or without a ceiling line. r: one entry of .pl_nca_outcome().
# ES: Nivel de la condición necesario para un nivel del resultado, ambos en
# puntuaciones reales 0-100: -Inf = no necesaria en ese nivel ("NN"), NA = más
# allá de los datos o sin línea de techo.
.pl_cipma_level <- function(r, ceiling, target) {
    s <- r$scope
    if (target > s[4] + .PL_NCA_EPS) return(NA_real_)
    # a level every case reaches, or a single peer (no ceiling zone)
    # ES: un nivel que todo caso alcanza, o un solo pico (sin zona techo)
    if (target <= s[3] + .PL_NCA_EPS || nrow(unique(r$peers)) < 2) return(-Inf)
    x <- if (ceiling == "ce") r$peers[which(r$peers[, 2] > target - .PL_NCA_EPS)[1], 1]
         else if (is.finite(r$slope) && r$slope > 0) (target - r$intercept) / r$slope
         else NA_real_
    if (is.na(x) || x > s[2] + .PL_NCA_EPS) return(NA_real_)
    if (x < s[1] + .PL_NCA_EPS) -Inf else unname(x)
}

# Percentage of cases strictly below the needed level (0 when none is needed).
# ES: Porcentaje de casos estrictamente por debajo del nivel necesario.
.pl_cipma_below <- function(x, level) {
    if (is.na(level)) return(NA_real_)
    100 * mean(x < level - .PL_NCA_EPS)
}

# One row per construct and target. ip: the table of .pl_ipma(); nca: results
# of .pl_nca_run() for the same pairs; scores: 0-100 scores.
# ES: Una fila por constructo y objetivo.
.pl_cipma <- function(ip, pairs, nca, scores, cmap, ceiling, target) {
    other <- setdiff(c("ce", "cr"), ceiling)
    necessary <- function(r, ce) identical(.pl_nca_verdict(r$effects[[ce]], r$p[[ce]]), "nca_necessary")
    out <- ip[c("from", "to", "importance", "performance", "quadrant", "sig")]
    out$direct <- pairs$direct[match(paste(ip$from, ip$to, sep = "::"), paste(pairs$from, pairs$to, sep = "::"))]
    for (k in seq_len(nrow(out))) {
        x <- scores[[cmap[[out$from[k]]]]]
        y <- scores[[cmap[[out$to[k]]]]]
        ok <- stats::complete.cases(x, y)
        r <- nca[[out$to[k]]][[cmap[[out$from[k]]]]]
        out$d[k] <- r$effects[[ceiling]]
        out$p[k] <- r$p[[ceiling]]
        out$necessary[k] <- necessary(r, ceiling)
        out$necessary_other[k] <- necessary(r, other)
        out$level[k] <- .pl_cipma_level(r, ceiling, target)
        out$below[k] <- .pl_cipma_below(x[ok], out$level[k])
        out$reached[k] <- 100 * mean(y[ok] >= target - .PL_NCA_EPS)
        out$highest[k] <- r$scope[4]
        out$levels_from[k] <- .pl_levels(x)
        out$levels_to[k] <- .pl_levels(y)
        out$important[k] <- abs(out$importance[k]) >= mean(abs(out$importance[out$to == out$to[k]]))
    }
    out$reading <- vapply(seq_len(nrow(out)), function(k) .pl_cipma_reading(out[k, ]), "")
    out
}

# The reading of one row. Necessity goes first; importance, the sign of the
# total effect and its test complete it. No cut-off separates "many" from "few"
# cases below the level: the article gives none, so the report gives the
# percentage and orders by it.
# ES: La lectura de una fila. Primero la necesidad; la completan la
# importancia, el signo del efecto total y su prueba. Ningún corte separa
# "muchos" de "pocos" casos por debajo: el artículo no da ninguno, así que el
# informe da el porcentaje y ordena por él.
.pl_cipma_reading <- function(r) {
    if (is.na(r$d)) return("c_nca_na")
    effect <- if (isFALSE(r$sig)) "ns" else if (r$importance < 0) "neg" else if (r$important) "high" else "low"
    if (!r$necessary) return(paste0("c_no_", effect))
    if (is.na(r$level)) return("c_must_na")
    if (is.infinite(r$level)) return("c_must_nn")
    if (r$below > 0) paste0("c_gap_", effect) else "c_must_ok"
}

# The combined map, from image$state: hollow bubbles for the necessary
# constructs, as large as their percentage of cases below the needed level,
# and small filled points for the others (the article's code). The percentage
# is written next to the name, so it does not depend on judging areas.
# ES: El mapa combinado: burbujas huecas para los constructos necesarios, tan
# grandes como su porcentaje de casos por debajo del nivel necesario, y puntos
# rellenos pequeños para los demás (el código del artículo). El porcentaje va
# junto al nombre, para no depender de comparar áreas.
.PL_CIPMA_SIZE <- c(4, 24)

# Where each name goes: beside its own mark (above, below, right, left or a
# corner), in the first place that touches no other name nor mark. Works in
# pixels of the panel (about 500 x 310), where text and marks have a fixed size.
# ES: Dónde va cada nombre: junto a su marca (encima, debajo, a los lados o en
# una esquina), en el primer lugar que no toque otro nombre ni otra marca.
# Trabaja en píxeles del panel, donde el texto y las marcas tienen tamaño fijo.
.pl_cipma_names <- function(x, y, label, radius, xlim, ylim, panel = c(500, 310)) {
    sx <- panel[1] / diff(xlim)
    sy <- panel[2] / diff(ylim)
    px <- (x - xlim[1]) * sx
    py <- (y - ylim[1]) * sy
    half_w <- 3.2 * nchar(label) + 2
    half_h <- 6
    places <- rbind(c(0, 1), c(0, -1), c(1, 0), c(-1, 0), c(1, 1), c(-1, 1), c(1, -1), c(-1, -1))
    marks <- cbind(px - radius, px + radius, py - radius, py + radius)
    taken <- matrix(numeric(0), 0, 4)
    overlap <- function(b, m) if (nrow(m)) sum(pmax(0, pmin(b[2], m[, 2]) - pmax(b[1], m[, 1])) *
                                               pmax(0, pmin(b[4], m[, 4]) - pmax(b[3], m[, 3]))) else 0
    out <- data.frame(x = x, y = y)
    for (i in order(-y, x)) {
        boxes <- t(apply(places, 1, function(p) {
            near <- if (all(p != 0)) 0.7 else 1
            cx <- px[i] + p[1] * (near * radius[i] + half_w[i] + 3)
            cy <- py[i] + p[2] * (near * radius[i] + half_h + 3)
            c(cx - half_w[i], cx + half_w[i], cy - half_h, cy + half_h)
        }))
        cost <- apply(boxes, 1, function(b) {
            outside <- max(0, -b[1], b[2] - panel[1], -b[3], b[4] - panel[2])
            overlap(b, taken) + overlap(b, marks[-i, , drop = FALSE]) + 100 * outside
        })
        b <- boxes[which.min(cost), ]
        taken <- rbind(taken, b)
        out$x[i] <- xlim[1] + mean(b[1:2]) / sx
        out$y[i] <- ylim[1] + mean(b[3:4]) / sy
    }
    out
}

.pl_plot_cipma <- function(state, ggtheme, theme) {
    d <- state$points
    ink <- theme$color[1]
    accent <- theme$color[2]
    size <- mean(abs(d$importance))
    lines <- c(if (any(d$importance >= 0)) size, if (any(d$importance < 0)) -size)
    d$share <- ifelse(d$necessary & !is.na(d$below), d$below, 0)
    # the size ggplot2::scale_size() gives (the area grows with the share)
    # ES: el tamaño que da ggplot2::scale_size() (el área crece con el porcentaje)
    mm <- ifelse(d$necessary, .PL_CIPMA_SIZE[1] + diff(.PL_CIPMA_SIZE) * sqrt(d$share / 100), 3)
    xs <- range(c(d$importance, lines, if (any(d$importance < 0)) 0))
    pad <- if (diff(xs) > 0) 0.2 * diff(xs) else 0.2 * max(abs(xs), 1)
    xlim <- xs + c(-pad, pad)
    ylim <- c(min(0, d$performance), max(100, d$performance))
    at <- .pl_cipma_names(d$importance, d$performance, d$label, 1.1 * mm, xlim, ylim)
    d$label_x <- at$x
    d$label_y <- at$y
    d$kind <- factor(ifelse(d$necessary, state$kinds[1], state$kinds[2]), levels = state$kinds)
    ggplot2::ggplot(d, ggplot2::aes(x = importance, y = performance)) +
        ggtheme +
        (if (any(d$importance < 0)) ggplot2::geom_vline(xintercept = 0, colour = ink, alpha = 0.4)) +
        ggplot2::geom_vline(xintercept = lines, linetype = "dashed", colour = ink, alpha = 0.6) +
        ggplot2::geom_hline(yintercept = mean(d$performance), linetype = "dashed", colour = ink, alpha = 0.6) +
        ggplot2::geom_point(data = d[!d$necessary, , drop = FALSE], ggplot2::aes(shape = kind, colour = kind), size = 3) +
        ggplot2::geom_point(data = d[d$necessary, , drop = FALSE],
                            ggplot2::aes(shape = kind, colour = kind, size = share), stroke = 1.3) +
        ggplot2::geom_text(ggplot2::aes(x = label_x, y = label_y, label = label), colour = ink, size = 3.6) +
        ggplot2::scale_shape_manual(values = stats::setNames(c(1, 16), state$kinds), limits = state$kinds, name = NULL) +
        ggplot2::scale_colour_manual(values = stats::setNames(c(accent, ink), state$kinds), limits = state$kinds, name = NULL) +
        ggplot2::scale_size(limits = c(0, 100), range = .PL_CIPMA_SIZE, guide = "none") +
        ggplot2::scale_y_continuous(limits = ylim) +
        ggplot2::scale_x_continuous(limits = xlim, expand = ggplot2::expansion(mult = 0)) +
        ggplot2::labs(x = state$x_lab, y = state$y_lab, title = state$title,
                      caption = paste(strwrap(state$caption, 95), collapse = "\n")) +
        ggplot2::guides(shape = ggplot2::guide_legend(override.aes = list(size = 4))) +
        ggplot2::theme(legend.position = "bottom", plot.caption = ggplot2::element_text(hjust = 0, size = 9))
}
