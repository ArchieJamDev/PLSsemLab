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
# The rule of the path diagram: constructs on the outline of the structural
# model, indicators outward, and no path over an indicator, over the arrows to
# the indicators or over another construct. Checked on the drawing itself (node
# sizes in pixels), for models of different shapes and for the three layouts
# that the module places.
# ES: La regla del diagrama: constructos en el contorno del modelo estructural,
# indicadores hacia afuera y ninguna ruta sobre un indicador, sobre las flechas
# a los indicadores ni sobre otro constructo. Se comprueba en el propio dibujo.
# -----------------------------------------------------------------------------

# Diagram state of a model without estimating it. sizes: number of indicators
# by construct (negative: formative); paths: "A>B" or "A*B>C" (moderation).
# ES: Estado del diagrama de un modelo sin estimarlo.
diagramState <- function(sizes, paths, hocs = list()) {
    blocks <- lapply(names(sizes), function(n)
        list(label = n, vars = paste0(tolower(n), seq_len(abs(sizes[[n]]))),
             type = if (sizes[[n]] < 0) "formative" else "reflective"))
    loadings <- do.call(rbind, lapply(blocks, function(b)
        data.frame(construct = b$label, type = b$type, indicator = b$vars, loading = 0.8, weight = 0.3)))
    ends <- strsplit(paths, ">", fixed = TRUE)
    tab <- data.frame(from = sub("*", PLSsemLab:::.PL_X, vapply(ends, `[`, "", 1), fixed = TRUE),
                      to = vapply(ends, `[`, "", 2), estimate = 0.4)
    all <- c(names(sizes), names(hocs))
    model <- list(cmap = stats::setNames(as.list(all), all),
                  vmap = stats::setNames(as.list(loadings$indicator), loadings$indicator),
                  hocs = lapply(names(hocs), function(h) list(label = h, components = hocs[[h]], type = "reflective")),
                  m2 = list(hmap = stats::setNames(as.list(names(hocs)), names(hocs)), ind = identity))
    links <- do.call(rbind, lapply(names(hocs), function(h)
        data.frame(hoc = h, component = hocs[[h]], weight = 0.5, loading = 0.9)))
    PLSsemLab:::.pl_sem_state(blocks, loadings, tab, data.frame(construct = unique(tab$to), r2 = 0.5), NULL, model,
                              hocq = list(measurement = links))
}

# What the lines run over that they should not.
# ES: Lo que las líneas pisan y no deberían.
diagramFaults <- function(state, layout) {
    size <- PLSsemLab:::.pl_sem_size(state, layout, TRUE)
    g <- PLSsemLab:::.pl_sem_geometry(state, list(diagramLayout = layout), size[1], size[2])
    at <- cbind(g$gx * g$ppx, g$gy * g$ppy)
    rownames(at) <- state$vars$name
    man <- state$vars$name[state$vars$manifest]
    con <- state$vars$name[!state$vars$manifest]
    p <- state$pars
    measure <- p$kind %in% c("weight", "loading")
    t <- seq(0, 1, length.out = 400)
    line <- function(a, b) cbind(a[1] + t * (b[1] - a[1]), a[2] + t * (b[2] - a[2]))
    on_box <- function(l, n) any(abs(l[, 1] - at[n, 1]) < g$man_w / 2 & abs(l[, 2] - at[n, 2]) < g$man_h / 2)
    on_ellipse <- function(l, n) any(((l[, 1] - at[n, 1]) / (g$lat_w / 2))^2 + ((l[, 2] - at[n, 2]) / (g$lat_h / 2))^2 < 1)
    side <- function(a, b, c) (b[1] - a[1]) * (c[2] - a[2]) - (b[2] - a[2]) * (c[1] - a[1])
    cross <- function(a, b, c, d) side(a, b, c) * side(a, b, d) < -1e-6 && side(c, d, a) * side(c, d, b) < -1e-6
    lines <- lapply(which(!measure), function(k) list(a = at[p$lhs[k], ], b = at[p$rhs[k], ], ends = c(p$lhs[k], p$rhs[k])))
    m <- state$mods
    for (j in seq_len(nrow(m)))
        lines <- c(lines, list(list(a = at[m$mod[j], ], b = (at[m$pred[j], ] + at[m$out[j], ]) / 2, ends = m$mod[j])))
    out <- character(0)
    for (s in lines) {
        l <- line(s$a, s$b)
        name <- paste(s$ends, collapse = " -> ")
        for (n in man) if (on_box(l, n)) out <- c(out, paste(name, "over", n))
        for (n in setdiff(con, s$ends)) if (on_ellipse(l, n)) out <- c(out, paste(name, "over", n))
        for (k in which(measure))
            if (cross(s$a, s$b, at[p$lhs[k], ], at[p$rhs[k], ])) out <- c(out, paste(name, "across", p$lhs[k], p$rhs[k]))
    }
    for (k in which(measure)) {
        l <- line(at[p$lhs[k], ], at[p$rhs[k], ])
        for (n in setdiff(man, c(p$lhs[k], p$rhs[k]))) if (on_box(l, n)) out <- c(out, paste(p$lhs[k], p$rhs[k], "over", n))
        for (n in setdiff(con, c(p$lhs[k], p$rhs[k]))) if (on_ellipse(l, n)) out <- c(out, paste(p$lhs[k], p$rhs[k], "over", n))
    }
    for (n in man) {
        hit <- abs(at[man, 1] - at[n, 1]) < g$man_w & abs(at[man, 2] - at[n, 2]) < g$man_h & man > n
        if (any(hit)) out <- c(out, paste(n, "overlaps", man[hit]))
    }
    out
}

test_that("no path runs over an indicator, its arrow or another construct", {
    models <- list(
        # two mediators in one column (the case reported on 1.3.0)
        # ES: dos mediadores en una columna (el caso visto en la 1.3.0)
        mediators = diagramState(list(LEAD = 4, AUT = 3, RES = 4, INT = 3, VIG = 3, DED = 3),
                                 c("AUT>LEAD", "DED>RES", "VIG>INT", "LEAD>INT", "RES>INT")),
        # a path that skips the mediator / una ruta que salta al mediador
        skip = diagramState(list(A = 3, B = 8, C = 3), c("A>B", "B>C", "A>C")),
        # three mediators, chained and in parallel
        # ES: tres mediadores, en cadena y en paralelo
        chain = diagramState(list(A = 2, B = 4, C = 4, D = 4, E = 3), c("A>B", "B>C", "C>D", "D>E", "A>C", "A>D", "A>E", "B>E")),
        parallel = diagramState(list(A = 5, B = 4, C = -6, D = 4, E = 3), c("A>B", "A>C", "A>D", "B>E", "C>E", "D>E", "A>E")),
        hair = diagramState(list(QUAL = -8, PERF = -5, CSOR = -5, ATTR = -3, COMP = 3, LIKE = 3, CUSA = 1, CUSL = 3),
                            c(outer(c("QUAL", "PERF", "CSOR", "ATTR"), c("COMP", "LIKE"), paste, sep = ">"),
                              "COMP>CUSA", "LIKE>CUSA", "COMP>CUSL", "LIKE>CUSL", "CUSA>CUSL")),
        # higher-order construct and moderation (the bank data)
        # ES: constructo de orden superior y moderación (datos del banco)
        bank = diagramState(list(Loy = 3, Trust = 4, Perf = 5, Like = 2, Qual = -6, Comp = -3),
                            c("Superior>Loy", "Qual>Loy", "Comp>Loy", "Comp>Qual", "Like>Qual", "Comp*Like>Qual"),
                            list(Superior = c("Trust", "Perf"))),
        acceptance = diagramState(list(PU = 4, PEOU = 4, ATT = 3, BI = 3, USE = 2, SN = 3, FC = 3),
                                  c("PEOU>PU", "PEOU>ATT", "PU>ATT", "PU>BI", "ATT>BI", "SN>PU", "SN>BI", "FC>USE", "BI>USE")))
    for (n in names(models)) for (layout in c("treeLR", "treeTB", "circle"))
        expect_identical(diagramFaults(models[[n]], layout), character(0), info = paste(n, layout))
})

test_that("the indicators of two constructs in one column point to opposite sides", {
    st <- diagramState(list(LEAD = 4, AUT = 3, RES = 4, INT = 3, VIG = 3, DED = 3),
                       c("AUT>LEAD", "DED>RES", "VIG>INT", "LEAD>INT", "RES>INT"))
    y <- stats::setNames(st$y, sub("\n.*", "", st$vars$name))
    expect_gt(y[["LEAD"]], y[["VIG"]])
    expect_true(all(y[paste0("lead", 1:4)] > y[["LEAD"]]))
    expect_lt(y[["RES"]], y[["VIG"]])
    expect_true(all(y[paste0("res", 1:4)] < y[["RES"]]))
})

test_that("paths cross each other only when the model leaves no other way", {
    cost <- function(order) {
        nodes <- data.frame(label = c("A", "B", "M", "N", "Y"), layer = c(0, 0, 1, 1, 2))
        links <- data.frame(from = order, to = c("N", "M", "Y", "Y"), weight = 1)
        arr <- PLSsemLab:::.pl_sem_arrange(nodes, links, stats::setNames(rep(3, 5), nodes$label))
        pos <- stats::setNames(arr$pos, arr$label)
        a <- range(pos[c("A", "N")]); b <- range(pos[c("B", "M")])
        (a[1] < b[1] && b[1] < a[2] && a[2] < b[2]) || (b[1] < a[1] && a[1] < b[2] && b[2] < a[2])
    }
    # A -> N and B -> M would cross in the order of the boxes
    # ES: A -> N y B -> M se cruzarían en el orden de las cajas
    expect_false(cost(c("A", "B", "M", "N")))
})

test_that("an indicator can be called like a construct", {
    st <- diagramState(list(A = 2, B = 2), "A>B")
    clash <- st$vars$name
    expect_equal(anyDuplicated(clash), 0)
    nodes <- data.frame(label = c("A", "B\nR2"), layer = 0:1)
    arr <- PLSsemLab:::.pl_sem_arrange(nodes, data.frame(from = "A", to = "B\nR2", weight = 1), c(A = 1, "B\nR2" = 1))
    xy <- PLSsemLab:::.pl_sem_tree(arr, data.frame(from = "A", to = "B\nR2"),
                                   data.frame(pred = character(0), mod = character(0), out = character(0)),
                                   list(A = "B", "B\nR2" = "b1"), PLSsemLab:::.PL_TREE_LR)
    expect_lt(xy$along[["B"]], xy$along[["A"]])
    expect_gt(xy$along[["b1"]], xy$along[["B\nR2"]])
})
