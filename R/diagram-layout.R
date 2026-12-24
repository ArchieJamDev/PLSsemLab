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
# Where the path diagram puts constructs and indicators. One rule: the
# constructs stand on the outline of the structural model and the paths run
# inside it, so the indicators of every construct can point outward and no
# path runs over them. The first column has its indicators at the left, the
# last one at the right, and each construct in between belongs to the upper or
# to the lower edge, with its row above or below.
# ES: Dónde pone el diagrama los constructos y los indicadores. Una sola
# regla: los constructos van en el contorno del modelo estructural y las rutas
# por dentro, de modo que los indicadores de cada constructo salen hacia
# afuera y ninguna ruta pasa sobre ellos. La primera columna los lleva a la
# izquierda, la última a la derecha y cada constructo intermedio pertenece al
# borde superior o al inferior, con su fila arriba o abajo.
# -----------------------------------------------------------------------------

# Edge of the outline for each construct and its order in it.
# Input: nodes (label, layer); links (from, to, weight) - construct labels;
#   n_ind - number of indicators by construct label.
# Output: nodes with side (left, right, top, bottom) and ord (order in its
#   column), chosen so that the fewest paths cross each other. Two paths
#   between points of an outline cross only when their ends alternate along it.
# ES: Borde del contorno y orden de cada constructo, elegidos para que se
# crucen las menos rutas posibles entre sí. Dos rutas entre puntos de un
# contorno solo se cruzan si sus extremos se alternan a lo largo de él.
.pl_sem_arrange <- function(nodes, links, n_ind) {
    n <- nrow(nodes)
    layer <- nodes$layer
    last <- max(layer)
    mid <- which(layer > 0 & layer < last)
    from <- match(links$from, nodes$label)
    to <- match(links$to, nodes$label)
    size <- pmax(n_ind[nodes$label], 1.5)
    position <- function(top, ord) {
        # clockwise from the bottom of the first column
        # ES: en sentido horario desde abajo de la primera columna
        edge <- ifelse(layer == 0, 1, ifelse(layer == last, 3, ifelse(top, 2, 4)))
        along <- c(-1, 1, 1, -1)[edge] * (ifelse(edge %in% c(2, 4), layer, 0) * (n + 1) + ord)
        pos <- integer(n)
        pos[order(edge, along)] <- seq_len(n)
        pos
    }
    both <- outer(links$weight, links$weight)
    cost <- function(top, ord) {
        pos <- position(top, ord)
        a <- pmin(pos[from], pos[to])
        b <- pmax(pos[from], pos[to])
        cross <- outer(a, a, "<") & outer(b, a, ">") & outer(b, b, "<")
        crossings <- sum(both[cross])
        # ties: a narrow drawing, the user's order, rows above
        # ES: empates: dibujo angosto, orden del usuario, filas arriba
        width <- max(sum(size[mid][top[mid]]), sum(size[mid][!top[mid]]), 0)
        crossings + 0.02 * width + 0.002 * sum(abs(ord - seq_len(n))) + 0.004 * sum(!top[mid])
    }
    pairs <- which(outer(layer, layer, "==") & upper.tri(diag(n)), arr.ind = TRUE)
    improve <- function(top, ord) {
        best <- cost(top, ord)
        repeat {
            before <- best
            for (i in mid) {
                try_top <- top
                try_top[i] <- !top[i]
                v <- cost(try_top, ord)
                if (v < best - 1e-9) { best <- v; top <- try_top }
            }
            for (k in seq_len(nrow(pairs))) {
                i <- pairs[k, 1]; j <- pairs[k, 2]
                try_ord <- ord
                try_ord[c(i, j)] <- ord[c(j, i)]
                try_top <- top
                try_top[c(i, j)] <- top[c(j, i)]
                for (swapped in list(top, try_top)) {
                    v <- cost(swapped, try_ord)
                    if (v < best - 1e-9) { best <- v; top <- swapped; ord <- try_ord; break }
                }
            }
            if (best >= before - 1e-9) break
        }
        list(top = top, ord = ord, cost = best)
    }
    # Starting points: every up/down pattern of up to 4 constructs, or a fixed
    # sample of patterns (no random numbers, so the drawing never changes).
    # ES: Puntos de partida: todos los patrones arriba/abajo de hasta 4
    # constructos, o una muestra fija (sin azar: el dibujo no cambia).
    codes <- if (length(mid) <= 4) seq_len(2^length(mid)) - 1 else round(seq(0, 2^min(length(mid), 30) - 1, length.out = 12))
    best <- NULL
    for (code in codes) {
        top <- rep(TRUE, n)
        top[mid] <- (code %/% 2^(seq_along(mid) - 1)) %% 2 == 0
        found <- improve(top, seq_len(n))
        if (is.null(best) || found$cost < best$cost - 1e-9) best <- found
    }
    nodes$side <- ifelse(layer == 0, "left", ifelse(layer == last, "right", ifelse(best$top, "top", "bottom")))
    nodes$ord <- best$ord
    nodes$pos <- position(best$top, best$ord)
    nodes
}

# Sizes of the layered tree, in layout units; `along` is the direction of the
# paths and `across` the other one. Left to right, `along` is horizontal; top
# to bottom, the same drawing is turned, so boxes and ellipses swap their sides.
#   gap: between indicators of the first and last columns; step: between those
#   of a row; side, row: distance from the construct to its indicators; layer:
#   between columns; ell, box: half sizes of ellipse and box (along, across).
# ES: Tamaños del árbol en unidades de la disposición; `along` es la dirección
# de las rutas y `across` la otra. De arriba abajo es el mismo dibujo girado.
.PL_TREE_LR <- list(gap = 0.62, step = 1.4, side = 4, row = 2.2, layer = 1.6, body = 1.5,
                    ell = c(0.85, 0.5), box = c(0.5, 0.25))
.PL_TREE_TB <- list(gap = 1.3, step = 0.9, side = 1.9, row = 3.3, layer = 1.4, body = 2.3,
                    ell = c(0.45, 1.0), box = c(0.25, 0.6))

# Coordinates of constructs and indicators in the layered tree.
# Input: arr - from .pl_sem_arrange(); links (from, to) - every arrow between
#   constructs; mods (pred, mod, out) - labels; ind - indicators by construct
#   label; dims - one of the lists above.
# Output: list(along, across): named positions, constructs by label.
# ES: Coordenadas de constructos e indicadores en el árbol por capas.
.pl_sem_tree <- function(arr, links, mods, ind, dims) {
    # widening the columns flattens every path, which frees what raising
    # constructs alone cannot
    # ES: ensanchar las columnas aplana las rutas, y libera lo que no se logra
    # solo con alejar constructos
    for (wide in 1.4^(0:4)) {
        d <- dims
        d$layer <- dims$layer * wide
        d$spare <- 3 * (wide - 1)
        placed <- .pl_sem_place(arr, links, mods, ind, d)
        if (placed$clear) break
    }
    u <- placed$along
    v <- placed$across
    for (i in seq_len(nrow(arr))) {
        own <- ind[[arr$label[i]]]
        if (!length(own)) next
        k <- seq_along(own) - (length(own) + 1) / 2
        at <- arr$label[i]
        if (arr$side[i] %in% c("left", "right")) {
            u[own] <- u[[at]] + (if (arr$side[i] == "left") -1 else 1) * d$side
            v[own] <- v[[at]] - k * d$gap
        } else {
            u[own] <- u[[at]] + k * d$step
            v[own] <- v[[at]] + (if (arr$side[i] == "top") 1 else -1) * d$row
        }
    }
    list(along = u, across = v)
}

# Positions of the constructs. Those of the upper and lower edges start near
# the middle and move outward, a little at a time, until no path passes over
# them, their indicators or anything beyond.
# ES: Posiciones de los constructos. Los de los bordes superior e inferior
# empiezan cerca del centro y se alejan poco a poco hasta que ninguna ruta
# pasa sobre ellos, sus indicadores o más afuera.
.pl_sem_place <- function(arr, links, mods, ind, d) {
    n <- nrow(arr)
    n_ind <- vapply(arr$label, function(l) length(ind[[l]]), 0L)
    # half width of the row of indicators (or of the ellipse)
    # ES: medio ancho de la fila de indicadores (o de la elipse)
    row_half <- ifelse(n_ind > 0, (n_ind - 1) / 2 * d$step + d$box[1], 0)
    half <- pmax(row_half, d$ell[1]) + 0.15
    u <- v <- stats::setNames(numeric(n), arr$label)
    column <- function(side) which(arr$side == side)[order(arr$ord[arr$side == side])]
    for (side in c("left", "right")) {
        idx <- column(side)
        body <- pmax(d$body, d$gap * n_ind[idx]) + 0.8
        v[idx] <- sum(body) / 2 - cumsum(body) + body / 2
    }
    # Columns from left to right. A construct needs room for the paths that
    # arrive from the previous column; its row of indicators, only not to
    # touch the previous row of the same edge.
    # ES: Columnas de izquierda a derecha. Un constructo necesita sitio para las
    # rutas que llegan de la columna anterior; su fila, solo no tocar la fila
    # anterior del mismo borde.
    apart <- 2 * d$ell[1] + d$layer
    behind <- 0
    used <- c(top = 1, bottom = 1) * (d$ell[1] + 0.3)
    for (l in setdiff(sort(unique(arr$layer)), c(0, max(arr$layer)))) {
        here <- behind + apart
        for (s in names(used)) {
            idx <- which(arr$layer == l & arr$side == s)
            for (k in idx[order(arr$ord[idx])]) {
                # those of one column that share an edge stand side by side
                # ES: los de una misma columna y borde van uno junto a otro
                u[k] <- max(here, used[[s]] + half[k] + d$spare)
                used[[s]] <- u[k] + half[k]
                behind <- max(behind, u[k])
            }
        }
    }
    u[arr$side == "right"] <- if (max(arr$layer) > 0) max(behind + apart, used + d$ell[1] + 0.3) else 0
    out <- c(top = 1, bottom = -1, left = 0, right = 0)[arr$side]
    if (all(c("top", "bottom") %in% arr$side)) v[out != 0] <- (d$ell[2] + 0.9) * out[out != 0]
    a <- match(links$from, arr$label)
    b <- match(links$to, arr$label)
    mp <- match(mods$pred, arr$label); mm <- match(mods$mod, arr$label); mo <- match(mods$out, arr$label)
    t <- seq(0, 1, length.out = 120)
    margin <- 0.3
    for (step in seq_len(120)) {
        # paths and moderation arrows (from the moderator to mid-path)
        # ES: rutas y flechas de moderación (del moderador al medio de la ruta)
        u1 <- c(u[a], u[mm]); v1 <- c(v[a], v[mm])
        u2 <- c(u[b], (u[mp] + u[mo]) / 2); v2 <- c(v[b], (v[mp] + v[mo]) / 2)
        pu <- outer(u1, 1 - t) + outer(u2, t)
        pv <- outer(v1, 1 - t) + outer(v2, t)
        hit <- vapply(seq_len(n), function(k) {
            own <- c(a == k | b == k, mm == k)
            du <- abs(pu - u[k])
            if (out[k] == 0)
                return(any(du[!own, ] < d$ell[1] + margin & abs(pv[!own, ] - v[k]) < d$ell[2] + margin))
            dv <- (pv - v[k]) * out[k]
            # the outward zone: ellipse, arrows to the indicators and boxes
            # ES: la zona hacia afuera: elipse, flechas a los indicadores y cajas
            grow <- pmin(pmax(dv, 0) / d$row, 1)
            zone <- d$ell[1] + pmax(row_half[k] - d$ell[1], 0) * grow + margin
            if (any(du[!own, ] < zone[!own, ] & dv[!own, ] > -d$ell[2] - margin)) return(TRUE)
            # its own paths leave below the fan of indicators
            # ES: sus propias rutas salen por debajo del abanico de indicadores
            n_ind[k] > 0 && any(dv[own, ] > d$ell[2] / 2 &
                                    dv[own, ] * (row_half[k] + 0.2) > du[own, ] * (d$row - d$box[2] - 0.2))
        }, TRUE)
        move <- hit & out != 0
        if (!any(move)) break
        v[move] <- v[move] + 0.2 * out[move]
    }
    list(along = u, across = v, clear = !any(hit))
}

# Coordinates of the circle: constructs on a circle, paths inside it and the
# indicators of each construct on an outer circle, in front of it.
# ES: Coordenadas del círculo: constructos en un círculo, rutas por dentro e
# indicadores de cada constructo en un círculo exterior, frente a él.
.pl_sem_circle <- function(arr, ind) {
    idx <- order(arr$pos)
    n <- length(idx)
    n_ind <- vapply(arr$label[idx], function(l) length(ind[[l]]), 0L)
    share <- pmax(n_ind, 2, 0.7 * mean(n_ind))
    sector <- 2 * pi * share / sum(share)
    # clockwise, with the first column at the left
    # ES: en sentido horario, con la primera columna a la izquierda
    first <- arr$side[idx] == "left"
    angle <- pi - (cumsum(sector) - sector / 2 - sum(sector[first]) / 2)
    # far enough apart, and a path between the neighbours of a construct
    # passes clear of it
    # ES: separados, y una ruta entre los vecinos de un constructo no lo toca
    near <- if (n > 1) min(pi, (sector + c(sector[-1], sector[1])) / 2) else pi
    inner <- if (n > 1) max(2, min(16, max(1.2 / sin(near / 2), 1.35 / (1 - cos(near))))) else 0
    outer <- max(inner + 3, 1.35 * sum(share) / (2 * pi))
    x <- y <- numeric(0)
    for (j in seq_len(n)) {
        at <- arr$label[idx[j]]
        x[at] <- inner * cos(angle[j])
        y[at] <- inner * sin(angle[j])
        own <- ind[[at]]
        if (!length(own)) next
        # the arrows stay outside the inner circle / fuera del círculo interior
        most <- if (n > 1) 1.8 * acos(inner / outer) / max(1, length(own) - 1) else 2 * pi / length(own)
        by <- min(1.6 / outer, sector[j] / length(own), most)
        where <- angle[j] - (seq_along(own) - (length(own) + 1) / 2) * by
        x[own] <- outer * cos(where)
        y[own] <- outer * sin(where)
    }
    list(x = x, y = y)
}

# Size of the image in pixels, from the extent of the layout, so that boxes keep
# their size and their distances whatever the model; only a very large model
# reaches the limits, and its boxes then shrink (see .pl_sem_geometry).
# ES: Tamaño de la imagen según la extensión de la disposición, para que las
# cajas conserven tamaño y distancias; solo un modelo muy grande llega a los
# límites, y entonces sus cajas se achican.
.pl_sem_size <- function(state, layout, caption) {
    span <- function(v, pad) diff(range(v)) + pad
    if (identical(layout, "treeTB"))
        return(c(max(560, min(2600, 68 * span(state$x_tb, 1.6) + 120)),
                 max(360, min(3000, 75 * span(state$y_tb, 1) + 170))))
    circle <- identical(layout, "circle")
    c(max(560, min(3000, 78 * span(if (circle) state$x_c else state$x, 1.6) + 120)),
      max(360, min(2400, 62 * span(if (circle) state$y_c else state$y, 1) + if (caption) 170 else 110)))
}
