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
# SEM path diagram drawn with semPlot (as SEMLj): constructs as ellipses,
# indicators as rectangles; reflective constructs point to their indicators
# (loadings), formative indicators point to their construct (weights). The
# PLS estimates are handed to semPlot as a semPlotModel built here, because
# semPlot reads lavaan-type fits and cSEM's is not one. The data are built in
# .run() and stored in image$state; the render function only draws.
# ES: Diagrama de rutas SEM con semPlot (como SEMLj): constructos como
# elipses, indicadores como rectángulos; los reflectivos apuntan a sus
# indicadores (cargas) y los indicadores formativos a su constructo (pesos).
# Las estimaciones de PLS se entregan a semPlot como un semPlotModel armado
# aquí, porque semPlot lee ajustes tipo lavaan y el de cSEM no lo es.
# -----------------------------------------------------------------------------

# Input: blocks; loadings (construct, type, indicator, loading, weight);
#   paths (from, to, estimate); r2 (construct, r2); sm - bootstrap summary
#   or NULL; model - internal names; indicators - show them; caption.
# Output: list(vars, pars, caption, n_layers, n_rows) for image$state.
# ES: Salida: lista con variables, parámetros y leyenda para image$state.
.pl_sem_state <- function(blocks, loadings, paths, r2, sm, model, indicators = TRUE, caption = "", hocq = NULL, digits = 3) {
    # Higher-order constructs are drawn as constructs whose lower-order
    # constructs stand before them, linked by loadings (reflective) or
    # weights (formative).
    # ES: Los constructos de orden superior se dibujan con sus constructos de
    # orden inferior delante, unidos por cargas o pesos.
    hocs <- if (is.null(model$hocs)) list() else model$hocs
    blocks_all <- c(blocks, lapply(hocs, function(h) list(label = h$label, vars = character(0), type = "hoc")))
    lab <- vapply(blocks_all, `[[`, "", "label")
    r2v <- stats::setNames(r2$r2, r2$construct)
    # Construct node names carry their R² (semPlot draws the name as label).
    # ES: El nombre del nodo lleva su R² (semPlot dibuja el nombre).
    node <- stats::setNames(vapply(lab, function(x)
        if (!is.null(r2v[x]) && is.finite(r2v[x])) paste0(x, "\nR\u00b2 = ", formatC(r2v[[x]], format = "f", digits = digits)) else x, ""), lab)
    sig_of <- function(name, tab) {
        if (is.null(sm) || is.null(sm[[tab]])) return(NA)
        r <- sm[[tab]][sm[[tab]]$name == name, , drop = FALSE]
        if (nrow(r) != 1 || !is.finite(r$lower)) return(NA)
        r$lower > 0 || r$upper < 0
    }
    pars <- list()
    add <- function(lhs, rhs, est, kind, sig = NA)
        pars[[length(pars) + 1]] <<- data.frame(lhs = lhs, rhs = rhs, est = est, kind = kind, sig = sig,
                                                stringsAsFactors = FALSE)
    man <- character(0)
    if (indicators) {
        for (i in seq_len(nrow(loadings))) {
            l <- loadings[i, ]
            v <- l$indicator
            # an indicator named like a construct gets a trailing space
            # ES: un indicador con el nombre de un constructo recibe un espacio
            vn <- if (v %in% node) paste0(v, " ") else v
            man <- c(man, vn)
            cc <- (if (is.null(model$mcmap)) model$cmap else model$mcmap)[[l$construct]]
            vv <- model$vmap[[v]]
            if (l$type == "formative")
                add(vn, node[[l$construct]], l$weight, "weight", sig_of(paste(cc, "<~", vv), "weights"))
            else
                add(node[[l$construct]], vn, l$loading, "loading")
        }
    }
    simple <- paths[!grepl(.PL_X, paths$from, fixed = TRUE), , drop = FALSE]
    for (k in seq_len(nrow(simple)))
        add(node[[simple$from[k]]], node[[simple$to[k]]], simple$estimate[k], "path",
            sig_of(paste(model$cmap[[simple$to[k]]], "~", model$cmap[[simple$from[k]]]), "paths"))
    # A moderation is drawn as researchers draw it: an arrow from the
    # moderator to the middle of the path it moderates (predictor ->
    # outcome), labelled with the coefficient of the interaction term. The
    # term itself is not a node. In "A × B" the first construct is the
    # predictor and the second the moderator, as in the moderation table.
    # semPlot draws arrows only between nodes, so these arrows are added
    # over its drawing (see .pl_plot_sem).
    # ES: Una moderación se dibuja como la dibujan los investigadores: una
    # flecha del moderador al centro de la ruta que modera, con el
    # coeficiente del término de interacción. El término no es un nodo.
    inter <- paths[grepl(.PL_X, paths$from, fixed = TRUE), , drop = FALSE]
    mods <- data.frame(pred = character(0), mod = character(0), out = character(0), est = numeric(0),
                       sig = logical(0), stringsAsFactors = FALSE)
    for (k in seq_len(nrow(inter))) {
        parts <- strsplit(inter$from[k], .PL_X, fixed = TRUE)[[1]]
        mods <- rbind(mods, data.frame(pred = node[[parts[1]]], mod = node[[parts[2]]], out = node[[inter$to[k]]],
                                       est = inter$estimate[k],
                                       sig = sig_of(paste(model$cmap[[inter$to[k]]], "~", model$cmap[[inter$from[k]]]), "paths"),
                                       stringsAsFactors = FALSE))
    }
    for (h in hocs) {
        hh <- model$m2$hmap[[h$label]]
        for (cpt in h$components) {
            r <- hocq$measurement[hocq$measurement$hoc == h$label & hocq$measurement$component == cpt, , drop = FALSE]
            ind <- model$m2$ind(cpt)
            if (h$type == "formative")
                add(node[[cpt]], node[[h$label]], r$weight, "hoc", sig_of(paste(hh, "<~", ind), "hoc_weights"))
            else
                add(node[[h$label]], node[[cpt]], r$loading, "hoc", sig_of(paste(hh, "=~", ind), "hoc_loadings"))
        }
    }
    pars <- if (length(pars)) do.call(rbind, pars) else
        data.frame(lhs = character(0), rhs = character(0), est = numeric(0), kind = character(0), sig = logical(0))
    endo <- unique(simple$to)
    man_u <- unique(man)
    # formative indicators are exogenous (they point to their construct)
    # ES: los indicadores formativos son exógenos (apuntan a su constructo)
    man_exo <- man_u %in% pars$lhs[pars$kind == "weight"]
    vars <- data.frame(name = c(man_u, unname(node)),
                       manifest = c(rep(TRUE, length(man_u)), rep(FALSE, length(node))),
                       exogenous = c(man_exo, !(names(node) %in% endo)),
                       stringsAsFactors = FALSE)
    # layout paths: the user's, plus each lower-order construct before its
    # higher-order construct
    # ES: rutas de la disposición: las del usuario y cada constructo de orden
    # inferior antes del suyo de orden superior
    lay_paths <- paths[!grepl(.PL_X, paths$from, fixed = TRUE), c("from", "to"), drop = FALSE]
    for (h in hocs) lay_paths <- rbind(lay_paths, data.frame(from = h$components, to = h$label, stringsAsFactors = FALSE))
    lay <- .pl_diagram_layout(blocks_all, lay_paths, paths, r2, NULL)
    simple_lay <- lay_paths
    xy <- .pl_sem_coords(lay$nodes, simple_lay, node, pars, vars)
    # top to bottom: indicator boxes side by side need a wider step
    # ES: de arriba abajo, las cajas lado a lado necesitan más separación
    tb <- .pl_sem_coords(lay$nodes, simple_lay, node, pars, vars, gap = 1.3, step = 0.9, side = 1.7,
                         row_off = 2.5, row_extra = 3.1, min_body = 2.3, layer = 1.4, push = FALSE)
    list(vars = vars, pars = pars, mods = mods, caption = caption, x = xy$x, y = xy$y, x_tb = -tb$y, y_tb = -tb$x,
         n_layers = length(unique(lay$nodes$layer)), n_rows = max(table(lay$nodes$layer)),
         n_ind = length(unique(man)), boot = !is.null(sm))
}

# Coordinates for the left-to-right tree (SmartPLS-like): constructs in
# columns by depth, ordered by the mean position of their predictors;
# the indicators of exogenous constructs in a column to the left, those of
# constructs that predict nothing in a column to the right, and those of
# constructs in the middle in a row above (formative or reflective), so no
# indicator sits on a structural arrow.
# ES: Coordenadas del árbol de izquierda a derecha (como SmartPLS):
# constructos en columnas por profundidad; indicadores de exógenos a la
# izquierda, de terminales a la derecha y de intermedios (formativos o
# reflectivos) en una fila arriba.
.pl_sem_coords <- function(nodes, simple, node, pars, vars, gap = 0.62, step = 1.4, side = 4,
                           row_off = 2.1, row_extra = 2.4, min_body = 1.5, layer = 1.6,
                           push = TRUE) {
    x <- stats::setNames(rep(0, nrow(vars)), vars$name)
    y <- x
    sides <- .pl_sem_sides(nodes, simple, node, pars)
    body <- vapply(sides, function(sd) max(min_body, gap * length(sd$left), gap * length(sd$right)), 0)
    order_y <- stats::setNames(rep(0, nrow(nodes)), nodes$label)
    col_x <- .pl_sem_column_x(nodes, sides, side, step, layer)
    lay_of <- stats::setNames(nodes$layer, nodes$label)
    for (l in sort(unique(nodes$layer))) {
        idx <- .pl_sem_column_order(which(nodes$layer == l), l, nodes, simple, order_y)
        extra <- vapply(nodes$label[idx], function(cl) if (length(sides[[cl]]$top)) row_extra else 0, 0)
        total <- sum(body[nodes$label[idx]] + extra) + 0.8 * (length(idx) - 1)
        place <- .pl_sem_column_top(idx, l, nodes, simple, lay_of, order_y, body, extra, total)
        top <- place$top
        for (j in seq_along(idx)) {
            cl <- nodes$label[idx[j]]
            sd <- sides[[cl]]
            nm <- node[[cl]]
            above <- if (place$row_above[j]) extra[[j]] else 0
            cy <- top - above - body[[cl]] / 2
            cx <- col_x[[as.character(l)]]
            x[[nm]] <- cx
            y[[nm]] <- cy
            order_y[[cl]] <- cy
            p <- .pl_sem_set_side(x, y, sd$left, cx - side, cy, gap)
            x <- p$x; y <- p$y
            p <- .pl_sem_set_side(x, y, sd$right, cx + side, cy, gap)
            x <- p$x; y <- p$y
            if (length(sd$top)) {
                x[sd$top] <- cx + (seq_along(sd$top) - (length(sd$top) + 1) / 2) * step
                y[sd$top] <- cy + if (place$row_above[j]) row_off else -row_off
            }
            top <- top - body[[cl]] - extra[[j]] - 0.8
        }
    }
    x <- .pl_sem_slide_rows(x, y, node, nodes, sides, simple, step)
    if (push) y <- .pl_sem_push_rows(x, y, node, nodes, sides, simple, step)
    list(x = unname(x), y = unname(y))
}

# The indicators of each construct, by side: left (exogenous), right (terminal)
# or top (endogenous with predictors); an endogenous formative construct keeps
# its indicators off the incoming paths too.
# ES: Los indicadores de cada constructo, por lado: izquierda (exógeno), derecha
# (terminal) o arriba (endógeno con predictores); un formativo endógeno también
# saca sus indicadores de las rutas que llegan.
.pl_sem_sides <- function(nodes, simple, node, pars) {
    sides <- lapply(nodes$label, function(cl) {
        nm <- node[[cl]]
        into <- pars$lhs[pars$rhs == nm & pars$kind == "weight"]
        outof <- pars$rhs[pars$lhs == nm & pars$kind == "loading"]
        exo <- !(cl %in% simple$to)
        term <- !(cl %in% simple$from)
        own <- c(into, outof)
        list(left = if (exo) own else character(0), right = if (!exo && term) own else character(0),
             top = if (!exo && !term) own else character(0))
    })
    names(sides) <- nodes$label
    sides
}

# Column positions: each column is as wide as what it holds (indicator columns
# at the sides, rows above or below), plus `layer` between columns for the path
# labels.
# ES: Cada columna es tan ancha como lo que contiene (indicadores a los lados,
# filas arriba o abajo), más `layer` entre columnas para las etiquetas de las rutas.
.pl_sem_column_x <- function(nodes, sides, side, step, layer) {
    layers <- sort(unique(nodes$layer))
    ext <- function(l, which) {
        cls <- nodes$label[nodes$layer == l]
        has <- any(vapply(sides[cls], function(sd) length(sd[[which]]) > 0, TRUE))
        row <- max(0, vapply(sides[cls], function(sd) (length(sd$top) - 1) * step / 2 + 0.6, 0))
        max(1.1, row, if (has) side + 0.6 else 0)
    }
    col_x <- stats::setNames(numeric(length(layers)), layers)
    for (k in seq_along(layers)[-1])
        col_x[k] <- col_x[k - 1] + ext(layers[k - 1], "right") + layer + ext(layers[k], "left")
    col_x
}

# Order of the constructs in a column: by the height of their predictors; in
# the first column, constructs that feed the same constructs stay together (e.g.
# the dimensions of a higher-order construct), so no other path runs between
# them. Interaction terms go last.
# ES: Orden de los constructos de una columna: por la altura de sus predictores;
# en la primera, los que alimentan a los mismos constructos quedan juntos (p. ej.
# las dimensiones de un constructo de orden superior). Los términos de interacción van al final.
.pl_sem_column_order <- function(idx, l, nodes, simple, order_y) {
    if (l > 0) {
        key <- vapply(nodes$label[idx], function(cl) {
            pr <- simple$from[simple$to == cl]
            if (length(pr)) mean(order_y[pr]) else 0
        }, 0)
        idx <- idx[order(-key)]
    } else {
        succ <- vapply(nodes$label[idx], function(cl) paste(sort(simple$to[simple$from == cl]), collapse = "|"), "")
        idx <- idx[order(match(succ, unique(succ)))]
    }
    c(idx[nodes$type[idx] != "interaction"], idx[nodes$type[idx] == "interaction"])
}

# Height of the first construct of a column. The first construct gets its row
# of indicators above, the others below. A path that skips the column (e.g. Qual
# -> Loy over Trust) runs near the middle: the column moves down and its rows go
# below, so the path passes above. In a column crossed by a skipping path, a lone
# construct sits at the mean height of its predictors, unless that path starts
# near that height.
# ES: Altura de la columna. El primer constructo lleva su fila arriba, los demás
# abajo. Una ruta que salta la columna pasa por el centro: la columna baja y sus
# filas van abajo, para que la ruta pase por encima. En una columna cruzada por una
# ruta que la salta, un constructo solo va a la altura media de sus predictores,
# salvo que esa ruta salga cerca de esa altura.
.pl_sem_column_top <- function(idx, l, nodes, simple, lay_of, order_y, body, extra, total) {
    row_above <- seq_along(idx) == 1
    top <- total / 2
    skip <- lay_of[simple$from] < l & lay_of[simple$to] > l
    pr <- if (l > 0 && length(idx) == 1) simple$from[simple$to == nodes$label[idx]] else character(0)
    centred <- FALSE
    if (any(skip) && length(pr) && all(lay_of[pr] < l)) {
        want <- mean(order_y[pr])
        near <- any(abs(order_y[simple$from[skip]] - want) < body[[nodes$label[idx]]] / 2 + 0.8)
        if (!near) {
            top <- want + body[[nodes$label[idx]]] / 2 + (if (row_above[1]) extra[[1]] else 0)
            centred <- TRUE
        }
    }
    if (any(skip) && !centred) {
        row_above <- rep(FALSE, length(idx))
        top <- total / 2 - 1.4
    }
    list(top = top, row_above = row_above)
}

# Puts the indicators of one side of a construct in a vertical stack.
# ES: Coloca los indicadores de un lado de un constructo en una columna vertical.
.pl_sem_set_side <- function(x, y, v, xx, cy, gap) {
    if (length(v)) {
        x[v] <- xx
        y[v] <- cy + rev(seq_along(v) - (length(v) + 1) / 2) * gap
    }
    list(x = x, y = y)
}

# A row of indicators can still lie on a path that arrives from a lower or
# higher construct (e.g. Like -> Qual under Qual's row): each row slides sideways
# to the nearest place that no path and no construct touches, keeping its height.
# ES: Una fila de indicadores aún puede quedar sobre una ruta que llega desde un
# constructo más bajo o más alto: cada fila se desliza al lugar más cercano que
# ninguna ruta ni constructo toque, sin cambiar su altura.
.pl_sem_slide_rows <- function(x, y, node, nodes, sides, simple, step) {
    seg <- simple[simple$from %in% names(node) & simple$to %in% names(node), , drop = FALSE]
    sx <- cbind(x[unlist(node[seg$from])], x[unlist(node[seg$to])])
    sy <- cbind(y[unlist(node[seg$from])], y[unlist(node[seg$to])])
    cons <- unlist(node[nodes$label])
    hits <- function(bx, by, own) {
        t <- seq(0.04, 0.96, length.out = 60)
        n <- 0
        for (i in seq_len(nrow(seg))) {
            px <- sx[i, 1] + t * (sx[i, 2] - sx[i, 1])
            py <- sy[i, 1] + t * (sy[i, 2] - sy[i, 1])
            n <- n + sum(vapply(seq_along(bx), function(k) any(abs(px - bx[k]) < step * 0.45 & abs(py - by[k]) < 0.45), TRUE))
        }
        other <- setdiff(cons, own)
        n + sum(vapply(seq_along(bx), function(k) any(abs(x[other] - bx[k]) < step * 0.45 + 1 & abs(y[other] - by[k]) < 0.9), TRUE))
    }
    for (cl in nodes$label) {
        v <- sides[[cl]]$top
        if (!length(v)) next
        nm <- node[[cl]]
        base <- x[v] - x[[nm]]
        k <- 0:length(v)
        shifts <- c(0, rbind(k[-1], -k[-1])) * step / 2
        cost <- vapply(shifts, function(s) hits(x[[nm]] + base + s, y[v], nm), 0)
        if (cost[1] > 0 && min(cost) < cost[1]) x[v] <- x[[nm]] + base + shifts[which.min(cost)]
    }
    x
}

# A path can still cross the coefficients of a row, which stand between the
# boxes and the construct: the row moves away from its construct until no path
# touches the boxes nor the band of the coefficients (left-to-right diagram).
# ES: Una ruta aún puede cruzar los coeficientes de una fila, que van entre
# las cajas y el constructo: la fila se aleja de su constructo hasta que
# ninguna ruta toque las cajas ni la franja de los coeficientes.
.pl_sem_push_rows <- function(x, y, node, nodes, sides, simple, step) {
    seg <- simple[simple$from %in% names(node) & simple$to %in% names(node), , drop = FALSE]
    t <- seq(0, 1, length.out = 200)
    for (cl in nodes$label) {
        v <- sides[[cl]]$top
        if (!length(v)) next
        nm <- node[[cl]]
        dir <- if (y[[v[1]]] > y[[nm]]) 1 else -1
        others <- setdiff(names(x), c(v, nm))
        free <- function(yy) {
            for (i in seq_len(nrow(seg))) {
                a <- node[[seg$from[i]]]; b <- node[[seg$to[i]]]
                px <- x[[a]] + t * (x[[b]] - x[[a]])
                py <- y[[a]] + t * (y[[b]] - y[[a]])
                near <- px > min(x[v]) - step * 0.6 & px < max(x[v]) + step * 0.6
                # from 0.45 beyond the boxes to 0.95 toward the construct
                # ES: de 0.45 por fuera de las cajas a 0.95 hacia el constructo
                d <- (py - yy) * dir
                if (any(near & d < 0.45 & d > -0.95)) return(FALSE)
            }
            !any(vapply(others, function(o) any(abs(x[[o]] - x[v]) < step + 0.5) && abs(y[[o]] - yy) < 1, TRUE))
        }
        y0 <- y[[v[1]]]
        ok <- Filter(free, y0 + dir * seq(0, 4, by = 0.1))
        if (length(ok)) y[v] <- ok[1]
    }
    y
}

# A semPlotModel from the state; slots are filled by name so that a semPlot
# release with more slots still gets a valid object.
# ES: Un semPlotModel a partir del estado; las ranuras se llenan por nombre.
.pl_sem_model <- function(state) {
    p <- state$pars
    pars <- data.frame(label = "", lhs = p$lhs, edge = rep("->", nrow(p)), rhs = p$rhs, est = p$est,
                       std = p$est, group = "", fixed = FALSE, par = seq_len(nrow(p)),
                       stringsAsFactors = FALSE)
    cl <- methods::getClass("semPlotModel", where = asNamespace("semPlot"))
    slots <- cl@slots
    args <- list(Class = cl)
    for (s in names(slots)) {
        args[[s]] <- switch(s,
            Pars = pars, Vars = state$vars, Computed = TRUE,
            switch(slots[[s]], data.frame = data.frame(), list = list(), logical = TRUE,
                   character = character(0), numeric = numeric(0), NULL))
    }
    args <- args[!vapply(args, is.null, TRUE)]
    do.call(methods::new, args)
}

# Line width of a coefficient of 1 (a coefficient of 0 has width 1).
# ES: Grosor de un coeficiente de 1 (uno de 0 tiene grosor 1).
.PL_EDGE_MAX <- 5

# Colour for the significant paths, or NULL when the option is off or the
# value is not a #rrggbb string.
# ES: color de las rutas significativas, o NULL si la opción está apagada
.pl_sig_color <- function(opts) {
    v <- opts$sigColor
    if (!isTRUE(opts$sigColorOn) || !is.character(v) || length(v) != 1 ||
        !grepl("^#[0-9a-fA-F]{6}$", v)) return(NULL)
    v
}

# Draws the diagram (base graphics, through qgraph). opts: the analysis
# options; theme: jamovi's theme (color[1] ink, fill[1] background, fill[2]
# soft fill).
# ES: Dibuja el diagrama (gráficos base, por qgraph).
# Node sizes and the room left for the measurement labels, in pixels and in
# qgraph units, with the layout coordinates. Split from .pl_plot_sem.
# ES: Tamaños de los nodos y espacio para las etiquetas de medida, en píxeles
# y en unidades de qgraph, con las coordenadas. Separado de .pl_plot_sem.
.pl_sem_geometry <- function(state, opts, width, height) {
    # qgraph sizes nodes relative to the device diagonal (its Cent2Edge with
    # normalize = TRUE gives 0.00749 * sqrt(width^2 + height^2) px per size
    # unit); the defaults give boxes of about 70 x 24 px and ellipses of
    # 115 x 56 px at any size; the size options scale them.
    # ES: qgraph mide los nodos respecto a la diagonal del dispositivo; por
    # defecto, cajas de unos 70 x 24 px y elipses de 115 x 56 px.
    unit <- 0.00749 * sqrt(width^2 + height^2)
    kl <- (if (is.null(opts$latentSize)) 11 else opts$latentSize) / 11
    km <- (if (is.null(opts$manifestSize)) 6 else opts$manifestSize) / 6
    # When the layout is tight for the image, nodes shrink to fit their
    # spacing (pixels per layout unit, after qgraph's margins).
    # ES: Si la disposición queda apretada, los nodos se achican.
    tb <- identical(opts$diagramLayout, "treeTB")
    gx <- if (tb) state$x_tb else state$x
    gy <- if (tb) state$y_tb else state$y
    geo <- if (tb) list(side = 1.7, step = 1.3, gap = 0.6) else list(side = 4, step = 1.4, gap = 0.62)
    ppx <- 0.84 * width / (diff(range(gx)) + 1.6)
    ppy <- 0.80 * height / (diff(range(gy)) + 1)
    man_w <- max(58, min(70 * km, 0.85 * (if (tb) geo$step * ppx else min(geo$step * ppx, 0.75 * geo$side * ppx))))
    man_h <- max(16, min(24 * km, 0.75 * (if (tb) 0.6 else geo$gap) * ppy))
    lat_w <- max(70, min(115 * kl, 1.0 * (if (tb) 2.3 else geo$side) * ppx))
    lat_h <- max(34, min(56 * kl, 0.9 * ppy))
    # Room for the measurement labels: in a crowded model (the image width is
    # capped in .prepareDiagram) the ellipse narrows so the gap between an
    # indicator column and its construct keeps about 100 px, twice the width
    # of a coefficient, and the labels shrink when it falls under 66 px.
    # ES: Espacio para las etiquetas de medida: en un modelo apretado la
    # elipse se angosta para dejar unos 100 px entre la columna de indicadores
    # y su constructo, el doble del ancho de un coeficiente, y las etiquetas
    # se achican si quedan menos de 66 px.
    meas_cex <- 0.9
    gap_px <- NA_real_
    if (!tb) {
        side_px <- geo$side * ppx
        lat_w <- max(70, min(lat_w, 2 * (side_px - man_w / 2 - 100)))
        gap_px <- side_px - man_w / 2 - lat_w / 2
        meas_cex <- 0.9 * max(0.7, min(1, gap_px / 66))
    }
    list(tb = tb, gx = gx, gy = gy, ppx = ppx, ppy = ppy, unit = unit,
         lat_w = lat_w, lat_h = lat_h, man_w = man_w, man_h = man_h, meas_cex = meas_cex,
         gap_px = gap_px)
}

# Position of each coefficient label along its arrow: near the indicator for
# measurement arrows, alternated for converging paths, near the predictor for
# moderated paths. Split from .pl_plot_sem.
# ES: Posición de la etiqueta de cada coeficiente a lo largo de su flecha.
# Separado de .pl_plot_sem.
.pl_sem_label_positions <- function(state, p, geom) {
    tb <- geom$tb; gx <- geom$gx; gy <- geom$gy; ppx <- geom$ppx; ppy <- geom$ppy
    man_w <- geom$man_w; man_h <- geom$man_h; lat_w <- geom$lat_w; lat_h <- geom$lat_h
    # Coefficients a little toward the indicator on measurement arrows
    # (where arrows converge on the construct the labels would pile up, and
    # right at the indicator they cover its box), midway on paths.
    # ES: Coeficientes cerca del indicador en las flechas de medida, al
    # medio en las rutas.
    lab_pos <- ifelse(p$kind == "weight", 0.45, ifelse(p$kind == "loading", 0.55, 0.5))
    # Measurement arrows: the label goes in the middle of the visible gap
    # between the indicator box and the construct ellipse (qgraph measures
    # the position between node centres), so it covers neither node.
    # ES: Flechas de medida: la etiqueta va al medio del tramo visible entre
    # la caja del indicador y la elipse del constructo (qgraph mide la
    # posición entre centros), así no tapa ningún nodo.
    pos_of <- stats::setNames(seq_along(state$vars$name), state$vars$name)
    for (k in which(p$kind %in% c("weight", "loading"))) {
        ind <- if (p$kind[k] == "weight") p$lhs[k] else p$rhs[k]
        con <- if (p$kind[k] == "weight") p$rhs[k] else p$lhs[k]
        dx <- (gx[pos_of[[con]]] - gx[pos_of[[ind]]]) * ppx
        dy <- (gy[pos_of[[con]]] - gy[pos_of[[ind]]]) * ppy
        len <- sqrt(dx^2 + dy^2)
        if (!is.finite(len) || len <= 0) next
        ux <- abs(dx) / len
        uy <- abs(dy) / len
        t_ind <- min(if (ux > 0) (man_w / 2) / ux else Inf, if (uy > 0) (man_h / 2) / uy else Inf)
        r_con <- 1 / sqrt((ux / (lat_w / 2))^2 + (uy / (lat_h / 2))^2)
        if (t_ind + r_con >= len) next
        # rows of indicators above or below (steep arrows): just outside the
        # box, where the arrows are spread out
        # ES: filas de indicadores arriba o abajo: justo fuera de la caja,
        # donde las flechas están separadas
        # (a row is recognised by its indicators sharing one height, or one
        # x in the top-to-bottom tree, also when it slid sideways)
        # ES: (una fila se reconoce porque sus indicadores comparten altura,
        # o x en el árbol de arriba abajo, también si se desplazó)
        own <- c(p$lhs[p$kind == "weight" & p$rhs == con], p$rhs[p$kind == "loading" & p$lhs == con])
        in_row <- length(own) > 1 && diff(range((if (tb) gx else gy)[pos_of[own]])) < 1e-9
        mid <- if (uy > ux || in_row) min((t_ind + 11) / len, 0.5) else (t_ind + len - r_con) / 2 / len
        lab_pos[k] <- if (p$kind[k] == "weight") mid else 1 - mid
    }
    # paths into the same construct alternate their label position so the
    # labels of converging paths do not stack
    # ES: las rutas hacia un mismo constructo alternan la posición de su
    # etiqueta para que no se apilen
    for (to in unique(p$rhs[p$kind == "path"])) {
        k <- which(p$kind == "path" & p$rhs == to)
        if (length(k) > 1) lab_pos[k] <- rep(c(0.36, 0.6), length.out = length(k))
    }
    # a moderated path keeps its label near the predictor: the moderation
    # arrow ends further along it
    # ES: una ruta moderada lleva su etiqueta cerca del predictor
    mods <- if (is.null(state$mods)) data.frame() else state$mods
    for (j in seq_len(nrow(mods)))
        lab_pos[p$kind == "path" & p$lhs == mods$pred[j] & p$rhs == mods$out[j]] <- 0.3
    lab_pos
}


# Draws the diagram (base graphics, through qgraph). opts: the analysis
# options; theme: jamovi's theme (color[1] ink, fill[1] background, fill[2]
# soft fill). Geometry and label positions are in .pl_sem_geometry() and
# .pl_sem_label_positions().
# ES: Dibuja el diagrama (gráficos base, por qgraph). La geometría y las
# posiciones de etiqueta están en .pl_sem_geometry() y .pl_sem_label_positions().
.pl_plot_sem <- function(state, opts, theme, width = 900, height = 600) {
    p <- state$pars
    if (!nrow(p)) return(FALSE)
    ink <- theme$color[1]
    soft <- theme$fill[2]
    back <- theme$fill[1]
    m <- .pl_sem_model(state)
    digits <- if (is.null(opts$edgeDigits)) 3 else as.integer(opts$edgeDigits)
    labels <- formatC(p$est, format = "f", digits = digits)
    labels[!is.na(p$sig) & p$sig] <- paste0(labels[!is.na(p$sig) & p$sig], "*")
    if (isFALSE(opts$edgeLabels)) labels <- rep("", length(labels))
    # Non-significant paths and weights are drawn dashed (semPlot draws
    # "fixed" parameters with fixedStyle). The styles are line types only:
    # semPlot reads any string with a digit as a line type, so a hex colour
    # there would break the plot; the colour goes in edge.color.
    # ES: Rutas y pesos no significativos van discontinuos.
    dashed <- !is.na(p$sig) & !p$sig & !isFALSE(opts$nonsigDashed)
    m@Pars$fixed <- dashed
    # Every arrow marked as significant (*) takes the colour the user picked:
    # structural paths, weights and the links of a higher-order construct with
    # its dimensions. First-order loadings are not tested and keep the ink.
    # ES: toda flecha significativa (*) toma el color elegido: rutas, pesos y
    # los vínculos de un constructo de orden superior con sus dimensiones. Las
    # cargas de primer orden no se contrastan y conservan la tinta.
    sig_col <- .pl_sig_color(opts)
    edge_col <- rep(ink, nrow(p))
    if (!is.null(sig_col)) edge_col[!is.na(p$sig) & p$sig] <- sig_col
    xy <- cbind(state$x, state$y)
    layout <- switch(if (is.null(opts$diagramLayout)) "treeLR" else opts$diagramLayout,
                     treeLR = list(xy, 1), treeTB = list(cbind(state$x_tb, state$y_tb), 1),
                     circle = list("circle2", 1), spring = list("spring", 1))
    if (is.null(state$x)) layout[[1]] <- "tree2"
    by_est <- !identical(opts$edgeWidth, "uniform")
    edge_max <- max(1, abs(p$est), abs(as.numeric(state$mods$est)), na.rm = TRUE)
    geom <- .pl_sem_geometry(state, opts, width, height)
    unit <- geom$unit; lat_w <- geom$lat_w; lat_h <- geom$lat_h
    man_w <- geom$man_w; man_h <- geom$man_h; meas_cex <- geom$meas_cex
    lab_pos <- .pl_sem_label_positions(state, p, geom)
    mods <- if (is.null(state$mods)) data.frame() else state$mods
    g <- semPlot::semPaths(m, what = if (by_est) "est" else "paths", whatLabels = "est", edgeLabels = labels,
                      layout = layout[[1]], rotation = layout[[2]], curve = 0,
                      sizeLat = lat_w / unit, sizeLat2 = lat_h / unit,
                      sizeMan = man_w / unit, sizeMan2 = man_h / unit,
                      nCharNodes = 0, label.cex = if (is.null(opts$nodeLabelSize)) 1 else opts$nodeLabelSize,
                      label.scale = FALSE,
                      edge.label.cex = (if (is.null(opts$edgeLabelSize)) 0.6 else opts$edgeLabelSize) *
                          ifelse(p$kind == "path", 1, meas_cex),
                      residuals = FALSE, intercepts = FALSE, thresholds = FALSE, exoCov = FALSE,
                      color = list(lat = soft, man = back),
                      border.color = ink, label.color = ink, edge.color = edge_col,
                      edge.label.color = ink, edge.label.bg = back,
                      fixedStyle = 2, freeStyle = 1,
                      fade = FALSE, esize = if (by_est) .PL_EDGE_MAX else 1.6, asize = 2.6,
                      # one scale for every arrow: width grows in proportion to
                      # |coefficient|, from 0 to 1. By default qgraph draws the
                      # lower three quarters of the coefficients at one width
                      # when the diagram has more than 20 arrows (its `cut`).
                      # ES: una sola escala: el grosor crece con |coeficiente|.
                      # Con más de 20 flechas, qgraph dibuja por defecto tres
                      # cuartas partes de los coeficientes con el mismo grosor.
                      cut = 0, minimum = 0, maximum = edge_max,
                      edge.label.position = lab_pos,
                      curvePivot = TRUE, mar = c(if (!isFALSE(opts$diagramCaption)) 7 else 3, 3, if (nzchar(opts$diagramTitle %or% "")) 6 else 3, 3),
                      bg = back, DoNotPlot = FALSE)
    if (nrow(mods))
        .pl_draw_moderation(g, mods, state$vars$name, labels = !isFALSE(opts$edgeLabels), digits = digits,
                            dashed = !isFALSE(opts$nonsigDashed), col = ink, sig_col = sig_col, ink = ink, back = back,
                            lwd_max = if (by_est) edge_max else NA,
                            lat_w = lat_w, lat_h = lat_h,
                            cex = if (is.null(opts$edgeLabelSize)) 0.6 else opts$edgeLabelSize)
    if (nzchar(opts$diagramTitle %or% ""))
        graphics::title(main = opts$diagramTitle, col.main = ink, font.main = 1, cex.main = 1.1, line = 0.5)
    if (!isFALSE(opts$diagramCaption) && nzchar(state$caption))
        graphics::mtext(paste(strwrap(state$caption, width = max(40, round(width / 7))), collapse = "\n"),
                        side = 1, line = 1, adj = 0, cex = 0.75, col = ink, padj = 1)
    TRUE
}

# Moderation arrows over semPlot's drawing: from the edge of the moderator's
# ellipse to a point 60% along the moderated path (between the centres of
# predictor and outcome; the path's own label sits at 30%), with the
# interaction coefficient at the middle of the arrow. Coordinates come from
# the qgraph object semPaths() returns, in the plot's user units; the
# ellipse size is converted from pixels. Dashed when the bootstrap interval
# includes 0, as the other paths.
# ES: Flechas de moderación sobre el dibujo de semPlot: del borde de la
# elipse del moderador a un punto al 60% de la ruta moderada, con el
# coeficiente de la interacción en el medio de la flecha.
.pl_draw_moderation <- function(g, mods, names, labels, digits, dashed, col, ink, back, lwd_max,
                                lat_w, lat_h, cex, sig_col = NULL) {
    xy <- tryCatch(g$layout, error = function(e) NULL)
    if (is.null(xy) || nrow(xy) != length(names)) return(invisible(FALSE))
    at <- function(n) xy[match(n, names), ]
    # qgraph scales widths and labels with the plot region (its normC); the
    # same factor keeps these arrows equal to its own
    # ES: qgraph escala grosores y etiquetas con la región de dibujo; el mismo
    # factor iguala estas flechas a las suyas
    scale <- sqrt(sum(graphics::par("pin")^2)) / sqrt(7^2 + 7^2)
    cex <- cex * scale
    rx <- abs(diff(graphics::grconvertX(c(0, lat_w / 2), "device", "user")))
    ry <- abs(diff(graphics::grconvertY(c(0, lat_h / 2), "device", "user")))
    for (j in seq_len(nrow(mods))) {
        a <- at(mods$pred[j]); b <- at(mods$out[j]); m <- at(mods$mod[j])
        if (anyNA(c(a, b, m))) next
        end <- a + 0.5 * (b - a)
        d <- end - m
        len <- sqrt(sum(d^2))
        if (!is.finite(len) || len <= 0) next
        u <- d / len
        r <- 1 / sqrt((u[1] / rx)^2 + (u[2] / ry)^2)
        start <- m + u * min(r, 0.8 * len)
        nonsig <- !is.na(mods$sig[j]) && !mods$sig[j]
        lwd <- if (is.na(lwd_max) || lwd_max <= 0) 1.6 else 1 + (.PL_EDGE_MAX - 1) * abs(mods$est[j]) / lwd_max
        arrow_col <- if (!is.null(sig_col) && !is.na(mods$sig[j]) && mods$sig[j]) sig_col else col
        graphics::arrows(start[1], start[2], end[1], end[2], length = 0.13, angle = 25, col = arrow_col,
                         lwd = lwd * scale, lty = if (dashed && nonsig) 2 else 1)
        if (labels) {
            lab <- formatC(mods$est[j], format = "f", digits = digits)
            if (!is.na(mods$sig[j]) && mods$sig[j]) lab <- paste0(lab, "*")
            mid <- (start + end) / 2
            w <- graphics::strwidth(lab, cex = cex) * 0.6
            h <- graphics::strheight(lab, cex = cex) * 0.8
            graphics::rect(mid[1] - w, mid[2] - h, mid[1] + w, mid[2] + h, col = back, border = NA)
            graphics::text(mid[1], mid[2], lab, cex = cex, col = ink)
        }
    }
    invisible(TRUE)
}

`%or%` <- function(a, b) if (is.null(a)) b else a
