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
    sig_of <- function(name, tab) .pl_sem_sig(sm, name, tab)
    drawn <- .pl_sem_pars(node, loadings, paths, model, hocs, hocq, sig_of, indicators)
    pars <- drawn$pars
    man_u <- unique(drawn$manifest)
    mods <- .pl_sem_mods(node, paths, model, sig_of)
    # formative indicators are exogenous (they point to their construct)
    # ES: los indicadores formativos son exógenos (apuntan a su constructo)
    man_exo <- man_u %in% pars$lhs[pars$kind == "weight"]
    vars <- data.frame(name = c(man_u, unname(node)),
                       manifest = c(rep(TRUE, length(man_u)), rep(FALSE, length(node))),
                       exogenous = c(man_exo, !(names(node) %in% paths$to[!grepl(.PL_X, paths$from, fixed = TRUE)])),
                       stringsAsFactors = FALSE)
    c(list(vars = vars, pars = pars, mods = mods, caption = caption),
      .pl_sem_places(node, blocks_all, paths, r2, hocs, pars, mods, vars),
      list(n_ind = length(man_u), boot = !is.null(sm)))
}

# TRUE when the interval of one estimate excludes 0; NA without the bootstrap.
# ES: TRUE cuando el intervalo de una estimación excluye 0; NA sin bootstrap.
.pl_sem_sig <- function(sm, name, tab) {
    if (is.null(sm) || is.null(sm[[tab]])) return(NA)
    r <- sm[[tab]][sm[[tab]]$name == name, , drop = FALSE]
    if (nrow(r) != 1 || !is.finite(r$lower)) return(NA)
    r$lower > 0 || r$upper < 0
}

# The arrows of the diagram (loadings, weights, paths, links of the
# higher-order constructs) and the names of the indicators drawn.
# ES: Las flechas del diagrama (cargas, pesos, rutas, vínculos del orden
# superior) y los nombres de los indicadores dibujados.
.pl_sem_pars <- function(node, loadings, paths, model, hocs, hocq, sig_of, indicators) {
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
    list(pars = pars, manifest = man)
}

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
.pl_sem_mods <- function(node, paths, model, sig_of) {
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
    mods
}

# Where each node goes, in the three layouts (left to right, top to bottom,
# circle), and the size of the grid.
# ES: Dónde va cada nodo en las tres disposiciones y el tamaño de la rejilla.
.pl_sem_places <- function(node, blocks_all, paths, r2, hocs, pars, mods, vars) {
    # layout paths: the user's, plus each lower-order construct before its
    # higher-order construct
    # ES: rutas de la disposición: las del usuario y cada constructo de orden
    # inferior antes del suyo de orden superior
    lay_paths <- paths[!grepl(.PL_X, paths$from, fixed = TRUE), c("from", "to"), drop = FALSE]
    for (h in hocs) lay_paths <- rbind(lay_paths, data.frame(from = h$components, to = h$label, stringsAsFactors = FALSE))
    lay <- .pl_diagram_layout(blocks_all, lay_paths, paths, r2, NULL)
    layers <- length(unique(lay$nodes$layer))
    rows <- max(table(lay$nodes$layer))
    # the indicators of each construct, in the user's order
    # ES: los indicadores de cada constructo, en el orden del usuario
    ind <- lapply(stats::setNames(node, names(node)), function(nm)
        c(pars$lhs[pars$rhs == nm & pars$kind == "weight"], pars$rhs[pars$lhs == nm & pars$kind == "loading"]))
    names(ind) <- node
    # node names are the keys: an indicator may be called like a construct
    # ES: las claves son los nombres de los nodos: un indicador puede llamarse
    # como un constructo
    known <- lay_paths$from %in% names(node) & lay_paths$to %in% names(node)
    links <- unique(data.frame(from = unname(node[lay_paths$from[known]]), to = unname(node[lay_paths$to[known]]),
                               stringsAsFactors = FALSE))
    places <- data.frame(label = unname(node[lay$nodes$label]), layer = lay$nodes$layer, stringsAsFactors = FALSE)
    # a moderator near the predictor it moderates keeps its arrow short
    # ES: un moderador cerca del predictor que modera acorta su flecha
    pull <- data.frame(from = mods$mod, to = mods$pred, stringsAsFactors = FALSE)
    arr <- .pl_sem_arrange(places, rbind(cbind(links, weight = rep(1, nrow(links))),
                                         cbind(pull, weight = rep(0.5, nrow(pull)))), lengths(ind))
    lr <- .pl_sem_tree(arr, links, mods, ind, .PL_TREE_LR)
    tb <- .pl_sem_tree(arr, links, mods, ind, .PL_TREE_TB)
    ci <- .pl_sem_circle(arr, ind)
    at <- function(v) unname(v[vars$name])
    list(x = at(lr$along), y = at(lr$across), x_tb = -at(tb$across), y_tb = -at(tb$along),
         x_c = at(ci$x), y_c = at(ci$y), n_layers = layers, n_rows = rows)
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
    circle <- identical(opts$diagramLayout, "circle") && !is.null(state$x_c)
    gx <- if (tb) state$x_tb else if (circle) state$x_c else state$x
    gy <- if (tb) state$y_tb else if (circle) state$y_c else state$y
    geo <- if (tb) list(side = 1.7, step = 1.3, gap = 0.6) else list(side = 4, step = 1.4, gap = 0.62)
    ppx <- 0.84 * width / (diff(range(gx)) + 1.6)
    ppy <- 0.80 * height / (diff(range(gy)) + 1)
    man_w <- max(58, min(70 * km, 0.85 * (if (tb) geo$step * ppx else min(geo$step * ppx, 0.75 * geo$side * ppx))))
    man_h <- max(16, min(24 * km, 0.75 * (if (tb) 0.6 else geo$gap) * ppy))
    lat_w <- max(70, min(115 * kl, 1.0 * (if (tb) 2.3 else geo$side) * ppx))
    lat_h <- max(34, min(56 * kl, 0.9 * ppy))
    # an image at its largest size may still be tight for a very long model:
    # boxes and ellipses never outgrow the room the layout gave them
    # ES: en un modelo muy largo la imagen a su tamaño máximo aún puede quedar
    # apretada: cajas y elipses nunca superan el espacio de la disposición
    man_w <- min(man_w, 0.92 * (if (tb) 1.3 else 1.4) * ppx)
    lat_w <- min(lat_w, 2 * ppx)
    if (tb) lat_h <- min(lat_h, 1.1 * ppy)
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
    if (!tb && !circle) {
        side_px <- geo$side * ppx
        lat_w <- max(70, min(lat_w, 2 * (side_px - man_w / 2 - 100)))
        gap_px <- side_px - man_w / 2 - lat_w / 2
        meas_cex <- 0.9 * max(0.7, min(1, gap_px / 66))
    }
    list(tb = tb, circle = circle, gx = gx, gy = gy, ppx = ppx, ppy = ppy, unit = unit,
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
        # rows of indicators above or below (steep arrows) and the circle:
        # near the box, where the arrows are spread out, but leaving the
        # arrowhead in sight
        # ES: filas de indicadores arriba o abajo y el círculo: cerca de la
        # caja, donde las flechas están separadas, sin tapar la punta
        # (a row is recognised by its indicators sharing one height, or one
        # x in the top-to-bottom tree)
        # ES: (una fila se reconoce porque sus indicadores comparten altura,
        # o x en el árbol de arriba abajo)
        own <- c(p$lhs[p$kind == "weight" & p$rhs == con], p$rhs[p$kind == "loading" & p$lhs == con])
        in_row <- length(own) > 1 && diff(range((if (tb) gx else gy)[pos_of[own]])) < 1e-9
        mid <- (t_ind + len - r_con) / 2 / len
        # (the arrowhead of a loading is at the box, that of a weight is not)
        # ES: (la punta de una carga está en la caja; la de un peso, no)
        room <- if (p$kind[k] == "loading") c(40, 52) else c(26, 38)
        if (uy > ux || in_row || geom$circle)
            mid <- min((t_ind + min(room[1] / uy, room[2] / ux)) / len, mid)
        lab_pos[k] <- if (p$kind[k] == "weight") mid else 1 - mid
    }
    .pl_sem_path_labels(state, p, geom, lab_pos)
}

# Position of the coefficients of the structural paths: of the points of the
# visible part of each arrow, the one nearest to the middle where the number
# lies on no other arrow, construct or number (paths that converge or cross
# would hide it).
# ES: Posición de los coeficientes de las rutas: de los puntos del tramo visible
# de cada flecha, el más cercano al centro donde el número no queda sobre otra
# flecha, constructo ni número.
.pl_sem_path_labels <- function(state, p, geom, lab_pos) {
    px <- stats::setNames(geom$gx * geom$ppx, state$vars$name)
    py <- stats::setNames(geom$gy * geom$ppy, state$vars$name)
    con <- state$vars$name[!state$vars$manifest]
    rx <- geom$lat_w / 2
    ry <- geom$lat_h / 2
    # half size of a coefficient, with some room / medio coeficiente, con margen
    hw <- 36
    hh <- 13
    t <- seq(0, 1, length.out = 200)
    line <- function(x1, y1, x2, y2) cbind(x1 + t * (x2 - x1), y1 + t * (y2 - y1))
    paths <- which(p$kind %in% c("path", "hoc"))
    lines <- lapply(paths, function(k) line(px[[p$lhs[k]]], py[[p$lhs[k]]], px[[p$rhs[k]]], py[[p$rhs[k]]]))
    mods <- if (is.null(state$mods)) data.frame() else state$mods
    arrows <- lapply(seq_len(nrow(mods)), function(j)
        line(px[[mods$mod[j]]], py[[mods$mod[j]]], (px[[mods$pred[j]]] + px[[mods$out[j]]]) / 2,
             (py[[mods$pred[j]]] + py[[mods$out[j]]]) / 2))
    # the number of a moderation goes at the middle of its arrow
    # ES: el número de una moderación va al medio de su flecha
    taken <- do.call(rbind, c(list(matrix(0, 0, 2)), lapply(arrows, function(a) a[120, , drop = FALSE])))
    for (i in seq_along(paths)) {
        own <- lines[[i]]
        inside <- function(end) ((own[, 1] - end[1]) / (rx + hw * 0.6))^2 + ((own[, 2] - end[2]) / (ry + hh))^2 < 1
        spots <- which(!inside(own[1, ]) & !inside(own[length(t), ]))
        if (!length(spots)) next
        others <- do.call(rbind, c(lines[-i], arrows))
        bad <- vapply(spots, function(s) {
            at <- own[s, ]
            on_line <- if (is.null(others)) 0 else sum(abs(others[, 1] - at[1]) < hw & abs(others[, 2] - at[2]) < hh)
            on_label <- sum(abs(taken[, 1] - at[1]) < 2 * hw & abs(taken[, 2] - at[2]) < 2 * hh)
            on_node <- sum(abs(px[con] - at[1]) < rx + hw & abs(py[con] - at[2]) < ry + hh &
                           !(con %in% c(p$lhs[paths[i]], p$rhs[paths[i]])))
            on_line + 100 * on_label + 100 * on_node
        }, 0)
        middle <- mean(range(spots))
        best <- spots[order(bad, abs(spots - middle))[1]]
        lab_pos[paths[i]] <- t[best]
        taken <- rbind(taken, own[best, ])
    }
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
                     circle = if (is.null(state$x_c)) list("circle2", 1) else list(cbind(state$x_c, state$y_c), 1),
                     spring = list("spring", 1))
    if (is.null(state$x)) layout[[1]] <- "tree2"
    by_est <- !identical(opts$edgeWidth, "uniform")
    edge_max <- max(1, abs(p$est), abs(as.numeric(state$mods$est)), na.rm = TRUE)
    geom <- .pl_sem_geometry(state, opts, width, height)
    unit <- geom$unit; lat_w <- geom$lat_w; lat_h <- geom$lat_h
    man_w <- geom$man_w; man_h <- geom$man_h; meas_cex <- geom$meas_cex
    lab_pos <- .pl_sem_label_positions(state, p, geom)
    # qgraph enlarges the coefficients with the image: past the size of an
    # average diagram they stay as they are
    # ES: qgraph agranda los coeficientes con la imagen: a partir del tamaño de
    # un diagrama medio se quedan como están
    edge_cex <- (if (is.null(opts$edgeLabelSize)) 0.6 else opts$edgeLabelSize) * min(1, 1500 / sqrt(width^2 + height^2))
    mods <- if (is.null(state$mods)) data.frame() else state$mods
    g <- semPlot::semPaths(m, what = if (by_est) "est" else "paths", whatLabels = "est", edgeLabels = labels,
                      layout = layout[[1]], rotation = layout[[2]], curve = 0,
                      sizeLat = lat_w / unit, sizeLat2 = lat_h / unit,
                      sizeMan = man_w / unit, sizeMan2 = man_h / unit,
                      nCharNodes = 0, label.cex = if (is.null(opts$nodeLabelSize)) 1 else opts$nodeLabelSize,
                      label.scale = FALSE,
                      edge.label.cex = edge_cex * ifelse(p$kind == "path", 1, meas_cex),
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
                            cex = edge_cex)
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
