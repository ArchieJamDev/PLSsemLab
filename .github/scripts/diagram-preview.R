# Renders the path diagram of the model of the bank data (higher-order
# construct plus an interaction) as PNG files, with and without the color of
# the significant paths, and prints what the results say about visibility.
# Used by the diagram-preview workflow to look at the real drawing.
# ES: Dibuja el diagrama del modelo del banco (constructo de orden superior e
# interacción) en PNG, con y sin color, e imprime la visibilidad de las tablas.
suppressMessages(library(PLSsemLab))
ns <- asNamespace("PLSsemLab")
d <- utils::read.csv("data/plssemlab_bank.csv")
block <- function(label, vars) list(label = label, vars = vars)
cls <- get("plssemClass", envir = ns); opts <- get("plssemOptions", envir = ns)
mk <- function(...) {
    o <- opts$new(
        reflective = list(block("Loy", paste0("loy_", 1:3)), block("Trust", paste0("trust_", 1:4)),
                          block("Perf", paste0("perf_", 1:5)), block("Like", paste0("like_", 1:2))),
        formative = list(block("Qual", paste0("qual_", c(1, 2, 4, 5, 6, 7))), block("Comp", paste0("comp_", 1:3))),
        reflectiveHoc = list(list(label = "Superior", components = list("Trust", "Perf"))),
        structural = list(list("Superior", "Qual", "Comp"), list(), list(), list(),
                          list("Comp", "Like", c("Comp", "Like")), list(), list()),
        bootstrap = TRUE, bootReps = 100, pathDiagram = TRUE, ipma = TRUE, ncaRun = TRUE, predictRun = TRUE,
        fitTest = TRUE, ...)
    a <- cls$new(options = o, data = d)
    a$init(); a$run(); a
}
a <- mk()
for (s in list(c("ipmaSection", "ipmaTable"), c("ipmaSection", "ipmaGuide"), c("ncaSection", "ncaTable"),
               c("predictSection", "predict"), c("fitSection", "fit")))
    cat(s[2], "visible:", a$results$get(s[1])$get(s[2])$visible, "\n")
arr <- a$results$ipmaSection$ipmaPlots
cat("ipma plots:", length(arr$items), "visible array:", arr$visible,
    "items visible:", paste(vapply(arr$items, function(i) i$visible, TRUE), collapse = ","), "\n")
img <- a$results$plotsSection$pathDiagram
cat("size:", img$width, img$height, "\n")
g <- get(".pl_sem_geometry", envir = ns)(a$results$plotsSection$pathDiagram$state, a$options, img$width, img$height)
cat("geometry: ppx", round(g$ppx, 1), "man_w", round(g$man_w), "lat_w", round(g$lat_w), "gap px", round(3.3 * g$ppx - g$man_w / 2 - g$lat_w / 2), "\n")
theme <- list(color = c("#333333", "#6B9DE8"), fill = c("#FFFFFF", "#E6E6E6"))
for (on in c(FALSE, TRUE)) {
    b <- mk(sigColorOn = on, sigColor = "#d95f02")
    f <- sprintf("diagram_color_%s.png", if (on) "on" else "off")
    grDevices::png(f, img$width, img$height)
    r <- tryCatch(get(".pl_plot_sem", envir = ns)(b$results$plotsSection$pathDiagram$state, b$options, theme,
                                                  width = img$width, height = img$height),
                  error = function(e) conditionMessage(e))
    grDevices::dev.off()
    cat(f, ":", format(r), "\n")
    if (requireNamespace("png", quietly = TRUE)) {
        m <- png::readPNG(f)
        orange <- sum(abs(m[, , 1] - 0xd9 / 255) < 0.06 & abs(m[, , 2] - 0x5f / 255) < 0.06 & abs(m[, , 3] - 0x02 / 255) < 0.06)
        cat("orange pixels:", orange, "\n")
    }
}
