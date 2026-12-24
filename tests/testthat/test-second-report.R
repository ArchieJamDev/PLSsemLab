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

# Readings that a report of the bank data showed to be too strong (1.3.1):
# performance almost equal to the mean, MICOM with few permutations, a
# difference found by one test only, code cut by the PDF export.
# ES: Lecturas demasiado tajantes vistas en un informe con los datos del banco.

interpTxt <- function(section = "interp") {
    cls <- get("plssemClass", envir = asNamespace("PLSsemLab"))
    a <- cls$new(options = get("plssemOptions", envir = asNamespace("PLSsemLab"))$new(), data = data.frame())
    list(a = a, txt = function(k, key) PLSsemLab:::.pl_text(PLSsemLab:::.pl_lang(a$options), if (missing(key)) section else k,
                                                       if (missing(key)) k else key))
}

test_that("wrapped code parses to the same expressions and fits the page", {
    code <- c("# a comment with a # sign and \"quotes\" that goes on and on, much further than the width that the page of a PDF leaves for it",
              paste0("x <- c(", paste(sprintf("\"a, %d # (b)\"", 1:30), collapse = ", "), ")  # why, at the end"),
              "m <- \"", paste(rep("A ~ B + C, D", 12), collapse = " + "), "\"",
              "f <- function(o) { y <- lapply(seq_len(10), function(k) sum(o$first$second$third[[k]]$fourth) + sum(o$first$second$fifth)); do.call(rbind, y) }",
              "s <- 'it \\' s, a, \"string\" with quotes, that is quite long' ; z <- 1 - 2 + sum(c(1111111, 2222222, 3333333, 4444444, 5555555))")
    w <- PLSsemLab:::.pl_wrap_code(code)
    bare <- function(x) lapply(as.list(parse(text = x, keep.source = FALSE)), deparse)
    expect_identical(bare(w), bare(code))
    inside <- which(w == "m <- \"") + 1
    expect_true(all(nchar(w[-inside]) <= 100))
    short <- c("x <- 1  # one", "y <- 2")
    expect_identical(PLSsemLab:::.pl_wrap_code(short), short)
})

test_that("the equivalent code of a full report fits the page", {
    a <- runPlssem(corpRepData(), simpleModel(), bootstrap = TRUE, bootReps = 100, ipma = TRUE, showRepro = TRUE)
    lines <- strsplit(reproCode(a), "\n", fixed = TRUE)[[1]]
    expect_lte(max(nchar(lines)), 100)
    expect_error(parse(text = lines), NA)
    # with the bootstrap the finding counts the upper bounds, as the table
    # ES: con bootstrap el hallazgo cuenta los límites superiores
    expect_match(a$results$keySummary$content, "bootstrap upper bound of HTMT below 0.85", fixed = TRUE)
    # what already ran is not recommended; what did not, is
    # ES: no se recomienda lo ya ejecutado
    expect_match(a$results$interpretation$content, "run PLSpredict and CVPAT", fixed = TRUE)
    # references of methods that were not chosen are left out
    # ES: sin referencias de métodos no elegidos
    expect_false("hwang_2004" %in% a$results$measurementSection$measurement$getRefs())
    expect_true("hair_2019" %in% a$results$measurementSection$measurement$getRefs())
    expect_false("chalmers_2018" %in% a$results$measurementSection$reliability$getRefs())
})

test_that("a performance almost equal to the mean is no priority", {
    d <- corpRepData()
    m <- PLSsemLab:::.pl_ipma
    fit <- structure(list(Estimates = list(Weight_estimates = matrix(1))), class = "x")
    testthat::local_mocked_bindings(doIPMA = function(...) list(Construct = list(
        Importance = matrix(c(0.5, 0.6, 0.1, 0.2), 1, dimnames = list("Y", c("A", "B", "C", "D"))),
        Performance = c(A = 71.7, B = 68, C = 72.4, D = 75.5))), .package = "cSEM")
    r <- m(fit, data.frame(from = c("A", "B", "C", "D"), to = "Y"), c(A = "A", B = "B", C = "C", D = "D", Y = "Y"), c(0, 100))
    expect_equal(r$table$quadrant, c("q_even_high", "q_priority", "q_even_low", "q_overkill"))
    x <- interpTxt()
    out <- paste(x$a$.__enclos_env__$private$.ipmaLines(x$txt, list(table = r$table, boot = TRUE)), collapse = " ")
    expect_match(out, "improve first B, above-average", fixed = TRUE)
    expect_match(out, "the performance of A, C is within 1 point", fixed = TRUE)
})

test_that("a borderline permutation p is reported as undecided", {
    expect_equal(PLSsemLab:::.pl_perm_unsure(c(0.03, 0.095, 0.03, 0.27, 0, NA), c(100, 1000, 1000, 100, 100, 100)),
                 c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("a difference found by one test only is not stated as a difference", {
    x <- interpTxt()
    mga <- function(decision) list(group = "g", labels = c("F", "M"), n = c(300, 300), why_micom = "", adjust = "holm",
        mgd = data.frame(comparison = "F vs. M", decision = decision, label = "A \u2192 B", est1 = 0.2, est2 = 0.4, l1 = "F", l2 = "M"))
    lines <- function(d) paste(x$a$.__enclos_env__$private$.mgaLines(x$txt, mga(d)), collapse = " ")
    expect_match(lines("mgd_hens_only"), "only one of the two tests finds a difference", fixed = TRUE)
    expect_false(grepl("differs between the groups", lines("mgd_hens_only"), fixed = TRUE))
    expect_match(lines("mgd_both"), "differs between the groups", fixed = TRUE)
})
