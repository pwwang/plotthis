test_that("palette_this_preserves_named_custom_colors_and_reverses_values", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        k <- sample(2:6, 1)
        labs <- sample(sprintf("L%d", seq_len(k)))
        cols <- stats::setNames(gen_palette_colors(k), labs)
        fwd <- plotthis:::palette_this(labs, palette = "Paired", palcolor = cols)
        expect_equal(fwd[labs], cols[labs])
        expect_equal(names(fwd), labs)

        rev <- plotthis:::palette_this(
            labs, palette = "Paired", palcolor = cols, reverse = TRUE
        )
        expect_equal(names(rev), labs)
        expect_equal(unname(rev[labs]), rev(unname(cols[labs])))
    }
})

test_that("palette_this_handles_custom_na_color_and_all_na_input", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        k <- sample(2:5, 1)
        labs <- sprintf("L%d", seq_len(k))
        cols <- stats::setNames(gen_palette_colors(k), labs)
        x <- sample(c(labs, NA))
        custom_na <- sample(c("red", "blue", "black"), 1)

        res <- plotthis:::palette_this(
            x, palette = "Paired", palcolor = c(cols, stats::setNames(custom_na, "NA")),
            NA_keep = TRUE
        )
        expect_true("NA" %in% names(res))
        expect_equal(unname(res[["NA"]]), custom_na)
        expect_equal(res[labs], cols[labs])

        res2 <- plotthis:::palette_this(
            x, palette = "Paired", palcolor = cols,
            NA_keep = TRUE, NA_color = "grey80"
        )
        expect_equal(unname(res2[["NA"]]), "grey80")

        res3 <- plotthis:::palette_this(
            c(NA_real_, NA_real_), palette = "Spectral",
            type = "continuous",
            palcolor = stats::setNames(c("red", "blue"), c("red", "NA")),
            NA_keep = TRUE
        )
        expect_true(is.character(res3))
        expect_true(length(res3) >= 1)
    }
})

test_that("boxviolin_plot_handles_constant_group_comparisons", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(2:4, 1)
        df <- data.frame(
            x = factor(c(rep("A", n), rep("B", n)), levels = c("A", "B")),
            y = c(rep(2, n), rep(3, n))
        )
        p <- suppressWarnings(BoxPlot(df, x = "x", y = "y", comparisons = list(c("A", "B"))))
        expect_s3_class(p, "ggplot")
        expect_true(is.numeric(attr(p, "height")))
        expect_true(is.numeric(attr(p, "width")))
    }
})

test_that("gsea_summary_plot_handles_all_insignificant_terms", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        k <- 2L
        gene_names <- sprintf("G%02d", seq_len(8))
        gene_ranks <- stats::setNames(rnorm(8), gene_names)
        pathways <- sprintf("PW%d", seq_len(k))
        le <- lapply(pathways, function(nm) sample(gene_names, sample(2:4, 1)))
        gene_sets <- stats::setNames(le, pathways)
        df <- data.frame(
            pathway = pathways,
            pval = runif(k, 0.2, 0.8),
            padj = runif(k, 0.2, 0.8),
            NES = runif(k, -1.5, 1.5)
        )
        df$leadingEdge <- le
        p <- GSEASummaryPlot(
            df, in_form = "fgsea",
            gene_ranks = gene_ranks, gene_sets = gene_sets,
            top_term = k
        )
        expect_s3_class(p, "ggplot")
        expect_true(is.numeric(attr(p, "height")) && attr(p, "height") > 0)
        expect_true(is.numeric(attr(p, "width")) && attr(p, "width") > 0)
    }
})

test_that("roccurve_cutoffs_computed_for_non_binary_truth_labels", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(8:12, 1)
        truth <- factor(
            sample(c("ctrl", "case"), n, replace = TRUE),
            levels = c("ctrl", "case")
        )
        if (length(unique(truth)) < 2) truth[1] <- "ctrl"
        score <- runif(n, 1, 10)
        cutoffs <- sort(runif(sample(1:3, 1), min(score) + 0.2, max(score) - 0.2))
        cutoffs <- unique(cutoffs)
        df <- data.frame(truth = truth, score = score)
        p <- ROCCurve(
            df, truth_by = "truth", score_by = "score", pos_label = "case",
            cutoffs_at = cutoffs,
            cutoffs_labels = sprintf("cut%d", seq_along(cutoffs))
        )
        expect_s3_class(p, "ggplot")
        cd <- attr(p, "cutoffs")
        expect_true(is.data.frame(cd))
        expect_equal(nrow(cd), length(cutoffs))
        expect_true(all(cutoffs %in% cd$cutoff))
        expect_true(all(is.finite(cd$x)))
        expect_true(all(is.finite(cd$y)))
        expect_true(all(cd$x >= 0 & cd$x <= 1))
        expect_true(all(cd$y >= 0 & cd$y <= 1))
    }
})

test_that("venn_diagram_formats_prepare_to_venn_plot_data", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        ids <- sprintf("item%02d", seq_len(10))
        lst <- list(
            A = sample(ids, sample(3:6, 1)),
            B = sample(ids, sample(3:6, 1)),
            C = sample(ids, sample(2:5, 1))
        )
        long <- data.frame(
            id = unlist(lst, use.names = FALSE),
            group = rep(names(lst), lengths(lst)),
            stringsAsFactors = FALSE
        )
        p1 <- plotthis:::prepare_venn_data(lst, in_form = "list")
        expect_s3_class(p1, "VennPlotData")
        p2 <- plotthis:::prepare_venn_data(
            long, in_form = "long", id_by = "id", group_by = "group"
        )
        expect_s3_class(p2, "VennPlotData")
    }
})
