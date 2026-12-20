test_that("keep_na_and_keep_empty_normalize_to_named_lists", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        cs <- gen_keep_case(i)
        cols <- cs$cols
        dup_cols <- c(cols, sample(cols, 1))
        val <- cs$val
        expected_val <- if (isTRUE(val) || (is.logical(val) && length(val) == 1 && is.na(val))) {
            NA
        } else {
            val
        }
        res_na <- plotthis:::check_keep_na(val, dup_cols)
        expect_true(is.list(res_na))
        expect_equal(names(res_na), unique(dup_cols))
        expect_true(all(vapply(res_na, function(z) {
            identical(as.vector(z), as.vector(expected_val))
        }, logical(1))))

        res_empty <- plotthis:::check_keep_empty("levels", dup_cols)
        expect_true(is.list(res_empty))
        expect_equal(names(res_empty), unique(dup_cols))
        expect_true(all(vapply(res_empty, function(z) identical(z, "level"), logical(1))))

        choices <- list(TRUE, FALSE, "level")
        picked <- choices[sample(1:3, length(cols), replace = TRUE)]
        named <- stats::setNames(picked, cols)
        res_named <- plotthis:::check_keep_empty(named, c(cols, "extra"))
        expect_true(all(c(cols, "extra") %in% names(res_named)))
        expect_true(all(vapply(res_named[cols], function(z) {
            z %in% c(TRUE, FALSE, "level")
        }, logical(1))))
    }

    data <- data.frame(
        col1 = factor(c("A", "B", NA, "A", "C", NA)),
        col2 = c(1, 2, NA, 4, 5, NA)
    )
    res <- plotthis:::process_keep_na_empty(data, list(col1 = "<NA>", col2 = "missing"))
    expect_false(anyNA(as.character(res$col1)))
    expect_true("<NA>" %in% as.character(res$col1))
    expect_true("missing" %in% res$col2)

    res2 <- plotthis:::process_keep_na_empty(data, list(col1 = FALSE, col2 = FALSE))
    expect_equal(nrow(res2), sum(stats::complete.cases(data)))

    fac <- data.frame(
        f = factor(c("A", "B", "A"), levels = c("A", "B", "C", "D")),
        g = factor(c("X", "X", "X"), levels = c("X", "Y"))
    )
    res3 <- plotthis:::process_keep_na_empty(fac, keep_empty = list(f = FALSE, g = FALSE))
    expect_equal(levels(res3$f), c("A", "B"))
    expect_equal(levels(res3$g), "X")
})

test_that("continuous_color_scale_has_finite_monotone_limits", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        cs <- gen_color_scale_case(i)
        res <- plotthis:::prepare_continuous_color_scale(
            cs$data, "v",
            lower_quantile = cs$lower_quantile,
            upper_quantile = cs$upper_quantile,
            lower_cutoff = cs$lower_cutoff,
            upper_cutoff = cs$upper_cutoff,
            bg_cutoff = cs$bg_cutoff
        )
        fcv <- res$feat_colors_value
        expect_length(fcv, 100)
        expect_true(all(is.finite(fcv)))
        expect_true(all(diff(fcv) >= -1e-12))
        expect_equal(res$limits, range(fcv))
        vals <- res$data$v[!is.na(res$data$v)]
        if (length(vals) > 0) {
            expect_true(all(vals >= min(fcv) - 1e-9))
            expect_true(all(vals <= max(fcv) + 1e-9))
        }
    }

    for (i in seq_len(10)) {
        bg <- runif(1, -0.2, 0.2)
        v <- runif(20, -1, 1)
        res <- plotthis:::prepare_continuous_color_scale(
            data.frame(v = v), "v", bg_cutoff = bg
        )
        expect_true(all(is.na(res$data$v[v <= bg])))
        expect_false(anyNA(res$data$v[v > bg]))
        vals <- res$data$v[!is.na(res$data$v)]
        expect_true(all(vals >= min(res$limits) - 1e-9))
        expect_true(all(vals <= max(res$limits) + 1e-9))
    }
})

test_that("prepare_fgsea_result_normalizes_columns_and_na_values", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        cs <- gen_fgsea_case(i)
        res <- plotthis:::prepare_fgsea_result(cs$df)
        expect_equal(res$ID, cs$pathways)
        expect_equal(res$Description, cs$pathways)
        expect_equal(res$pvalue, cs$pval)
        expect_equal(res$p.adjust, ifelse(is.na(cs$padj), 1, cs$padj))
        expect_equal(res$NES, ifelse(is.na(cs$nes), 0, cs$nes))
        expect_equal(res$core_enrichment, cs$expected_core)
        expect_false(any(c("pathway", "pval", "padj", "leadingEdge") %in% names(res)))
    }
})

test_that("prepare_enrichr_result_preserves_ratios_and_counts", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        cs <- gen_enrichr_case(i)
        res <- plotthis:::prepare_enrichr_result(cs$df, n_input = cs$C)
        expect_equal(res$Count, cs$A)
        expect_equal(res$GeneRatio, paste(cs$A, cs$C, sep = "/"))
        expect_equal(res$BgRatio, paste(cs$B, round(cs$D), sep = "/"))
        expect_equal(res$geneID, gsub(";", "/", cs$genes, fixed = TRUE))
        expect_equal(res$pvalue, cs$df$P.value)
        expect_equal(res$p.adjust, cs$df$Adjusted.P.value)
        expect_equal(res$Description, cs$df$Term)
        expect_false(any(c("Term", "Genes", "Overlap", "Odds.Ratio",
            "P.value", "Adjusted.P.value") %in% names(res)))
    }
})

test_that("gsea_running_score_is_finite_even_with_zero_ranks", {
    set.seed(20261216)
    for (i in seq_len(20)) {
        N <- sample(15:40, 1)
        ranks <- if (i %% 3 == 0) rep(0, N) else {
            r <- rnorm(N)
            if (i %% 3 == 1) r[sample(N, 2)] <- 0
            r
        }
        names(ranks) <- sprintf("g%03d", seq_len(N))
        genes <- sample(names(ranks), min(sample(2:8, 1), N - 1))
        exponent <- sample(1:2, 1)
        res <- plotthis:::gsea_running_score(
            genes, ranks, exponent = exponent, hits_only = TRUE
        )
        expect_true(is.numeric(res))
        expect_length(res, length(genes))
        expect_false(any(!is.finite(res)))
        expect_equal(names(res), genes)
    }
})

test_that("facet_plot_supports_two_facet_variables", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        df <- data.frame(
            x = rnorm(18),
            y = rnorm(18),
            a = sample(letters[1:3], 18, replace = TRUE),
            b = sample(LETTERS[1:2], 18, replace = TRUE)
        )
        base <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
            ggplot2::geom_point()
        pf <- plotthis:::facet_plot(
            base,
            facet_by = c("a", "b"),
            facet_scales = "fixed",
            nrow = NULL, ncol = NULL, byrow = TRUE
        )
        expect_s3_class(pf, "ggplot")
        expect_s3_class(pf$facet, "FacetGrid")

        pw <- plotthis:::facet_plot(
            base,
            facet_by = "a",
            facet_scales = "free",
            nrow = NULL, ncol = NULL, byrow = TRUE
        )
        expect_s3_class(pw$facet, "FacetWrap")
    }
})

test_that("combine_plots_preserves_split_by_combined_data", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        k <- sample(2:4, 1)
        nms <- sprintf("split_%d", seq_len(k))
        plots <- lapply(seq_len(k), function(j) {
            d <- data.frame(
                x = seq_len(3 + j),
                y = rnorm(3 + j),
                extra = sprintf("e%d_%d", j, seq_len(3 + j))
            )
            p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y)) +
                ggplot2::geom_point() +
                ggplot2::geom_text(
                    data = data.frame(x = 1, y = 0, note = "explicit"),
                    ggplot2::aes(x = x, y = y, label = note)
                )
            attr(p, "height") <- 1 + j
            attr(p, "width") <- 2 + j
            p
        })
        names(plots) <- nms
        p <- plotthis:::combine_plots(plots, split_by = "grp", recalc_size = FALSE)
        expect_true(inherits(p, "patchwork") || inherits(p, "gg"))
        cd <- p$data
        expect_true(is.data.frame(cd))
        expect_setequal(unique(as.character(cd$grp)), nms)
        expect_equal(nrow(cd), sum(vapply(plots, function(z) nrow(z$data), integer(1))))
        expect_true(all(c("x", "y", "extra", "grp") %in% names(cd)))

        single <- plotthis:::combine_plots(plots[1], recalc_size = FALSE)
        expect_identical(single, plots[[1]])
    }
})

test_that("combine_plots_dimensions_scale_by_grid_layout", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        nr <- sample(1:3, 1)
        nc <- sample(1:3, 1)
        k <- nr * nc
        plots <- lapply(seq_len(k), function(j) {
            p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
                ggplot2::geom_point()
            attr(p, "height") <- runif(1, 2, 6)
            attr(p, "width") <- runif(1, 2, 6)
            p
        })
        p <- plotthis:::combine_plots(plots, nrow = nr, ncol = nc)
        expect_equal(attr(p, "height"), nr * max(vapply(plots, function(z) attr(z, "height"), numeric(1))))
        expect_equal(attr(p, "width"), nc * max(vapply(plots, function(z) attr(z, "width"), numeric(1))))
    }
})

test_that("heatmap_data_processing_validates_and_preserves_structure", {
    set.seed(20261216)
    empty <- data.frame(row = character(0), col = character(0), val = numeric(0))
    expect_error(
        process_heatmap_data_default(
            empty, in_form = "long", values_by = "val",
            rows_by = "row", columns_by = "col"
        ),
        "no data is presented"
    )
    for (i in seq_len(10)) {
        n <- sample(8:16, 1)
        df <- data.frame(
            row = sample(c("r1", "r2", "r3"), n, replace = TRUE),
            col = sample(c("c1", "c2"), n, replace = TRUE),
            val = runif(n)
        )
        expect_error(
            process_heatmap_data_default(
                df, in_form = "long", values_by = "val",
                rows_by = "row", columns_by = "row"
            ),
            "can not be the same"
        )
        res <- process_heatmap_data_default(
            df, in_form = "long", values_by = "val",
            rows_by = "row", columns_by = "col"
        )
        expect_true(is.list(res))
        expect_true(all(c("data", "values_by", "rows_by", "columns_by") %in% names(res)))
        expect_length(res$data, 1L)
        expect_true(is.data.frame(res$data[[1]]))
        expect_true(all(c("val", "row", "col") %in% names(res$data[[1]])))
    }
})
