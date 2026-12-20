test_that("split_by_plots_drop_unused_factor_levels", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(12:18, 1)
        df <- data.frame(
            x = factor(sample(LETTERS[1:4], n, replace = TRUE)),
            y = runif(n),
            g = factor(
                sample(c("s1", "s2", "s3"), n, replace = TRUE),
                levels = c("s0", "s1", "s2", "s3", "s4")
            )
        )
        present <- unique(as.character(df$g))
        for (fn in list(BarPlot)) {
            plots <- suppressWarnings(fn(df, x = "x", y = "y", split_by = "g", combine = FALSE))
            expect_true(is.list(plots))
            expect_length(plots, length(present))
            expect_setequal(names(plots), present)
        }
    }
})

test_that("areaplot_completes_missing_x_group_combinations", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        xs <- paste0("X", 1:3)
        gs <- paste0("G", 1:2)
        grid <- expand.grid(x = xs, g = gs, stringsAsFactors = FALSE)
        keep <- seq_len(nrow(grid))
        repeat {
            drop <- sample(seq_len(nrow(grid)), sample(1:max(1, floor(nrow(grid) / 3)), 1))
            keep <- setdiff(seq_len(nrow(grid)), drop)
            gx <- grid$x[keep]
            gg <- grid$g[keep]
            if (all(xs %in% gx) && all(gs %in% gg)) break
        }
        df <- data.frame(
            x = factor(grid$x[keep], levels = xs),
            g = factor(grid$g[keep], levels = gs),
            y = runif(length(keep))
        )
        p <- AreaPlot(df, x = "x", y = "y", group_by = "g")
        expect_s3_class(p, "ggplot")
        d <- p$data
        expect_equal(nrow(d), length(xs) * length(gs))
        got <- unique(paste(as.character(d$x), as.character(d$g), sep = "|"))
        want <- unique(paste(rep(xs, times = length(gs)), rep(gs, each = length(xs)), sep = "|"))
        expect_setequal(got, want)
        present_keys <- paste(as.character(df$x), as.character(df$g), sep = "|")
        missing_rows <- d[!paste(as.character(d$x), as.character(d$g), sep = "|") %in% present_keys, ]
        if (nrow(missing_rows) > 0) expect_true(all(abs(missing_rows$y) < 1e-12))
    }
})

test_that("dimplot_order_places_na_last_for_high_and_low_top", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        df <- data.frame(
            V1 = rnorm(20),
            V2 = rnorm(20),
            g = sample(c(1:5, NA), 20, replace = TRUE)
        )
        ord <- sample(c("high-top", "low-top"), 1)
        p <- DimPlot(df, dims = c(1, 2), group_by = "g", order = ord)
        expect_s3_class(p, "ggplot")
        vals <- p$data$g
        na_pos <- which(is.na(vals))
        non <- vals[!is.na(vals)]
        if (length(na_pos) > 0) expect_true(all(na_pos > length(non)))
        if (ord == "high-top") {
            expect_false(is.unsorted(non))
        } else {
            expect_false(is.unsorted(rev(non)))
        }
    }
})

test_that("dimplot_highlight_indices_use_provided_rownames", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(12:20, 1)
        rn <- sprintf("cell_%03d", sample(seq_len(500), n))
        df <- data.frame(
            V1 = rnorm(n),
            V2 = rnorm(n),
            g = factor(sample(c("c1", "c2"), n, replace = TRUE))
        )
        rownames(df) <- rn
        idx <- sample(seq_len(n), sample(2:min(5, n), 1))
        p <- DimPlot(df, dims = c(1, 2), group_by = "g", highlight = idx)
        expect_s3_class(p, "ggplot")
        expected_rn <- rownames(df)[intersect(idx, seq_len(n))]
        found <- any(vapply(p$layers, function(l) {
            d <- l$data
            is.data.frame(d) && nrow(d) == length(expected_rn) &&
                setequal(rownames(d), expected_rn)
        }, logical(1)))
        expect_true(found)
    }
})

test_that("barplot_handles_multiple_x_columns_and_default_labels", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(8:14, 1)
        df <- data.frame(
            a = sample(c("A", "B"), n, replace = TRUE),
            b = sample(c("X", "Y"), n, replace = TRUE),
            val = runif(n)
        )
        p <- suppressWarnings(BarPlot(df, x = c("a", "b")))
        expect_s3_class(p, "ggplot")
        combos <- unique(paste(df$a, df$b, sep = "|"))
        expect_equal(nrow(p$data), length(combos))

        p2 <- suppressWarnings(BarPlot(df, x = "a", label = TRUE))
        expect_s3_class(p2, "ggplot")
        has_text <- any(vapply(p2$layers, function(l) {
            inherits(l$geom, "GeomText") || inherits(l$geom, "GeomTextRepel")
        }, logical(1)))
        expect_true(has_text)
    }
})

test_that("volcano_highlight_rows_follow_highlight_selection", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(10:18, 1)
        gene <- sprintf("gene_%02d_%d", seq_len(n), i)
        df <- data.frame(
            gene = gene,
            logFC = rnorm(n),
            pvalue = runif(n, 0.001, 0.5),
            stringsAsFactors = FALSE
        )
        df <- df[sample(n), , drop = FALSE]
        hl <- sample(gene, sample(2:min(6, n), 1))
        p <- VolcanoPlot(df, x = "logFC", y = "pvalue", label_by = "gene", highlight = hl)
        expect_s3_class(p, "ggplot")
        candidates <- Filter(function(l) {
            d <- l$data
            is.data.frame(d) && ".label" %in% names(d) &&
                identical(l$aes_params$colour, "red") &&
                nrow(d) <= length(hl) && all(as.character(d$.label) %in% gene)
        }, p$layers)
        expect_true(length(candidates) >= 1)
        selected <- unique(unlist(lapply(candidates, function(l) {
            as.character(l$data$.label)
        })))
        expect_equal(length(selected), length(hl))
        expect_true(all(selected %in% gene))
    }
})

test_that("volcano_cutoff_lines_use_linewidth_parameter", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(10:16, 1)
        df <- data.frame(logFC = rnorm(n), pvalue = runif(n, 0.001, 0.5))
        lw_x <- runif(1, 0.2, 2.5)
        lw_y <- runif(1, 0.2, 2.5)
        p <- VolcanoPlot(
            df, x = "logFC", y = "pvalue",
            x_cutoff = 0.2, y_cutoff = 0.05,
            x_cutoff_linewidth = lw_x, y_cutoff_linewidth = lw_y
        )
        vlines <- Filter(function(l) {
            inherits(l$geom, "GeomVline") || inherits(l$geom, "GeomHline")
        }, p$layers)
        expect_true(length(vlines) >= 2)
        lws <- unlist(lapply(vlines, function(l) {
            c(l$aes_params$linewidth, l$geom_params$linewidth)
        }))
        expect_true(any(abs(lws - lw_x) < 1e-9))
        expect_true(any(abs(lws - lw_y) < 1e-9))
        sizes <- unlist(lapply(vlines, function(l) {
            c(l$aes_params$size, l$geom_params$size)
        }))
        if (length(sizes) > 0) {
            expect_false(any(abs(sizes - lw_x) < 1e-9))
        }
    }
})

test_that("jitterplot_handles_group_by_without_dodge_aesthetic_error", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(10:18, 1)
        df <- data.frame(
            x = factor(sample(c("A", "B"), n, replace = TRUE)),
            y = rnorm(n),
            g = factor(sample(c("g1", "g2"), n, replace = TRUE))
        )
        p <- JitterPlot(df, x = "x", y = "y", group_by = "g")
        expect_s3_class(p, "ggplot")
        expect_true(is.numeric(attr(p, "height")))
    }
})

test_that("corplot_handles_zero_variance_columns", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- sample(10:16, 1)
        xv <- if (i %% 2 == 0) rep(2.5, n) else rnorm(n)
        yv <- if (i %% 3 == 0) rep(-1, n) else rnorm(n)
        df <- data.frame(xvar = xv, yvar = yv)
        p <- CorPlot(df, x = "xvar", y = "yvar")
        expect_s3_class(p, "ggplot")
        expect_true(is.numeric(attr(p, "height")))
    }
})

test_that("velocity_stream_scales_linewidth_not_size", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        n <- 24
        emb <- matrix(rnorm(n * 2), ncol = 2)
        vel <- matrix(rnorm(n * 2), ncol = 2)
        w <- sort(runif(2, 0.05, 1.2))
        p <- VelocityPlot(
            emb, vel, plot_type = "stream", streamline_width = w,
            density = 1, n_neighbors = min(6, n - 1),
            smooth = 0.5, min_mass = 0.01, cutoff_perc = 0
        )
        expect_s3_class(p, "ggplot")
        lw_scales <- Filter(function(s) "linewidth" %in% s$aesthetics, p$scales$scales)
        expect_length(lw_scales, 1L)
        expect_false(any(vapply(p$scales$scales, function(s) {
            "size" %in% s$aesthetics
        }, logical(1))))
        expect_equal(lw_scales[[1]]$palette(c(0, 1)), w)
    }
})

test_that("network_handles_multiple_split_by_columns", {
    set.seed(20261216)
    for (i in seq_len(10)) {
        nodes <- sprintf("n%02d", seq_len(3))
        from <- sample(nodes, 5, replace = TRUE)
        to <- sample(nodes, 5, replace = TRUE)
        keep <- from != to
        if (sum(keep) < 3) {
            from[1] <- "n01"
            to[1] <- "n02"
            keep <- from != to
        }
        links <- data.frame(from = from[keep], to = to[keep], stringsAsFactors = FALSE)
        links$s1 <- factor(sample(c("a", "b"), nrow(links), replace = TRUE))
        links$s2 <- factor(sample(c("x", "y"), nrow(links), replace = TRUE))
        present <- unique(paste(links$s1, links$s2, sep = "_"))
        plots <- suppressWarnings(suppressMessages(
            Network(links, split_by = c("s1", "s2"), combine = FALSE)
        ))
        expect_true(is.list(plots))
        expect_length(plots, length(present))
        expect_true(all(vapply(plots, function(p) inherits(p, "ggplot"), logical(1))))
    }
})
