# Invariants exercised by tests/testthat/test-invariants.R.
# Counterexample tests wrap the violated expectation in expect_failure() so
# the suite stays green while documenting the violation.

test_that("INV-1 check_columns force_factor mutates caller binding with stable level order", {
    local_edition(3)

    # Single column: caller's binding becomes a factor in first-appearance order.
    f <- function(data) {
        ret <- check_columns(data, "x", force_factor = TRUE)
        list(ret = ret, cls = class(data$x), lev = levels(data$x))
    }
    df <- data.frame(x = c("b", "a", "b"), stringsAsFactors = FALSE)
    res <- f(df)
    expect_equal(res$ret, "x")
    expect_identical(res$cls, "factor")
    expect_equal(res$lev, c("b", "a"))
    # The mutation happened in the caller's frame, not in the global binding.
    expect_identical(class(df$x), "character")

    # Existing factors keep their declared level order.
    g <- function(data) {
        check_columns(data, "x", force_factor = TRUE)
        levels(data$x)
    }
    dff <- data.frame(x = factor(c("b", "a"), levels = c("a", "b")))
    expect_equal(g(dff), c("a", "b"))

    # Multi-column concatenation: new column is written back to caller with
    # Cartesian-product levels (expand_grid order), restricted to observed
    # levels by droplevels().
    h <- function(data) {
        ret <- suppressMessages(check_columns(
            data, c("a", "b"),
            force_factor = TRUE, allow_multi = TRUE, concat_multi = TRUE
        ))
        list(ret = ret, lev = levels(data[[ret]]))
    }
    res2 <- h(data.frame(
        a = c("b", "a", "b", "a"), b = c("y", "x", "x", "y"),
        stringsAsFactors = FALSE
    ))
    expect_equal(res2$ret, "a_b")
    expect_equal(res2$lev, c("b_y", "b_x", "a_y", "a_x"))

    res3 <- h(data.frame(
        a = c("a", "b"), b = c("x", "y"),
        stringsAsFactors = FALSE
    ))
    expect_equal(res3$lev, c("a_x", "b_y"))
})

test_that("INV-2 norm_expansion returns length-4 mult/add vectors in ggplot order", {
    local_edition(3)

    # NULL -> defaults duplicated for both sides: c(mult_low, add_low, mult_high, add_high)
    e <- norm_expansion(NULL, "discrete", "continuous")
    expect_equal(e$x, c(0, 0.6, 0, 0.6))
    expect_equal(e$y, c(0.05, 0, 0.05, 0))

    # Unnamed CSS-like 4 values: top, right, bottom, left.
    e2 <- norm_expansion(c(1, 2, 3, 4), "continuous", "discrete")
    expect_equal(e2$x, c(4, 0, 2, 0))
    expect_equal(e2$y, c(0, 3, 0, 1))

    # Named x/y expand both sides of that axis.
    e3 <- norm_expansion(c(x = 0.1, y = 0.2), "continuous", "discrete")
    expect_equal(e3$x, c(0.1, 0, 0.1, 0))
    expect_equal(e3$y, c(0, 0.2, 0, 0.2))

    # Missing named sides fall back to the type defaults.
    e4 <- norm_expansion(c(top = 1, right = 2), "continuous", "continuous")
    expect_equal(e4$x, c(0.05, 0, 2, 0))
    expect_equal(e4$y, c(0.05, 0, 1, 0))

    expect_error(norm_expansion(c(x = 1, left = 2), "continuous", "discrete"), "Cannot have both")
    expect_error(norm_expansion(c(1, 2, 3, 4, 5), "continuous", "discrete"), "Invalid length")
})

test_that("INV-3 calculate_plot_dimensions respects min/max bounds on both axes", {
    local_edition(3)

    cases <- list(
        list(legend.position = "none"),
        list(n_x = 30, n_y = 30, legend.position = "right"),
        list(
            n_x = 1, aspect.ratio = NULL, legend.position = "top",
            legend.direction = "horizontal", legend_n = 8
        ),
        list(base_height = 20, aspect.ratio = 0.5, legend.position = "left"),
        list(flip = TRUE, n_x = 2, aspect.ratio = 2, legend.position = "right"),
        list(
            n_x = 2, n_y = 2, min_width = 2, max_width = 8,
            min_height = 2, max_height = 6
        )
    )
    for (args in cases) {
        d <- do.call(calculate_plot_dimensions, args)
        min_w <- if (is.null(args$min_width)) 3 else args$min_width
        max_w <- if (is.null(args$max_width)) 12 else args$max_width
        min_h <- if (is.null(args$min_height)) 3 else args$min_height
        max_h <- if (is.null(args$max_height)) 12 else args$max_height
        expect_gte(d$width, min_w)
        expect_lte(d$width, max_w)
        expect_gte(d$height, min_h)
        expect_lte(d$height, max_h)
    }
})

test_that("INV-4 combine_plots exposes combined data while freezing per-split layer data", {
    local_edition(3)

    df1 <- data.frame(x = 1:2, y = 1:2, sp = "A", stringsAsFactors = FALSE)
    df2 <- data.frame(x = 3:4, y = 3:4, sp = "B", stringsAsFactors = FALSE)
    p1 <- ggplot2::ggplot(df1, ggplot2::aes(x, y)) + ggplot2::geom_point()
    p2 <- ggplot2::ggplot(df2, ggplot2::aes(x, y)) + ggplot2::geom_point()
    attr(p1, "height") <- 4
    attr(p1, "width") <- 4
    attr(p2, "height") <- 4
    attr(p2, "width") <- 4

    cmb <- combine_plots(list(A = p1, B = p2), split_by = "sp", recalc_size = FALSE)
    expect_s3_class(cmb, "patchwork")

    # p$data carries every split's rows, tagged with the split column.
    expect_equal(nrow(cmb$data), 4L)
    expect_equal(as.character(cmb$data$sp), c("A", "A", "B", "B"))

    # Earlier subplot's waiver layer is left intact (resolves against its own data),
    # while the last subplot's waiver layer is frozen to its original data, not
    # to the 4-row combined data now stored on that subplot.
    expect_true(inherits(cmb[[1]]$layers[[1]]$data, "waiver"))
    expect_identical(cmb[[2]]$layers[[1]]$data, df2)
    expect_equal(nrow(cmb[[2]]$data), 4L)
})

test_that("INV-5 palette_this matched continuous preserves input length (counterexample)", {
    local_edition(3)

    # Non-degenerate continuous input preserves length.
    expect_length(palette_this(c(1, 2, 3), type = "continuous", matched = TRUE), 3)

    # Counterexample: a single repeated finite value returns length 1, not length(x).
    expect_failure(
        expect_length(palette_this(c(5, 5, 5), type = "continuous", matched = TRUE), 3)
    )
    # Counterexample: an all-NA numeric vector returns length 0, not length(x).
    expect_failure(
        expect_length(
            palette_this(c(NA_real_, NA_real_, NA_real_), type = "continuous", matched = TRUE),
            3
        )
    )
})

test_that("INV-6 check_palcolor maps named per-split palcolor entries to their splits (counterexample)", {
    local_edition(3)

    res <- check_palcolor(list(s1 = "red", s2 = "blue"), c("s1", "s2"))
    expect_equal(names(res), c("s1", "s2"))
    # Counterexample: each split slot receives the whole named list instead of
    # its own scalar colour string.
    expect_failure(expect_identical(res$s1, "red"))
    expect_failure(expect_identical(res$s2, "blue"))
})

test_that("INV-7 prepare_continuous_color_scale yields positive limits and clamped data", {
    local_edition(3)

    check <- function(vals, ...) {
        df <- data.frame(v = vals)
        r <- prepare_continuous_color_scale(df, "v", ...)
        expect_lt(r$limits[1], r$limits[2])
        expect_equal(r$limits, range(r$feat_colors_value))
        expect_false(any(diff(r$feat_colors_value) < 0))
        expect_equal(r$feat_colors_value[1], r$limits[1])
        expect_equal(r$feat_colors_value[100], r$limits[2])
        non_na <- r$data$v[!is.na(r$data$v)]
        expect_true(all(
            non_na >= r$limits[1] - 1e-12 & non_na <= r$limits[2] + 1e-12
        ))
        r
    }

    check(c(1, 2, 3))
    check(c(5, 5, 5))
    check(c(-5, -5))
    check(c(0, 0))
    check(c(1, NA, 100))
    check(c(NA_real_, NA_real_))
    check(c(-Inf, 1, Inf))

    r <- check(c(-10, 0, 5, 20), lower_cutoff = 0, upper_cutoff = 5)
    expect_equal(r$limits, c(0, 5))
    expect_equal(r$data$v, c(0, 0, 5, 5))

    r_bg <- prepare_continuous_color_scale(
        data.frame(v = c(1, 2, 3, 4, 100, -5)), "v", bg_cutoff = 2
    )
    expect_equal(is.na(r_bg$data$v), c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))
    expect_equal(r_bg$limits, range(r_bg$feat_colors_value))
})

test_that("INV-8 facet_plot recalc_size accounts for all rendered panels (counterexample)", {
    local_edition(3)

    df <- data.frame(x = 1:4, y = 1:4, g = c("A", "A", "B", "B"))

    # Control: when the first layer contains both facets, the 1x2 grid is
    # detected and width = 2*5 minus legend adjustment = 10 - 1*(10/2*0.2) = 9.
    p_full <- ggplot2::ggplot(df, ggplot2::aes(x, y)) + ggplot2::geom_point()
    attr(p_full, "height") <- 4
    attr(p_full, "width") <- 5
    fp_full <- facet_plot(
        p_full, facet_by = "g", facet_scales = "fixed",
        nrow = NULL, ncol = NULL, byrow = TRUE, recalc_size = TRUE
    )
    expect_equal(attr(fp_full, "width"), 9)

    # Counterexample: first layer has data for facet A only, second layer has
    # both facets. Two panels are rendered (verified by the built layout), but
    # recalc_size counts panels from data[[1]] only and keeps width 5.
    p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
        ggplot2::geom_point(data = df[df$g == "A", ]) +
        ggplot2::geom_point()
    attr(p, "height") <- 4
    attr(p, "width") <- 5
    fp <- facet_plot(
        p, facet_by = "g", facet_scales = "fixed",
        nrow = NULL, ncol = NULL, byrow = TRUE, recalc_size = TRUE
    )
    expect_equal(nrow(ggplot2::ggplot_build(fp)$layout$layout), 2)
    expect_failure(expect_equal(attr(fp, "width"), 9))
})
