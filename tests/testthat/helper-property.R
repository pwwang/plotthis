# Shared deterministic generators for property tests.
# Pure helper definitions only; no side effects, no library() calls.

gen_palette_colors <- function(k) {
    base <- c(
        "#E41A1C", "#377EB8", "#4DAF4A", "#984EA3",
        "#FF7F00", "#A65628", "#F781BF", "#999999"
    )
    base[seq_len(k)]
}

gen_keep_case <- function(i) {
    cols <- c("c1", "c2", "c3", "c4")[seq_len(sample(1:4, 1))]
    val <- list(TRUE, FALSE, NA, "<NA>", "missing")[[sample(1:5, 1)]]
    list(cols = cols, val = val)
}

gen_color_scale_case <- function(i) {
    kind <- c("allna", "const", "normal", "outliers")[(i %% 4) + 1]
    v <- switch(
        kind,
        allna = rep(NA_real_, 12),
        const = rep(sample(c(-2, 0, 3, 7), 1), 12),
        normal = runif(12, -1, 1),
        outliers = c(runif(10, -1, 1), 100, -100)
    )
    if (kind == "normal") v[sample(12, 2)] <- NA_real_
    list(
        data = data.frame(v = v),
        lower_quantile = runif(1, 0, 0.25),
        upper_quantile = runif(1, 0.75, 1),
        lower_cutoff = if (kind == "outliers") -2 else NULL,
        upper_cutoff = if (kind == "outliers") 2 else NULL,
        bg_cutoff = NULL
    )
}

gen_fgsea_case <- function(i) {
    k <- sample(3:8, 1)
    pathways <- sprintf("PW_%02d", seq_len(k))
    pval <- runif(k, 1e-5, 0.2)
    padj <- pval
    padj[sample(k, sample(seq_len(k), 1))] <- NA_real_
    nes <- rnorm(k)
    nes[sample(k, sample(seq_len(k), 1))] <- NA_real_
    le <- lapply(seq_len(k), function(j) {
        sprintf("G%d_%d", seq_len(sample(1:4, 1)), j)
    })
    df <- data.frame(pathway = pathways, pval = pval, padj = padj, NES = nes)
    if (i %% 2 == 0) {
        le_in <- vapply(le, paste, character(1), collapse = ",")
        df$leadingEdge <- le_in
        expected_core <- vapply(strsplit(le_in, ","), paste, character(1), collapse = "/")
    } else {
        df$leadingEdge <- le
        expected_core <- vapply(le, paste, character(1), collapse = "/")
    }
    list(df = df, pathways = pathways, pval = pval, padj = padj, nes = nes,
         expected_core = expected_core)
}

gen_enrichr_case <- function(i) {
    k <- sample(2:5, 1)
    A <- sample(2:8, k, replace = TRUE)
    B <- A + sample(0:5, k, replace = TRUE)
    C <- max(B) + sample(1:5, 1)
    D <- B + C - A + sample(1:10, k, replace = TRUE)
    denom <- pmax((B - A) * (C - A), 1)
    odds <- A * (D - B - C + A) / denom
    genes <- vapply(seq_len(k), function(j) {
        paste(sprintf("G%d_%d", seq_len(A[j]), j), collapse = ";")
    }, character(1))
    df <- data.frame(
        Term = sprintf("Term_%d", seq_len(k)),
        Genes = genes,
        Overlap = paste(A, B, sep = "/"),
        Odds.Ratio = odds,
        P.value = runif(k, 1e-4, 0.05),
        Adjusted.P.value = runif(k, 1e-3, 0.1),
        stringsAsFactors = FALSE
    )
    list(df = df, A = A, B = B, C = C, D = D, genes = genes)
}

process_heatmap_data_default <- function(data, ...) {
    args <- list(
        data = data,
        in_form = "auto", values_by = NULL, name = NULL, split_by = NULL,
        split_by_sep = "_", rows_orderby = NULL, columns_orderby = NULL,
        rows_by = NULL, rows_by_sep = "_", rows_name = NULL,
        rows_split_by = NULL, rows_split_by_sep = "_", rows_split_name = NULL,
        columns_by = NULL, columns_by_sep = "_", columns_name = NULL,
        columns_split_by = NULL, columns_split_by_sep = "_",
        columns_split_name = NULL, pie_group_by = NULL,
        pie_group_by_sep = "_", pie_name = NULL, rows_data = NULL,
        columns_data = NULL, keep_na = FALSE, keep_empty = FALSE
    )
    args <- utils::modifyList(args, list(...))
    do.call(plotthis:::process_heatmap_data, args)
}
