# New bugs found while writing property tests

## VolcanoPlot highlight selection uses `match()` in the wrong direction

Minimal reproducer:

```r
set.seed(1)
df <- data.frame(gene = paste0("g", 1:20), logFC = rnorm(20), pvalue = runif(20, .001, .5))
p <- plotthis::VolcanoPlot(df, x = "logFC", y = "pvalue", label_by = "gene",
                           highlight = c("g20", "g2"))
# Highlight layer data rows:
# intended: labels g20 and g2; actual: rows indexed by match(df$.label, highlight),
# i.e. row positions 1 and 2 (labels g2 and g1), not the rows for g20 and g2.
```

`VolcanoPlotAtomic()` builds the highlight layers with
`data[match(data$.label, highlight, nomatch = 0), ]`. `match()` is evaluated in the
reverse direction (`data$.label` against `highlight`), so its result is the position of
each label inside `highlight`, which is then used as a **row index into `data`** rather
than selecting the matching rows. The intended form is
`data[match(highlight, data$.label, nomatch = 0), ]` (or a `data$.label %in% highlight`
filter). As written, character highlights select the first `length(highlight)` rows of
the data instead of the named rows, and numeric index highlights select no rows.


## VolcanoPlot fails when the x/y data columns are literally named `x` and `y`

Minimal reproducer:

```r
set.seed(1)
df <- data.frame(x = rnorm(20), y = runif(20, 0.001, 0.5))
plotthis::VolcanoPlot(df, x = "x", y = "y", nlabel = 3)
```

Expected: a `ggplot` object is returned (with labels computed from distance to origin).

Actual: error in `dplyr::group_by(data[[x]])` / `group_by(sign(data[[x]]))`
(`invalid negative subscript in get1index <real>` or `recursive indexing failed at level 2`).
Inside `VolcanoPlotAtomic()`'s dplyr data mask, `x` resolves to the data column named `x`
(the numeric vector) rather than the string argument `x`, so `data[[x]]` receives a numeric
vector and fails. Using non-shadowing column names such as `logFC`/`pvalue` avoids the bug.
