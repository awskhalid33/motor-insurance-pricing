x <- targets::tar_read(m2_shap_report)
paths <- targets::tar_read(m2_shap_tables)
figure <- targets::tar_read(m2_shap_figure)
a <- x$checks
stopifnot(identical(a$Component, c("frequency", "severity")),
          all(a$Rows == c(468308, 18639)), all(a$PairRows == c(5000, 18639)),
          max(a$MaxMarginError, a$MaxRowError, a$MaxAsymmetry) <= 5e-5,
          length(paths) == 4L, all(file.exists(c(paths, figure))),
          all(file.info(c(paths, figure))$size > 0L),
          nrow(x$importance) == 18L, nrow(x$pairs) == 72L, nrow(x$folds) == 360L,
          sum(x$pairs$BothInM1) == 56L, all(x$pairs$MeanAbsInteraction >= 0),
          all(x$pairs$EmptyCells + x$pairs$OccupiedWithoutClaims <= x$pairs$Cells))
cat("\n1. Training coverage and numerical reconciliation\n\n")
print(a, row.names = FALSE, digits = 6)
cat("\n2. Mean absolute contributions on the log scale\n\n")
print(x$importance, row.names = FALSE, digits = 6)
for (k in a$Component) {
    z <- x$pairs[x$pairs$Component == k, ]
    cat("\nLeading training interactions for", k, "\n\n")
    print(head(z, 8), row.names = FALSE, digits = 5)
}
cat("\nFold ranks describe subsets of the same full training fit.")
cat("\nThe support columns use all eligible training policies and the initial rating bands.")
cat("\nDensity is absent from the grouped area M1 specification.")
cat("\nNo M3 interactions have been selected.\n\n")
print(c(paths, figure))
