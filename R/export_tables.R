# Export the reconciliation and sensitivity tables
export_reconciliation_tables <- function(
    summary,
    sensitivity,
    output_dir
) {

    dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
    )

    tables <- list(
        reconciliation_groups = summary$groups,
        reconciliation_portfolio = summary$portfolio,
        reconciliation_actuarial = summary$actuarial,
        reconciliation_sensitivity = sensitivity$portfolio,
        missing_loss_sensitivity = sensitivity$missing_losses
    )

    paths <- file.path(
        output_dir,
        paste0(names(tables), ".csv")
    )

    # Retain numerical precision for subsequent analysis
    for (i in seq_along(tables)) {

        write.csv(
            tables[[i]],
            file = paths[i],
            row.names = FALSE,
            na = "NA"
        )
    }

    stopifnot(all(file.exists(paths)))

    paths
}
