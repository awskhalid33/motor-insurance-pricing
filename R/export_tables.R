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


# Export the training-only statistical investigations
export_experimental_tables <- function(
    selection,
    large_losses,
    output_dir
) {

    dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
    )

    tables <- list(
        selection_overall_numeric =
            selection$overall_numeric,
        selection_overall_categorical =
            selection$overall_categorical,
        selection_positive_numeric =
            selection$positive_numeric,
        selection_positive_categorical =
            selection$positive_categorical,
        selection_diagnostic_overall =
            selection$diagnostic_overall,
        selection_diagnostic_folds =
            selection$diagnostic_folds,
        large_loss_training =
            large_losses$full_training,
        large_loss_cross_validation =
            large_losses$fold_training
    )

    paths <- file.path(
        output_dir,
        paste0(names(tables), ".csv")
    )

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
