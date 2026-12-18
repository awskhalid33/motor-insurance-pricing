# Retain the aggregate actuarial model results
export_actuarial_results <- function(
    selection,
    summary,
    components,
    calibration,
    influence,
    output_dir
) {

    tables <- list(
        actuarial_candidate_comparison =
            selection$comparison,

        actuarial_candidate_folds =
            selection$folds,

        actuarial_selected_specification =
            selection$preferred,

        actuarial_training_metrics =
            summary$metrics,

        actuarial_coefficients =
            summary$coefficients,

        actuarial_component_analysis =
            components,

        actuarial_cv_calibration =
            calibration,

        actuarial_cv_influence =
            influence
    )

    dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
    )

    paths <- file.path(
        output_dir,
        paste0(names(tables), ".csv")
    )

    for (i in seq_along(tables)) {

        write.csv(
            tables[[i]],
            paths[i],
            row.names = FALSE
        )
    }

    stopifnot(all(file.exists(paths)))

    paths
}
