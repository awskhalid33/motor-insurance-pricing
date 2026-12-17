library(targets)

source("R/config.R")
source("R/data_acquisition.R")
source("R/data_import.R")
source("R/data_audit.R")
source("R/data_reconciliation.R")
source("R/reconciliation_sensitivity.R")
source("R/export_tables.R")
source("R/data_partition.R")
source("R/split_manifest.R")
source("R/model_population.R")
source("R/selection_bias.R")
source("R/large_losses.R")
source("R/model_evaluation.R")
source("R/risk_cost.R")
source("R/reference_tariff.R")
source("R/reference_validation.R")
source("R/training_exploration.R")
source("R/reference_reporting.R")
list(

    # Read the modelling assumptions
    tar_target(
        config_file,
        "config.yml",
        format = "file"
    ),

    tar_target(
        config,
        read_config(config_file)
    ),

    # Read the original dataset specifications
    tar_target(
        manifest_file,
        "data_manifest.yml",
        format = "file"
    ),

    tar_target(
        data_manifest,
        read_data_manifest(manifest_file)
    ),

    # Record the original data files
    tar_target(
        frequency_file,
        data_manifest$datasets$frequency$path,
        format = "file"
    ),

    tar_target(
        severity_file,
        data_manifest$datasets$severity$path,
        format = "file"
    ),

    # Import and verify the original datasets
    tar_target(
        frequency,
        read_motor_arff(
            frequency_file,
            data_manifest$datasets$frequency
        )
    ),

    tar_target(
        severity,
        read_motor_arff(
            severity_file,
            data_manifest$datasets$severity
        )
    ),

    # Examine the original data before reconciliation
    tar_target(
        raw_audit,
        audit_motor_data(frequency, severity)
    ),

    # Reconcile the frequency and severity datasets
    tar_target(
        reconciliation,
        reconcile_motor_data(frequency, severity)
    ),


    # Summarise the reconciled insurance portfolio
    tar_target(
        reconciliation_summary,
        summarise_reconciliation(reconciliation)
    ),

    # Investigate alternative reconciliation assumptions
    tar_target(
        reconciliation_sensitivity,
        analyse_reconciliation_sensitivity(
            reconciliation
        )
    ),

    # Export the reconciliation and sensitivity results
    tar_target(
        reconciliation_tables,
        export_reconciliation_tables(
            reconciliation_summary,
            reconciliation_sensitivity,
            config$paths$tables
        ),
        format = "file"
    ),

    # Record the frozen split manifest
    tar_target(
        split_manifest_file,
        "split_manifest.yml",
        format = "file"
    ),

    # Generate and verify the original policy assignments
    tar_target(
        policy_split,
        {
            assignments <- create_policy_split(
                policy_ids = frequency$IDpol,
                proportions = config$split,
                folds = config$cross_validation$folds,
                seed = config$project$seed
            )

            frozen <- yaml::read_yaml(
                split_manifest_file,
                eval.expr = FALSE
            )

            verify_split_manifest(
                assignments,
                config,
                data_manifest,
                frozen
            )

            assignments
        }
    ),

    # Export the verified policy assignments
    tar_target(
        policy_split_file,
        write_policy_split(
            policy_split,
            config$paths$processed_data
        ),
        format = "file"
    ),

    # Construct the training population
    tar_target(
        training_data,
        select_model_partition(
            reconciliation,
            policy_split,
            partition = "train"
        )
    ),

    # Investigate the effect of the reconciliation exclusions
    tar_target(
        selection_bias,
        analyse_selection_bias(training_data)
    ),

    # Estimate the training-only large-loss treatments
    tar_target(
        large_loss_analysis,
        analyse_large_losses(
            training_data,
            c(
                config$large_losses$primary_quantile,
                config$large_losses$sensitivity_quantiles
            )
        )
    ),

    # Export the training-only investigations
    tar_target(
        experimental_tables,
        export_experimental_tables(
            selection_bias,
            large_loss_analysis,
            config$paths$tables
        ),
        format = "file"
    ),

    # Investigate training experience by risk characteristic
    tar_target(
        training_rating_factors,
        analyse_training_rating_factors(
            training_data,
            config,
            large_loss_analysis
        )
    ),

    tar_target(
        training_rating_tables,
        export_training_rating_factors(
            training_rating_factors,
            config$paths$tables
        ),
        format = "file"
    ),

    tar_target(
        training_rating_figures,
        export_training_rating_figures(
            training_rating_factors,
            config$paths$figures
        ),
        format = "file"
    ),

    # Fit the constructed reference tariff
    tar_target(
        reference_tariff,
        {
            primary <- large_loss_analysis$full_training[
                large_loss_analysis$full_training$Probability ==
                    config$large_losses$primary_quantile,
                ,
                drop = FALSE
            ]

            stopifnot(nrow(primary) == 1L)

            fit_reference_tariff(
                training_data$eligible,
                training_data$severity,
                primary$Threshold
            )
        }
    ),

    # Summarise the fitted training model
    tar_target(
        reference_training_summary,
        summarise_reference_tariff(
            reference_tariff,
            training_data,
            config
        )
    ),

    # Evaluate the reference tariff across the training folds
    tar_target(
        reference_cross_validation,
        cross_validate_reference_tariff(
            training_data,
            config,
            large_loss_analysis
        )
    ),

    # Retain the aggregate modelling results
    tar_target(
        reference_tables,
        export_reference_results(
            reference_training_summary,
            reference_cross_validation,
            training_data,
            config$paths$tables
        ),
        format = "file"
    )
)
