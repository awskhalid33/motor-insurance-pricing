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
source("R/model_calibration.R")
source("R/actuarial_splines.R")
source("R/actuarial_tariff.R")
source("R/actuarial_validation.R")
source("R/actuarial_selection.R")
source("R/actuarial_diagnostics.R")
source("R/actuarial_reporting.R")
source("R/actuarial_sensitivity.R")
source("R/m1_glm_checks.R")
source("R/m1_exposure.R")
source("R/m1_diagnostic_figures.R")

source("R/model_predictors.R")
source("R/m2_design.R")
source("R/m2_frequency.R")

source("R/m2_frequency_search.R")

source("R/m2_severity.R")

source("R/m2_sensitivity.R")

source("R/m2_diagnostics.R")

source("R/m2_final.R")

source("R/m2_shap.R")

source("R/m3_screen.R")

source("R/m3_review.R")

source("R/m3_final.R")

source("R/validation.R")

source("R/commercial_validation.R")

source("R/commercial_impact.R")

source("R/uk_renewal.R")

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
    ),

    # Compare the predefined conventional actuarial models
    tar_target(
        actuarial_candidates,
        compare_actuarial_candidates(
            training_data,
            config,
            large_loss_analysis,
            reference_cross_validation
        )
    ),

    # Fit the provisionally selected actuarial tariff
    tar_target(
        actuarial_tariff,
        {
            selected <- actuarial_candidates$preferred

            primary <- large_loss_analysis$full_training[
                large_loss_analysis$full_training$Probability ==
                    config$large_losses$primary_quantile,
                ,
                drop = FALSE
            ]

            stopifnot(nrow(primary) == 1L)

            fit_actuarial_tariff(
                training_data$eligible,
                training_data$severity,
                primary$Threshold,
                selected$Geography,
                selected$Transformation
            )
        }
    ),

    # Summarise the fitted statistical models
    tar_target(
        actuarial_training_summary,
        summarise_actuarial_tariff(
            actuarial_tariff,
            training_data,
            config
        )
    ),

    # Investigate frequency and severity contributions
    tar_target(
        actuarial_components,
        analyse_actuarial_components(
            actuarial_candidates,
            reference_cross_validation,
            config
        )
    ),

    # Investigate risk-group calibration
    tar_target(
        actuarial_calibration,
        analyse_actuarial_calibration(
            actuarial_candidates,
            reference_cross_validation,
            training_data,
            config
        )
    ),

    # Investigate the concentration of predictive improvement
    tar_target(
        actuarial_fold_influence,
        analyse_actuarial_fold_influence(
            actuarial_candidates
        )
    ),

    # Export the aggregate actuarial modelling results
    tar_target(
        actuarial_tables,
        export_actuarial_results(
            actuarial_candidates,
            actuarial_training_summary,
            actuarial_components,
            actuarial_calibration,
            actuarial_fold_influence,
            config$paths$tables
        ),
        format = "file"
    ),

    # Investigate alternative large-loss assumptions
    tar_target(
        actuarial_sensitivity,
        analyse_actuarial_sensitivity(
            training_data,
            config,
            actuarial_candidates,
            large_loss_analysis
        )
    ),

    # Export the aggregate sensitivity results
    tar_target(
        actuarial_sensitivity_tables,
        {
            tables <- actuarial_sensitivity

            paths <- file.path(
                config$paths$tables,
                paste0(
                    "actuarial_sensitivity_",
                    names(tables),
                    ".csv"
                )
            )

            dir.create(
                config$paths$tables,
                recursive = TRUE,
                showWarnings = FALSE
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
        },
        format = "file"
    ),

    # Assess the fitted GLMs and frequency calibration by observed exposure
    tar_target(
        m1_glm_diagnostics,
        diagnose_m1_glms(
            training_data, actuarial_tariff, config,
            initial_rating_groups(training_data$eligible)
        )
    ),

    tar_target(
        m1_exposure_cv,
        m1_exposure_tables(
            training_data$eligible,
            m1_expected_claims(training_data, actuarial_candidates, config)
        )
    ),

    tar_target(
        m1_diagnostic_tables,
        export_m1_diagnostic_tables(
            m1_glm_diagnostics, m1_exposure_cv, config$paths$tables
        ),
        format = "file"
    ),

    tar_target(
        m1_diagnostic_figures,
        export_m1_diagnostic_figures(
            m1_glm_diagnostics, m1_exposure_cv, config$paths$figures
        ),
        format = "file"
    ),

    # First scheduled frequency fit. Retain this result for the full search.
    tar_target(
        m2_frequency_c01_f1,
        m2_frequency_fold(training_data, config, "C01", 1L)
    ),

    # Complete the remaining frequency rotations.
    tar_target(
        m2_frequency_c01_f2,
        m2_frequency_fold(training_data, config, "C01", 2L)
    ),
    tar_target(
        m2_frequency_c01_f3,
        m2_frequency_fold(training_data, config, "C01", 3L)
    ),
    tar_target(
        m2_frequency_c01_f4,
        m2_frequency_fold(training_data, config, "C01", 4L)
    ),
    tar_target(
        m2_frequency_c01_f5,
        m2_frequency_fold(training_data, config, "C01", 5L)
    ),
    tar_target(
        m2_frequency_c02_f1,
        m2_frequency_fold(training_data, config, "C02", 1L)
    ),
    tar_target(
        m2_frequency_c02_f2,
        m2_frequency_fold(training_data, config, "C02", 2L)
    ),
    tar_target(
        m2_frequency_c02_f3,
        m2_frequency_fold(training_data, config, "C02", 3L)
    ),
    tar_target(
        m2_frequency_c02_f4,
        m2_frequency_fold(training_data, config, "C02", 4L)
    ),
    tar_target(
        m2_frequency_c02_f5,
        m2_frequency_fold(training_data, config, "C02", 5L)
    ),
    tar_target(
        m2_frequency_c03_f1,
        m2_frequency_fold(training_data, config, "C03", 1L)
    ),
    tar_target(
        m2_frequency_c03_f2,
        m2_frequency_fold(training_data, config, "C03", 2L)
    ),
    tar_target(
        m2_frequency_c03_f3,
        m2_frequency_fold(training_data, config, "C03", 3L)
    ),
    tar_target(
        m2_frequency_c03_f4,
        m2_frequency_fold(training_data, config, "C03", 4L)
    ),
    tar_target(
        m2_frequency_c03_f5,
        m2_frequency_fold(training_data, config, "C03", 5L)
    ),
    tar_target(
        m2_frequency_c04_f1,
        m2_frequency_fold(training_data, config, "C04", 1L)
    ),
    tar_target(
        m2_frequency_c04_f2,
        m2_frequency_fold(training_data, config, "C04", 2L)
    ),
    tar_target(
        m2_frequency_c04_f3,
        m2_frequency_fold(training_data, config, "C04", 3L)
    ),
    tar_target(
        m2_frequency_c04_f4,
        m2_frequency_fold(training_data, config, "C04", 4L)
    ),
    tar_target(
        m2_frequency_c04_f5,
        m2_frequency_fold(training_data, config, "C04", 5L)
    ),
    tar_target(
        m2_frequency_c05_f1,
        m2_frequency_fold(training_data, config, "C05", 1L)
    ),
    tar_target(
        m2_frequency_c05_f2,
        m2_frequency_fold(training_data, config, "C05", 2L)
    ),
    tar_target(
        m2_frequency_c05_f3,
        m2_frequency_fold(training_data, config, "C05", 3L)
    ),
    tar_target(
        m2_frequency_c05_f4,
        m2_frequency_fold(training_data, config, "C05", 4L)
    ),
    tar_target(
        m2_frequency_c05_f5,
        m2_frequency_fold(training_data, config, "C05", 5L)
    ),
    tar_target(
        m2_frequency_c06_f1,
        m2_frequency_fold(training_data, config, "C06", 1L)
    ),
    tar_target(
        m2_frequency_c06_f2,
        m2_frequency_fold(training_data, config, "C06", 2L)
    ),
    tar_target(
        m2_frequency_c06_f3,
        m2_frequency_fold(training_data, config, "C06", 3L)
    ),
    tar_target(
        m2_frequency_c06_f4,
        m2_frequency_fold(training_data, config, "C06", 4L)
    ),
    tar_target(
        m2_frequency_c06_f5,
        m2_frequency_fold(training_data, config, "C06", 5L)
    ),

    # Select the candidate using the pooled assessment predictions.
    tar_target(
        m2_frequency_search,
        summarise_m2_frequency(
            list(
                m2_frequency_c01_f1,
                m2_frequency_c01_f2,
                m2_frequency_c01_f3,
                m2_frequency_c01_f4,
                m2_frequency_c01_f5,
                m2_frequency_c02_f1,
                m2_frequency_c02_f2,
                m2_frequency_c02_f3,
                m2_frequency_c02_f4,
                m2_frequency_c02_f5,
                m2_frequency_c03_f1,
                m2_frequency_c03_f2,
                m2_frequency_c03_f3,
                m2_frequency_c03_f4,
                m2_frequency_c03_f5,
                m2_frequency_c04_f1,
                m2_frequency_c04_f2,
                m2_frequency_c04_f3,
                m2_frequency_c04_f4,
                m2_frequency_c04_f5,
                m2_frequency_c05_f1,
                m2_frequency_c05_f2,
                m2_frequency_c05_f3,
                m2_frequency_c05_f4,
                m2_frequency_c05_f5,
                m2_frequency_c06_f1,
                m2_frequency_c06_f2,
                m2_frequency_c06_f3,
                m2_frequency_c06_f4,
                m2_frequency_c06_f5
            ),
            training_data,
            config
        )
    ),

    tar_target(
        m2_frequency_tables,
        export_m2_frequency(m2_frequency_search, config$paths$tables),
        format = "file"
    ),

    # Fit the six severity candidates on the five training rotations.
    tar_target(
        m2_severity_c01_f1,
        m2_severity_fold(training_data, config, "C01", 1L)
    ),
    tar_target(
        m2_severity_c01_f2,
        m2_severity_fold(training_data, config, "C01", 2L)
    ),
    tar_target(
        m2_severity_c01_f3,
        m2_severity_fold(training_data, config, "C01", 3L)
    ),
    tar_target(
        m2_severity_c01_f4,
        m2_severity_fold(training_data, config, "C01", 4L)
    ),
    tar_target(
        m2_severity_c01_f5,
        m2_severity_fold(training_data, config, "C01", 5L)
    ),
    tar_target(
        m2_severity_c02_f1,
        m2_severity_fold(training_data, config, "C02", 1L)
    ),
    tar_target(
        m2_severity_c02_f2,
        m2_severity_fold(training_data, config, "C02", 2L)
    ),
    tar_target(
        m2_severity_c02_f3,
        m2_severity_fold(training_data, config, "C02", 3L)
    ),
    tar_target(
        m2_severity_c02_f4,
        m2_severity_fold(training_data, config, "C02", 4L)
    ),
    tar_target(
        m2_severity_c02_f5,
        m2_severity_fold(training_data, config, "C02", 5L)
    ),
    tar_target(
        m2_severity_c03_f1,
        m2_severity_fold(training_data, config, "C03", 1L)
    ),
    tar_target(
        m2_severity_c03_f2,
        m2_severity_fold(training_data, config, "C03", 2L)
    ),
    tar_target(
        m2_severity_c03_f3,
        m2_severity_fold(training_data, config, "C03", 3L)
    ),
    tar_target(
        m2_severity_c03_f4,
        m2_severity_fold(training_data, config, "C03", 4L)
    ),
    tar_target(
        m2_severity_c03_f5,
        m2_severity_fold(training_data, config, "C03", 5L)
    ),
    tar_target(
        m2_severity_c04_f1,
        m2_severity_fold(training_data, config, "C04", 1L)
    ),
    tar_target(
        m2_severity_c04_f2,
        m2_severity_fold(training_data, config, "C04", 2L)
    ),
    tar_target(
        m2_severity_c04_f3,
        m2_severity_fold(training_data, config, "C04", 3L)
    ),
    tar_target(
        m2_severity_c04_f4,
        m2_severity_fold(training_data, config, "C04", 4L)
    ),
    tar_target(
        m2_severity_c04_f5,
        m2_severity_fold(training_data, config, "C04", 5L)
    ),
    tar_target(
        m2_severity_c05_f1,
        m2_severity_fold(training_data, config, "C05", 1L)
    ),
    tar_target(
        m2_severity_c05_f2,
        m2_severity_fold(training_data, config, "C05", 2L)
    ),
    tar_target(
        m2_severity_c05_f3,
        m2_severity_fold(training_data, config, "C05", 3L)
    ),
    tar_target(
        m2_severity_c05_f4,
        m2_severity_fold(training_data, config, "C05", 4L)
    ),
    tar_target(
        m2_severity_c05_f5,
        m2_severity_fold(training_data, config, "C05", 5L)
    ),
    tar_target(
        m2_severity_c06_f1,
        m2_severity_fold(training_data, config, "C06", 1L)
    ),
    tar_target(
        m2_severity_c06_f2,
        m2_severity_fold(training_data, config, "C06", 2L)
    ),
    tar_target(
        m2_severity_c06_f3,
        m2_severity_fold(training_data, config, "C06", 3L)
    ),
    tar_target(
        m2_severity_c06_f4,
        m2_severity_fold(training_data, config, "C06", 4L)
    ),
    tar_target(
        m2_severity_c06_f5,
        m2_severity_fold(training_data, config, "C06", 5L)
    ),

    # Select the candidate using the pooled assessment predictions.
    tar_target(
        m2_severity_search,
        summarise_m2_severity(
            list(
                m2_severity_c01_f1,
                m2_severity_c01_f2,
                m2_severity_c01_f3,
                m2_severity_c01_f4,
                m2_severity_c01_f5,
                m2_severity_c02_f1,
                m2_severity_c02_f2,
                m2_severity_c02_f3,
                m2_severity_c02_f4,
                m2_severity_c02_f5,
                m2_severity_c03_f1,
                m2_severity_c03_f2,
                m2_severity_c03_f3,
                m2_severity_c03_f4,
                m2_severity_c03_f5,
                m2_severity_c04_f1,
                m2_severity_c04_f2,
                m2_severity_c04_f3,
                m2_severity_c04_f4,
                m2_severity_c04_f5,
                m2_severity_c05_f1,
                m2_severity_c05_f2,
                m2_severity_c05_f3,
                m2_severity_c05_f4,
                m2_severity_c05_f5,
                m2_severity_c06_f1,
                m2_severity_c06_f2,
                m2_severity_c06_f3,
                m2_severity_c06_f4,
                m2_severity_c06_f5
            ),
            training_data,
            config
        )
    ),

    tar_target(
        m2_training_cv,
        m2_training_costs(training_data, m2_frequency_search,
                          m2_severity_search, actuarial_candidates, config)
    ),

    tar_target(
        m2_severity_tables,
        export_m2_severity(m2_severity_search, m2_training_cv, config$paths$tables),
        format = "file"
    ),

    # Repeat the comparison under the alternative large-loss treatments.
    tar_target(
        m2_sensitivity_f1,
        m2_sensitivity_fold(
            training_data, config, m2_frequency_search,
            m2_severity_search, m2_training_cv, 1L
        )
    ),
    tar_target(
        m2_sensitivity_f2,
        m2_sensitivity_fold(
            training_data, config, m2_frequency_search,
            m2_severity_search, m2_training_cv, 2L
        )
    ),
    tar_target(
        m2_sensitivity_f3,
        m2_sensitivity_fold(
            training_data, config, m2_frequency_search,
            m2_severity_search, m2_training_cv, 3L
        )
    ),
    tar_target(
        m2_sensitivity_f4,
        m2_sensitivity_fold(
            training_data, config, m2_frequency_search,
            m2_severity_search, m2_training_cv, 4L
        )
    ),
    tar_target(
        m2_sensitivity_f5,
        m2_sensitivity_fold(
            training_data, config, m2_frequency_search,
            m2_severity_search, m2_training_cv, 5L
        )
    ),
    tar_target(
        m2_sensitivity,
        summarise_m2_sensitivity(
            list(m2_sensitivity_f1, m2_sensitivity_f2, m2_sensitivity_f3,
                 m2_sensitivity_f4, m2_sensitivity_f5),
            training_data, actuarial_sensitivity, m2_training_cv, config
        )
    ),
    tar_target(
        m2_sensitivity_tables,
        export_m2_sensitivity(m2_sensitivity, config$paths$tables),
        format = "file"
    ),

    # Compare primary M1 and M2 calibration on the training folds.
    tar_target(
        m2_diagnostics,
        m2_training_diagnostics(
            training_data, actuarial_candidates, m2_training_cv, config,
            initial_rating_groups(training_data$eligible),
            m1_expected_claims(training_data, actuarial_candidates, config)
        )
    ),

    tar_target(
        m2_diagnostic_tables,
        export_m2_diagnostics(m2_diagnostics, config$paths$tables),
        format = "file"
    ),

    # Refit both selected M2 components on training records only.
    tar_target(
        m2_tariff,
        fit_m2_tariff(training_data, config, m2_frequency_search, m2_severity_search)
    ),

    tar_target(
        m2_training_summary,
        summarise_m2_training(training_data, m2_tariff)
    ),

    tar_target(
        m2_training_tables,
        export_m2_training(m2_training_summary, config$paths$tables),
        format = "file"
    ),

    # Explain the two full training models without refitting.
    tar_target(
        m2_shap_frequency,
        m2_shap_component(training_data, m2_tariff, "frequency", per_fold = 1000L)
    ),

    tar_target(
        m2_shap_severity,
        m2_shap_component(training_data, m2_tariff, "severity")
    ),

    tar_target(
        m2_shap_report,
        m2_shap_summary(
            m2_shap_frequency, m2_shap_severity,
            m2_shap_support(training_data$eligible,
                            initial_rating_groups(training_data$eligible))
        )
    ),

    tar_target(
        m2_shap_tables,
        export_m2_shap(m2_shap_report, config$paths$tables),
        format = "file"
    ),

    tar_target(
        m2_shap_figure,
        plot_m2_shap(m2_shap_report, config$paths$figures),
        format = "file"
    ),

    # Evaluate the two proposed M3 interactions on the training folds.
    tar_target(
        m3_screen_fold_1,
        m3_screen_fold(training_data, 1L, config$large_losses$primary_quantile)
    ),

    tar_target(
        m3_screen_fold_2,
        m3_screen_fold(training_data, 2L, config$large_losses$primary_quantile)
    ),

    tar_target(
        m3_screen_fold_3,
        m3_screen_fold(training_data, 3L, config$large_losses$primary_quantile)
    ),

    tar_target(
        m3_screen_fold_4,
        m3_screen_fold(training_data, 4L, config$large_losses$primary_quantile)
    ),

    tar_target(
        m3_screen_fold_5,
        m3_screen_fold(training_data, 5L, config$large_losses$primary_quantile)
    ),

    tar_target(
        m3_screen,
        m3_screen_compare(
            training_data, actuarial_candidates, config,
            list(m3_screen_fold_1, m3_screen_fold_2, m3_screen_fold_3,
                 m3_screen_fold_4, m3_screen_fold_5),
            m1_expected_claims(training_data, actuarial_candidates, config)
        )
    ),

    tar_target(
        m3_screen_tables,
        export_m3_screen(m3_screen, config$paths$tables),
        format = "file"
    ),

    # Assess the frequency interaction with fixed out-of-fold predictions.
    tar_target(
        m3_f_training,
        m3_f_inputs(
            training_data, actuarial_candidates, config, m3_screen,
            list(m3_screen_fold_1, m3_screen_fold_2, m3_screen_fold_3,
                 m3_screen_fold_4, m3_screen_fold_5),
            m1_expected_claims(training_data, actuarial_candidates, config)
        )
    ),

    tar_target(
        m3_f_diagnostics,
        m3_f_review(training_data, m3_f_training,
                    initial_rating_groups(training_data$eligible), config)
    ),

    tar_target(
        m3_f_intervals,
        m3_f_bootstrap(m3_f_training$scores, config$evaluation$bootstrap_iterations,
                       config$evaluation$confidence_level, config$project$seed)
    ),

    tar_target(
        m3_f_tables,
        export_m3_f_review(m3_f_diagnostics, m3_f_intervals, config$paths$tables),
        format = "file"
    ),

    # Fit the frequency interaction on all eligible training policies.
    tar_target(
        m3_tariff,
        fit_m3_tariff(training_data, actuarial_tariff, config)
    ),

    tar_target(
        m3_training_summary,
        m3_training_report(training_data, m3_tariff, actuarial_tariff,
                           m3_screen, m3_f_diagnostics)
    ),

    tar_target(
        m3_training_tables,
        export_m3_training(m3_training_summary, config$paths$tables),
        format = "file"
    ),

    tar_target(
        m3_training_figure,
        plot_m3_cells(m3_training_summary, config$paths$figures),
        format = "file"
    ),

    # Check all saved tariffs on training policies before validation.
    tar_target(
        validation_setup,
        validation_preflight(training_data, config, reference_tariff, actuarial_tariff,
                             m2_tariff, m3_tariff)
    ),

    tar_target(
        validation_data,
        validation_population(reconciliation, policy_split, validation_setup)
    ),

    tar_target(
        validation_scored,
        validation_score(validation_data, validation_setup, reference_tariff,
                         actuarial_tariff, m2_tariff, m3_tariff)
    ),

    tar_target(
        validation_pairs,
        validation_comparisons(validation_scored, validation_setup)
    ),

    tar_target(
        validation_segments,
        validation_calibration(validation_scored, validation_setup)
    ),

    tar_target(
        validation_double_lift,
        validation_lift(validation_scored, validation_setup)
    ),

    tar_target(
        validation_criteria,
        validation_gates(validation_scored$metrics, validation_pairs,
                         validation_segments, validation_setup$settings)
    ),

    tar_target(
        validation_tables,
        validation_export(validation_scored, validation_pairs, validation_segments,
                          validation_criteria, validation_double_lift, config$paths$tables),
        format = "file"
    ),

    # Illustrative premiums using only the primary validation predictions.
    tar_target(
        commercial_assumptions,
        commercial_terms(config$pricing)
    ),

    tar_target(
        commercial_validation_factors,
        commercial_multipliers(
            commercial_quote(validation_scored$cost, commercial_assumptions),
            validation_scored$data$Exposure
        )
    ),

    tar_target(
        commercial_validation,
        commercial_review(validation_scored, commercial_assumptions,
                          commercial_validation_factors)
    ),

    tar_target(
        commercial_validation_tables,
        commercial_export(commercial_validation, config$paths$tables),
        format = "file"
    ),

    # Compare validation premium movements and large-claim influence.
    tar_target(
        commercial_validation_impact,
        commercial_impact(validation_scored, commercial_assumptions, commercial_validation)
    ),

    tar_target(
        commercial_impact_tables,
        commercial_export(commercial_validation_impact, config$paths$tables),
        format = "file"
    ),

    tar_target(
        commercial_review_figure,
        plot_commercial_review(validation_double_lift, commercial_validation_impact,
                               config$paths$figures),
        format = "file"
    ),

    # Synthetic UK example independent of the French pricing models.
    tar_target(
        uk_renewal_inputs,
        renewal_example()
    ),

    tar_target(
        uk_renewal_control,
        renewal_control(uk_renewal_inputs)
    ),

    tar_target(
        uk_renewal_tables,
        renewal_export(uk_renewal_control, config$paths$tables),
        format = "file"
    )
)
