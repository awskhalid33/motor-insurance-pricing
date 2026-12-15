library(targets)

source("R/config.R")
source("R/data_acquisition.R")
source("R/data_import.R")
source("R/data_audit.R")
source("R/data_reconciliation.R")
source("R/reconciliation_sensitivity.R")
source("R/export_tables.R")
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
    )
)
