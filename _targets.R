library(targets)

source("R/config.R")
source("R/data_acquisition.R")
source("R/data_import.R")
source("R/data_audit.R")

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
    )
)
