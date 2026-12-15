source("R/config.R")
source("R/data_acquisition.R")

config <- read_config()
manifest <- read_data_manifest()

# An extracted local backup can be supplied if available
backup_dir <- Sys.getenv(
    "MOTOR_DATA_BACKUP_DIR",
    unset = ""
)

if (!nzchar(backup_dir)) {
    backup_dir <- NULL
}

# Obtain and verify each dataset
for (key in names(manifest$datasets)) {

    spec <- manifest$datasets[[key]]

    # Check that the configuration agrees with the manifest
    stopifnot(
        identical(config$data[[key]]$name, spec$name),
        isTRUE(
            config$data[[key]]$openml_id == spec$openml_id
        )
    )

    cat("\nVerifying", spec$name, "\n")

    path <- acquire_data_file(
        spec,
        backup_dir = backup_dir
    )

    cat("File:", path, "\n")
    cat("Bytes:", file.info(path)$size, "\n")
    cat("SHA-256:", file_sha256(path), "\n")
}

cat("\nBoth original datasets have been verified.\n")
