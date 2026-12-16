source("R/config.R")
source("R/data_acquisition.R")
source("R/data_audit.R")
source("R/data_partition.R")
source("R/split_manifest.R")

config <- read_config()
data_manifest <- read_data_manifest()

# Verify the source frequency file
spec <- data_manifest$datasets$frequency

verify_data_file(spec$path, spec)

frequency <- targets::tar_read(frequency)

# Generate the policy assignments
assignments <- create_policy_split(
    policy_ids = frequency$IDpol,
    proportions = config$split,
    folds = config$cross_validation$folds,
    seed = config$project$seed
)

manifest_path <- "split_manifest.yml"

# Retain the original manifest after it has been created
if (file.exists(manifest_path)) {

    frozen <- yaml::read_yaml(
        manifest_path,
        eval.expr = FALSE
    )

    verify_split_manifest(
        assignments,
        config,
        data_manifest,
        frozen
    )

    cat("Existing split manifest verified.\n")

} else {

    frozen <- make_split_manifest(
        assignments,
        config,
        data_manifest
    )

    yaml::write_yaml(
        frozen,
        manifest_path
    )

    cat("Permanent split manifest created.\n")
}

# Export the individual policy assignments
path <- write_policy_split(
    assignments,
    config$paths$processed_data
)

stopifnot(
    identical(
        file_sha256(path),
        frozen$assignment_sha256
    )
)

cat("\nPolicy assignments:", nrow(assignments), "\n")
cat("Assignment file:", path, "\n")
cat("SHA-256:", file_sha256(path), "\n")

cat("\nPartition sizes:\n")
print(table(assignments$Partition))

cat("\nTraining fold sizes:\n")
print(table(assignments$Fold))

cat("\nFrozen policy split successfully verified.\n")
