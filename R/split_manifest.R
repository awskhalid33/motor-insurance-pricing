# Construct a consistent representation of the policy assignments
canonical_split <- function(assignments) {

    fold <- ifelse(
        is.na(assignments$Fold),
        "",
        as.character(assignments$Fold)
    )

    rows <- paste(
        sprintf("%.0f", assignments$IDpol),
        assignments$Partition,
        fold,
        sep = ","
    )

    charToRaw(
        paste0(
            paste(
                c("IDpol,Partition,Fold", rows),
                collapse = "\n"
            ),
            "\n"
        )
    )
}


# Calculate the checksum of the policy assignments
split_sha256 <- function(assignments) {

    digest::digest(
        canonical_split(assignments),
        algo = "sha256",
        serialize = FALSE
    )
}


# Record the generation methodology and partition sizes
make_split_manifest <- function(assignments, config, data_manifest) {

    partitions <- c("train", "validation", "test")

    counts <- vapply(
        partitions,
        function(partition) {
            sum(assignments$Partition == partition)
        },
        integer(1)
    )

    fold_counts <- table(
        factor(
            assignments$Fold,
            levels = seq_len(config$cross_validation$folds)
        )
    )

    list(
        manifest_version = 1L,
        algorithm = "sorted-policy-random-split-v1",
        source_sha256 = data_manifest$datasets$frequency$sha256,

        seed = as.integer(config$project$seed),

        rng = list(
            kind = "Mersenne-Twister",
            normal_kind = "Inversion",
            sample_kind = "Rejection"
        ),

        proportions = as.list(
            unlist(config$split)[partitions]
        ),

        folds = as.integer(config$cross_validation$folds),

        total_policies = nrow(assignments),

        partition_counts = as.list(counts),

        fold_counts = as.list(
            setNames(
                as.integer(fold_counts),
                paste0("fold_", names(fold_counts))
            )
        ),

        assignment_sha256 = split_sha256(assignments)
    )
}


# Compare the generated assignments with the frozen manifest
verify_split_manifest <- function(
    assignments,
    config,
    data_manifest,
    frozen_manifest
) {

    observed <- make_split_manifest(
        assignments,
        config,
        data_manifest
    )

    comparison <- all.equal(
        frozen_manifest,
        observed,
        tolerance = 0
    )

    if (!isTRUE(comparison)) {
        stop(
            "Frozen split manifest mismatch: ",
            paste(comparison, collapse = "; "),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


# Export the assignments without replacing an inconsistent file
write_policy_split <- function(assignments, output_dir) {

    dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
    )

    path <- file.path(
        output_dir,
        "policy_split.csv"
    )

    expected_hash <- split_sha256(assignments)

    if (file.exists(path)) {

        if (!identical(file_sha256(path), expected_hash)) {
            stop(
                "Existing policy split checksum mismatch.",
                call. = FALSE
            )
        }

        return(path)
    }

    # Verify the temporary file before retaining it
    temp_path <- tempfile(tmpdir = output_dir)

    on.exit(unlink(temp_path), add = TRUE)

    writeBin(
        canonical_split(assignments),
        temp_path
    )

    stopifnot(
        identical(
            file_sha256(temp_path),
            expected_hash
        )
    )

    if (!file.rename(temp_path, path)) {
        stop("Unable to save policy split.", call. = FALSE)
    }

    path
}
