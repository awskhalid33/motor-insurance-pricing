# Calculate the SHA-256 checksum of a file
file_sha256 <- function(path) {

    digest::digest(
        path,
        algo = "sha256",
        file = TRUE,
        serialize = FALSE
    )
}

# Read the data manifest
read_data_manifest <- function(path = "data_manifest.yml") {

    if (!file.exists(path)) {
        stop("Data manifest not found: ", path, call. = FALSE)
    }

    manifest <- yaml::read_yaml(path, eval.expr = FALSE)

    if (!is.list(manifest) ||
        !isTRUE(manifest$manifest_version == 1) ||
        !is.list(manifest$datasets) ||
        !setequal(
            names(manifest$datasets),
            c("frequency", "severity")
        )) {
        stop("Invalid data manifest.", call. = FALSE)
    }

    return(manifest)
}

# Compare a file with the specifications in the manifest
verify_data_file <- function(path, spec) {

    if (!file.exists(path) || isTRUE(file.info(path)$isdir)) {
        stop("Data file not found: ", path, call. = FALSE)
    }

    # Check the file size
    observed_bytes <- file.info(path)$size

    if (!isTRUE(observed_bytes == spec$bytes)) {
        stop("File size mismatch: ", path, call. = FALSE)
    }

    # Check the SHA-256 checksum
    observed_sha256 <- file_sha256(path)

    if (!identical(observed_sha256, spec$sha256)) {
        stop("SHA-256 checksum mismatch: ", path,
             call. = FALSE)
    }

    # Check the original OpenML MD5 checksum
    observed_md5 <- unname(tools::md5sum(path))

    if (!identical(observed_md5, spec$md5)) {
        stop("MD5 checksum mismatch: ", path,
             call. = FALSE)
    }

    invisible(TRUE)
}

# Download a file from a specified URL
download_data_file <- function(url, destination) {

    old_options <- options(
        timeout = max(120, getOption("timeout"))
    )

    on.exit(options(old_options), add = TRUE)

    status <- utils::download.file(
        url = url,
        destfile = destination,
        method = "libcurl",
        mode = "wb",
        quiet = FALSE
    )

    if (!isTRUE(status == 0) || !file.exists(destination)) {
        stop("Download failed: ", url, call. = FALSE)
    }

    invisible(TRUE)
}

# Obtain the original dataset from an available source
acquire_data_file <- function(
    spec,
    backup_dir = NULL,
    downloader = download_data_file
) {

    path <- spec$path

    # Use an existing file only if it matches the manifest
    if (file.exists(path)) {

        verify_data_file(path, spec)

        message("Existing file verified: ", path)

        return(invisible(path))
    }

    dir.create(
        dirname(path),
        recursive = TRUE,
        showWarnings = FALSE
    )

    failures <- character(0)

    # Verify each candidate before retaining the file
    try_source <- function(label, retrieve) {

        temp_path <- tempfile(tmpdir = dirname(path))

        on.exit(unlink(temp_path), add = TRUE)

        tryCatch({

            retrieve(temp_path)

            verify_data_file(temp_path, spec)

            # Do not deliberately overwrite an existing file
            if (file.exists(path)) {
                stop("Destination file already exists.")
            }

            if (!file.rename(temp_path, path)) {
                stop("Unable to save verified data file.")
            }

            verify_data_file(path, spec)

            message("Data obtained from: ", label)

            TRUE

        }, error = function(e) {

            failure <- paste0(
                label, ": ", conditionMessage(e)
            )

            failures <<- c(failures, failure)

            message("Source failed: ", failure)

            FALSE
        })
    }

    # Attempt to recover the file from a local backup
    if (!is.null(backup_dir)) {

        backup_path <- file.path(
            backup_dir,
            basename(path)
        )

        if (file.exists(backup_path)) {

            recovered <- try_source(
                "Local backup",
                function(destination) {

                    if (!file.copy(
                        backup_path,
                        destination,
                        overwrite = FALSE
                    )) {
                        stop("Unable to copy backup file.")
                    }
                }
            )

            if (recovered) {
                return(invisible(path))
            }
        }
    }

    # Attempt the original source followed by registered mirrors
    urls <- unique(c(
        spec$primary_url,
        unlist(spec$mirrors, use.names = FALSE)
    ))

    urls <- urls[!is.na(urls) & nzchar(urls)]

    for (url in urls) {

        recovered <- try_source(
            url,
            function(destination) {
                downloader(url, destination)
            }
        )

        if (recovered) {
            return(invisible(path))
        }
    }

    # Stop if none of the available sources provides valid data
    stop(
        "No valid source available for ", spec$name,
        "\n",
        paste(failures, collapse = "\n"),
        call. = FALSE
    )
}
