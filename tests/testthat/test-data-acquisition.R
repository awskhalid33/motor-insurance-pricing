# Create a synthetic file and its corresponding specifications
with_acquisition_fixture <- function(code) {

    root <- tempfile("acquisition-test-")

    dir.create(root, recursive = TRUE)

    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    original <- file.path(root, "original.arff")

    writeBin(charToRaw("valid\n"), original)

    dir.create(file.path(root, "raw"))

    spec <- list(
        name = "Synthetic dataset",
        path = file.path(root, "raw", "test.arff"),
        bytes = file.info(original)$size,
        sha256 = file_sha256(original),
        md5 = unname(tools::md5sum(original)),
        primary_url = "https://primary.example/test.arff",
        mirrors = "https://mirror.example/test.arff"
    )

    code(spec, original, root)
}

# Simulate a loss of internet access
offline_downloader <- function(url, destination) {
    stop("Internet access unavailable.")
}

test_that("a valid file matches the recorded specifications", {

    with_acquisition_fixture(function(spec, original, root) {

        expect_true(verify_data_file(original, spec))
    })
})

test_that("existing valid data can be used offline", {

    with_acquisition_fixture(function(spec, original, root) {

        file.copy(original, spec$path)

        result <- suppressMessages(
            acquire_data_file(
                spec,
                downloader = offline_downloader
            )
        )

        expect_identical(result, spec$path)
        expect_true(verify_data_file(result, spec))
    })
})

test_that("files of an incorrect size are rejected", {

    with_acquisition_fixture(function(spec, original, root) {

        writeBin(charToRaw("x"), spec$path)

        expect_error(
            verify_data_file(spec$path, spec),
            "File size mismatch"
        )
    })
})

test_that("corrupted files of the correct size are rejected", {

    with_acquisition_fixture(function(spec, original, root) {

        writeBin(charToRaw("wrong\n"), spec$path)

        expect_equal(
            file.info(spec$path)$size,
            spec$bytes
        )

        expect_error(
            verify_data_file(spec$path, spec),
            "SHA-256 checksum mismatch"
        )
    })
})

test_that("incorrect MD5 checksums are rejected", {

    with_acquisition_fixture(function(spec, original, root) {

        spec$md5 <- paste(rep("0", 32), collapse = "")

        expect_error(
            verify_data_file(original, spec),
            "MD5 checksum mismatch"
        )
    })
})

test_that("missing data can be recovered from a local backup", {

    with_acquisition_fixture(function(spec, original, root) {

        backup_dir <- file.path(root, "backup")

        dir.create(backup_dir)

        file.copy(
            original,
            file.path(backup_dir, basename(spec$path))
        )

        result <- suppressMessages(
            acquire_data_file(
                spec,
                backup_dir = backup_dir,
                downloader = offline_downloader
            )
        )

        expect_identical(result, spec$path)
        expect_true(verify_data_file(result, spec))
    })
})

test_that("data can be obtained from the primary source", {

    with_acquisition_fixture(function(spec, original, root) {

        attempted_urls <- character(0)

        mock_downloader <- function(url, destination) {

            attempted_urls <<- c(attempted_urls, url)

            file.copy(original, destination)
        }

        result <- suppressMessages(
            acquire_data_file(
                spec,
                downloader = mock_downloader
            )
        )

        expect_identical(
            attempted_urls,
            spec$primary_url
        )

        expect_true(verify_data_file(result, spec))
    })
})

test_that("a mirror is used when the primary source is unavailable", {

    with_acquisition_fixture(function(spec, original, root) {

        attempted_urls <- character(0)

        mock_downloader <- function(url, destination) {

            attempted_urls <<- c(attempted_urls, url)

            if (url == spec$primary_url) {
                stop("Primary source unavailable.")
            }

            file.copy(original, destination)
        }

        result <- suppressMessages(
            acquire_data_file(
                spec,
                downloader = mock_downloader
            )
        )

        expect_identical(
            attempted_urls,
            c(spec$primary_url, spec$mirrors)
        )

        expect_true(verify_data_file(result, spec))
    })
})

test_that("a corrupted primary download is rejected", {

    with_acquisition_fixture(function(spec, original, root) {

        attempted_urls <- character(0)

        mock_downloader <- function(url, destination) {

            attempted_urls <<- c(attempted_urls, url)

            if (url == spec$primary_url) {

                writeBin(
                    charToRaw("wrong\n"),
                    destination
                )

            } else {

                file.copy(original, destination)
            }
        }

        result <- suppressMessages(
            acquire_data_file(
                spec,
                downloader = mock_downloader
            )
        )

        expect_identical(
            attempted_urls,
            c(spec$primary_url, spec$mirrors)
        )

        expect_true(verify_data_file(result, spec))
    })
})

test_that("the acquisition stops when all sources fail", {

    with_acquisition_fixture(function(spec, original, root) {

        expect_error(
            suppressMessages(
                acquire_data_file(
                    spec,
                    downloader = offline_downloader
                )
            ),
            "No valid source available"
        )

        expect_false(file.exists(spec$path))
    })
})

test_that("existing corrupted data are not overwritten", {

    with_acquisition_fixture(function(spec, original, root) {

        writeBin(charToRaw("wrong\n"), spec$path)

        original_hash <- file_sha256(spec$path)

        mock_downloader <- function(url, destination) {
            file.copy(original, destination)
        }

        expect_error(
            acquire_data_file(
                spec,
                downloader = mock_downloader
            ),
            "SHA-256 checksum mismatch"
        )

        expect_identical(
            file_sha256(spec$path),
            original_hash
        )
    })
})

test_that("incomplete temporary downloads are removed", {

    with_acquisition_fixture(function(spec, original, root) {

        mock_downloader <- function(url, destination) {

            writeBin(charToRaw("partial"), destination)

            stop("Download interrupted.")
        }

        expect_error(
            suppressMessages(
                acquire_data_file(
                    spec,
                    downloader = mock_downloader
                )
            ),
            "No valid source available"
        )

        expect_length(
            list.files(dirname(spec$path)),
            0
        )
    })
})

test_that("a corrupted backup is rejected before recovery", {

    with_acquisition_fixture(function(spec, original, root) {

        backup_dir <- file.path(root, "backup")

        dir.create(backup_dir)

        writeBin(
            charToRaw("wrong\n"),
            file.path(backup_dir, basename(spec$path))
        )

        mock_downloader <- function(url, destination) {
            file.copy(original, destination)
        }

        result <- suppressMessages(
            acquire_data_file(
                spec,
                backup_dir = backup_dir,
                downloader = mock_downloader
            )
        )

        expect_true(verify_data_file(result, spec))
    })
})
