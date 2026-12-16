# Create synthetic policy assignments
split_manifest_fixture <- function() {

    config <- list(
        project = list(seed = 42L),
        split = list(
            train = 0.70,
            validation = 0.15,
            test = 0.15
        ),
        cross_validation = list(folds = 5L)
    )

    data_manifest <- list(
        datasets = list(
            frequency = list(
                sha256 = paste(rep("a", 64), collapse = "")
            )
        )
    )

    assignments <- create_policy_split(
        policy_ids = 1:20,
        proportions = config$split,
        folds = 5L,
        seed = 42L
    )

    frozen <- make_split_manifest(
        assignments,
        config,
        data_manifest
    )

    list(
        assignments = assignments,
        config = config,
        data_manifest = data_manifest,
        frozen = frozen
    )
}


test_that("split manifests retain the expected partition counts", {

    fixture <- split_manifest_fixture()

    expect_equal(fixture$frozen$total_policies, 20)
    expect_equal(fixture$frozen$partition_counts$train, 14)
    expect_equal(fixture$frozen$partition_counts$validation, 3)
    expect_equal(fixture$frozen$partition_counts$test, 3)

    expect_equal(
        nchar(fixture$frozen$assignment_sha256),
        64
    )
})


test_that("unchanged policy assignments match the frozen manifest", {

    fixture <- split_manifest_fixture()

    expect_true(
        verify_split_manifest(
            fixture$assignments,
            fixture$config,
            fixture$data_manifest,
            fixture$frozen
        )
    )
})


test_that("changed assignments are rejected even when counts agree", {

    fixture <- split_manifest_fixture()

    changed <- fixture$assignments

    i <- which(changed$Fold == 1)[1]
    j <- which(changed$Fold == 2)[1]

    changed$Fold[c(i, j)] <-
        changed$Fold[c(j, i)]

    expect_false(
        identical(
            split_sha256(changed),
            fixture$frozen$assignment_sha256
        )
    )

    expect_error(
        verify_split_manifest(
            changed,
            fixture$config,
            fixture$data_manifest,
            fixture$frozen
        ),
        "Frozen split manifest mismatch"
    )
})


test_that("a change in the source dataset is rejected", {

    fixture <- split_manifest_fixture()

    fixture$data_manifest$datasets$frequency$sha256 <-
        paste(rep("b", 64), collapse = "")

    expect_error(
        verify_split_manifest(
            fixture$assignments,
            fixture$config,
            fixture$data_manifest,
            fixture$frozen
        ),
        "Frozen split manifest mismatch"
    )
})


test_that("exported assignments match the canonical checksum", {

    fixture <- split_manifest_fixture()

    root <- tempfile("split-test-")

    tryCatch({

        path <- write_policy_split(
            fixture$assignments,
            root
        )

        expect_true(file.exists(path))

        expect_identical(
            file_sha256(path),
            fixture$frozen$assignment_sha256
        )

        expect_identical(
            write_policy_split(
                fixture$assignments,
                root
            ),
            path
        )

    }, finally = {

        unlink(root, recursive = TRUE)
    })
})


test_that("an altered assignment file is not overwritten", {

    fixture <- split_manifest_fixture()

    root <- tempfile("split-test-")

    tryCatch({

        path <- write_policy_split(
            fixture$assignments,
            root
        )

        writeLines("Altered file", path)

        original_hash <- file_sha256(path)

        expect_error(
            write_policy_split(
                fixture$assignments,
                root
            ),
            "Existing policy split checksum mismatch"
        )

        expect_identical(
            file_sha256(path),
            original_hash
        )

    }, finally = {

        unlink(root, recursive = TRUE)
    })
})
