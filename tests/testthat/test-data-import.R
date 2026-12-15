# Create a synthetic ARFF file
with_import_fixture <- function(code) {

    path <- tempfile(fileext = ".arff")

    on.exit(unlink(path), add = TRUE)

    writeLines(
        c(
            "@relation synthetic",
            "@attribute IDpol numeric",
            "@attribute Exposure numeric",
            "@attribute Fuel string",
            "@data",
            "1,1.25,'Regular'",
            "2,?,'Diesel'"
        ),
        path
    )

    spec <- list(
        bytes = file.info(path)$size,
        sha256 = file_sha256(path),
        md5 = unname(tools::md5sum(path)),
        columns = c("IDpol", "Exposure", "Fuel"),
        record_count = 2,
        column_count = 3
    )

    code(path, spec)
}

test_that("ARFF observations and variable names are preserved", {

    with_import_fixture(function(path, spec) {

        data <- read_motor_arff(path, spec)

        expect_equal(dim(data), c(2, 3))
        expect_identical(names(data), spec$columns)
        expect_equal(data$IDpol, c(1, 2))
        expect_equal(data$Exposure[1], 1.25)

        expect_identical(
            data$Fuel,
            c("Regular", "Diesel")
        )
    })
})

test_that("numeric and categorical variable types are preserved", {

    with_import_fixture(function(path, spec) {

        data <- read_motor_arff(path, spec)

        expect_true(is.numeric(data$IDpol))
        expect_true(is.numeric(data$Exposure))
        expect_true(is.character(data$Fuel))
    })
})

test_that("missing values are preserved during import", {

    with_import_fixture(function(path, spec) {

        data <- read_motor_arff(path, spec)

        expect_true(is.na(data$Exposure[2]))
        expect_equal(nrow(data), 2)
    })
})

test_that("unexpected variable names are rejected", {

    with_import_fixture(function(path, spec) {

        spec$columns[2] <- "IncorrectName"

        expect_error(
            read_motor_arff(path, spec),
            "Dataset columns do not match"
        )
    })
})

test_that("unexpected record counts are rejected", {

    with_import_fixture(function(path, spec) {

        spec$record_count <- 3

        expect_error(
            read_motor_arff(path, spec),
            "Dataset row count does not match"
        )
    })
})

test_that("unexpected column counts are rejected", {

    with_import_fixture(function(path, spec) {

        spec$column_count <- 4

        expect_error(
            read_motor_arff(path, spec),
            "Invalid dataset structure"
        )
    })
})
