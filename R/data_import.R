# Import an original motor insurance dataset
read_motor_arff <- function(path, spec) {

    # Verify the original file before importing the data
    verify_data_file(path, spec)

    # Read the ARFF header
    header <- trimws(
        readLines(path, n = 1000L, warn = FALSE)
    )

    data_start <- which(tolower(header) == "@data")

    if (length(data_start) != 1L) {
        stop("Invalid ARFF data header.", call. = FALSE)
    }

    # Extract the variable names and declared types
    attributes <- grep(
        "^@attribute[[:space:]]+",
        header[seq_len(data_start - 1L)],
        value = TRUE,
        ignore.case = TRUE
    )

    columns <- sub(
        "^@attribute[[:space:]]+([^[:space:]]+).*",
        "\\1",
        attributes,
        ignore.case = TRUE
    )

    expected_columns <- unlist(
        spec$columns,
        use.names = FALSE
    )

    # Check the variable names against the manifest
    if (!identical(columns, expected_columns)) {
        stop("Dataset columns do not match the manifest.",
             call. = FALSE)
    }

    attribute_types <- sub(
        "^@attribute[[:space:]]+[^[:space:]]+[[:space:]]+",
        "",
        attributes,
        ignore.case = TRUE
    )

    # Preserve numeric and categorical variables separately
    numeric_types <- tolower(attribute_types) %in%
        c("numeric", "real", "integer")

    categorical_types <-
        tolower(attribute_types) == "string" |
        startsWith(attribute_types, "{")

    if (!all(numeric_types | categorical_types)) {
        stop("Unsupported ARFF variable type.",
             call. = FALSE)
    }

    column_types <- ifelse(
        numeric_types,
        "numeric",
        "character"
    )

    # Import the observations without modifying them
    data <- read.table(
        file = path,
        skip = data_start,
        header = FALSE,
        sep = ",",
        quote = "'\"",
        col.names = columns,
        colClasses = column_types,
        na.strings = c("?", ""),
        comment.char = "%",
        strip.white = TRUE,
        blank.lines.skip = TRUE,
        fill = FALSE,
        row.names = NULL,
        check.names = FALSE
    )

    # Check the dimensions of the imported dataset
    if (nrow(data) != spec$record_count) {
        stop("Dataset row count does not match the manifest.",
             call. = FALSE)
    }

    if (ncol(data) != spec$column_count ||
        !identical(names(data), expected_columns)) {
        stop("Invalid dataset structure.",
             call. = FALSE)
    }

    return(data)
}
