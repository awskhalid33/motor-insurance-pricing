library(testthat)

# Load the functions required for testing
test_env <- new.env(parent = globalenv())

sys.source("R/config.R", envir = test_env)

test_env$config_path <- normalizePath(
    "config.yml",
    mustWork = TRUE
)

# Run the tests and stop if any test fails
test_dir(
    "tests/testthat",
    reporter = "summary",
    env = test_env,
    stop_on_failure = TRUE
)
