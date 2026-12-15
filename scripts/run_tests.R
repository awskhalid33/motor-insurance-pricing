library(testthat)

# Create an environment for the functions used in the tests
test_env <- new.env(parent = globalenv())

# Load the R functions
r_files <- list.files(
    "R",
    pattern = "\\.R$",
    full.names = TRUE
)

for (path in r_files) {

    sys.source(path, envir = test_env)
}

# Record the location of the configuration file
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
