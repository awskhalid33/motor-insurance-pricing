test_that("the configuration can be read", {

    config <- read_config(config_path)

    expect_true(is.list(config))
    expect_true(validate_config(config))
})

test_that("split proportions sum to 1", {

    config <- read_config(config_path)

    expect_equal(sum(unlist(config$split)), 1)
})

test_that("invalid split proportions are rejected", {

    config <- read_config(config_path)
    config$split$train <- 0.90

    expect_error(
        validate_config(config),
        "Split proportions"
    )
})

test_that("negative split proportions are rejected", {

    config <- read_config(config_path)
    config$split$train <- -0.10
    config$split$validation <- 0.95

    expect_error(
        validate_config(config),
        "Split proportions"
    )
})

test_that("missing split proportions are rejected", {

    config <- read_config(config_path)
    config$split$test <- NULL

    expect_error(
        validate_config(config),
        "Invalid data split"
    )
})

test_that("invalid Tweedie power is rejected", {

    config <- read_config(config_path)
    config$evaluation$tweedie_power <- 2.5

    expect_error(
        validate_config(config),
        "Tweedie power"
    )
})

test_that("invalid calibration limits are rejected", {

    config <- read_config(config_path)
    config$evaluation$calibration_lower <- 1.10

    expect_error(
        validate_config(config),
        "Invalid calibration limits"
    )
})

test_that("invalid claim caps are rejected", {

    config <- read_config(config_path)
    config$large_losses$primary_quantile <- 1.10

    expect_error(
        validate_config(config),
        "Invalid claim cap"
    )
})

test_that("invalid premium denominators are rejected", {

    config <- read_config(config_path)
    config$pricing$commission_rate <- 0.90

    expect_error(
        validate_config(config),
        "Pricing rates"
    )
})

test_that("negative pricing rates are rejected", {

    config <- read_config(config_path)
    config$pricing$profit_margin <- -0.05

    expect_error(
        validate_config(config),
        "Pricing rates"
    )
})

test_that("negative expenses are rejected", {

    config <- read_config(config_path)
    config$pricing$fixed_expense <- -30

    expect_error(
        validate_config(config),
        "Expenses and reinsurance premiums"
    )
})

test_that("missing configuration files are rejected", {

    expect_error(
        read_config(tempfile()),
        "Configuration file not found"
    )
})
