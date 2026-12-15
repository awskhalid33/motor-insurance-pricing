# Check whether a value is a finite numeric scalar
is_numeric_scalar <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x)
}

# Check the main assumptions in the configuration file
validate_config <- function(config) {

    if (!is.list(config)) {
        stop("The configuration must be a list.", call. = FALSE)
    }

    # Check the training, validation and test proportions
    split <- config$split

    if (!is.list(split) ||
        length(split) != 3L ||
        !setequal(names(split), c("train", "validation", "test")) ||
        !all(vapply(split, is_numeric_scalar, logical(1)))) {
        stop("Invalid data split.", call. = FALSE)
    }

    proportions <- unlist(split)

    if (any(proportions <= 0) ||
        !isTRUE(all.equal(sum(proportions), 1))) {
        stop("Split proportions must be positive and sum to 1.",
             call. = FALSE)
    }

    # Check the model evaluation assumptions
    evaluation <- config$evaluation

    if (!is.list(evaluation)) {
        stop("Invalid evaluation settings.", call. = FALSE)
    }

    power <- evaluation$tweedie_power

    if (!is_numeric_scalar(power) || power <= 1 || power >= 2) {
        stop("Tweedie power must be between 1 and 2.",
             call. = FALSE)
    }

    lower <- evaluation$calibration_lower
    upper <- evaluation$calibration_upper

    if (!is_numeric_scalar(lower) ||
        !is_numeric_scalar(upper) ||
        lower <= 0 || lower >= 1 || upper <= 1) {
        stop("Invalid calibration limits.", call. = FALSE)
    }

    # Check the primary claim cap
    claim_cap <- config$large_losses$primary_quantile

    if (!is_numeric_scalar(claim_cap) ||
        claim_cap <= 0 || claim_cap > 1) {
        stop("Invalid claim cap quantile.", call. = FALSE)
    }

    # Check the assumptions used to calculate premiums
    pricing <- config$pricing

    if (!is.list(pricing)) {
        stop("Invalid pricing assumptions.", call. = FALSE)
    }

    rates <- list(
        pricing$commission_rate,
        pricing$variable_expense_rate,
        pricing$profit_margin
    )

    if (!all(vapply(rates, is_numeric_scalar, logical(1)))) {
        stop("Pricing rates must be numeric.", call. = FALSE)
    }

    rates <- unlist(rates)

    if (any(rates < 0) || sum(rates) >= 1) {
        stop("Pricing rates must be non-negative and sum to less than 1.",
             call. = FALSE)
    }

    costs <- list(
        pricing$fixed_expense,
        pricing$reinsurance_premium
    )

    if (!all(vapply(costs, is_numeric_scalar, logical(1))) ||
        any(unlist(costs) < 0)) {
        stop("Expenses and reinsurance premiums must be non-negative.",
             call. = FALSE)
    }

    invisible(TRUE)
}

# Read the configuration and check the assumptions
read_config <- function(path = "config.yml") {

    if (!file.exists(path)) {
        stop("Configuration file not found: ", path,
             call. = FALSE)
    }

    config <- yaml::read_yaml(path, eval.expr = FALSE)

    validate_config(config)

    return(config)
}
