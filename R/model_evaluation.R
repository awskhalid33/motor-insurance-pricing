# Validate observed and predicted outcomes
validate_evaluation_inputs <- function(
    observed,
    predicted,
    positive_observed = FALSE
) {

    stopifnot(
        is.numeric(observed),
        is.numeric(predicted),
        length(observed) > 0,
        length(observed) == length(predicted),
        all(is.finite(observed)),
        all(is.finite(predicted)),
        all(observed >= 0),
        all(predicted > 0)
    )

    if (positive_observed) {
        stopifnot(all(observed > 0))
    }

    invisible(TRUE)
}


# Check the exposure associated with each policy
validate_evaluation_exposure <- function(exposure, n) {

    stopifnot(
        is.numeric(exposure),
        length(exposure) == n,
        all(is.finite(exposure)),
        all(exposure > 0)
    )

    invisible(TRUE)
}


# Calculate Poisson deviance for individual claim counts
poisson_deviance <- function(observed, predicted) {

    validate_evaluation_inputs(observed, predicted)

    stopifnot(all(observed == floor(observed)))

    contribution <- numeric(length(observed))

    positive <- observed > 0

    contribution[positive] <-
        observed[positive] *
        log(observed[positive] / predicted[positive])

    pmax(
        2 * (contribution - observed + predicted),
        0
    )
}


# Calculate exposure-weighted frequency deviance
frequency_deviance <- function(
    observed_count,
    predicted_frequency,
    exposure
) {

    validate_evaluation_inputs(
        observed_count,
        predicted_frequency
    )

    validate_evaluation_exposure(
        exposure,
        length(observed_count)
    )

    predicted_count <- predicted_frequency * exposure

    sum(
        poisson_deviance(
            observed_count,
            predicted_count
        )
    ) / sum(exposure)
}


# Calculate Gamma deviance for individual claim amounts
gamma_deviance <- function(observed, predicted) {

    validate_evaluation_inputs(
        observed,
        predicted,
        positive_observed = TRUE
    )

    ratio <- observed / predicted

    pmax(
        2 * (ratio - 1 - log(ratio)),
        0
    )
}


# Calculate mean severity deviance
severity_deviance <- function(observed, predicted) {

    mean(
        gamma_deviance(observed, predicted)
    )
}


# Calculate Tweedie deviance for annual loss costs
tweedie_deviance <- function(
    observed,
    predicted,
    power = 1.5
) {

    validate_evaluation_inputs(
        observed,
        predicted
    )

    stopifnot(
        is.numeric(power),
        length(power) == 1L,
        is.finite(power),
        power > 1,
        power < 2
    )

    # Use a simplified expression for the primary power
    if (power == 1.5) {

        return(
            4 *
            (sqrt(observed) - sqrt(predicted))^2 /
            sqrt(predicted)
        )
    }

    contribution <- 2 * (
        observed^(2 - power) /
            ((1 - power) * (2 - power)) -

        observed * predicted^(1 - power) /
            (1 - power) +

        predicted^(2 - power) /
            (2 - power)
    )

    pmax(contribution, 0)
}


# Calculate exposure-weighted annual loss-cost deviance
loss_cost_deviance <- function(
    observed_loss,
    predicted_loss_cost,
    exposure,
    power = 1.5
) {

    validate_evaluation_inputs(
        observed_loss,
        predicted_loss_cost
    )

    validate_evaluation_exposure(
        exposure,
        length(observed_loss)
    )

    observed_loss_cost <- observed_loss / exposure

    contribution <- tweedie_deviance(
        observed_loss_cost,
        predicted_loss_cost,
        power
    )

    sum(exposure * contribution) /
        sum(exposure)
}


# Calculate the actual-to-expected loss ratio
actual_expected_ratio <- function(
    observed_loss,
    predicted_loss_cost,
    exposure
) {

    validate_evaluation_inputs(
        observed_loss,
        predicted_loss_cost
    )

    validate_evaluation_exposure(
        exposure,
        length(observed_loss)
    )

    sum(observed_loss) /
        sum(predicted_loss_cost * exposure)
}


# Calculate the relative improvement in deviance
relative_deviance_improvement <- function(
    baseline,
    challenger
) {

    stopifnot(
        is.numeric(baseline),
        is.numeric(challenger),
        length(baseline) == 1L,
        length(challenger) == 1L,
        is.finite(baseline),
        is.finite(challenger),
        baseline > 0,
        challenger >= 0
    )

    1 - challenger / baseline
}
