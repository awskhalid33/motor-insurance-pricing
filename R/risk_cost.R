# Estimate alternative allocations of the excess claim losses
fit_excess_loading <- function(
    frequency,
    exposure,
    excess_loss
) {

    stopifnot(
        is.numeric(frequency),
        is.numeric(exposure),
        length(frequency) > 0,
        length(frequency) == length(exposure),
        all(is.finite(frequency)),
        all(is.finite(exposure)),
        all(frequency > 0),
        all(exposure > 0),
        is.numeric(excess_loss),
        length(excess_loss) == 1L,
        is.finite(excess_loss),
        excess_loss >= 0
    )

    total_exposure <- sum(exposure)

    expected_claims <- sum(
        frequency * exposure
    )

    stopifnot(
        is.finite(total_exposure),
        is.finite(expected_claims),
        expected_claims > 0
    )

    list(
        annual_loading = excess_loss / total_exposure,
        excess_per_predicted_claim =
            excess_loss / expected_claims,
        training_exposure = total_exposure,
        expected_claims = expected_claims,
        excess_loss = excess_loss
    )
}


# Combine the frequency and severity predictions
combine_annual_loss_cost <- function(
    frequency,
    severity,
    loading,
    method = c("constant", "frequency_linked")
) {

    method <- match.arg(method)

    stopifnot(
        is.numeric(frequency),
        is.numeric(severity),
        length(frequency) > 0,
        length(frequency) == length(severity),
        all(is.finite(frequency)),
        all(is.finite(severity)),
        all(frequency > 0),
        all(severity > 0)
    )

    # Allocate the excess losses using the selected method
    if (method == "constant") {

        amount <- loading$annual_loading

        stopifnot(
            is.numeric(amount),
            length(amount) == 1L,
            is.finite(amount),
            amount >= 0
        )

        risk_cost <- frequency * severity + amount

    } else {

        amount <- loading$excess_per_predicted_claim

        stopifnot(
            is.numeric(amount),
            length(amount) == 1L,
            is.finite(amount),
            amount >= 0
        )

        risk_cost <- frequency * (severity + amount)
    }

    stopifnot(
        all(is.finite(risk_cost)),
        all(risk_cost > 0)
    )

    risk_cost
}
