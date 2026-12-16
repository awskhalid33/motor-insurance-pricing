# Compare model calibration within specified risk segments
segment_calibration <- function(
    observed_loss,
    observed_count,
    exposure,
    baseline_prediction,
    challenger_prediction,
    baseline_frequency,
    segment
) {

    validate_evaluation_inputs(
        observed_loss,
        baseline_prediction
    )

    validate_evaluation_inputs(
        observed_loss,
        challenger_prediction
    )

    validate_evaluation_inputs(
        observed_count,
        baseline_frequency
    )

    n <- length(observed_loss)

    validate_evaluation_exposure(exposure, n)

    stopifnot(
        length(observed_count) == n,
        length(segment) == n,
        all(observed_count == floor(observed_count)),
        !anyNA(segment)
    )

    groups <- split(
        seq_len(n),
        as.character(segment)
    )

    rows <- lapply(names(groups), function(level) {

        index <- groups[[level]]

        actual <- sum(observed_loss[index])

        baseline <- sum(
            exposure[index] *
                baseline_prediction[index]
        )

        challenger <- sum(
            exposure[index] *
                challenger_prediction[index]
        )

        baseline_ae <- actual / baseline
        challenger_ae <- actual / challenger

        data.frame(
            Segment = level,
            Policies = length(index),
            Exposure = sum(exposure[index]),
            ObservedClaims = sum(observed_count[index]),
            ExpectedBaselineClaims = sum(
                exposure[index] *
                    baseline_frequency[index]
            ),
            ActualLoss = actual,
            ExpectedBaselineLoss = baseline,
            ExpectedChallengerLoss = challenger,
            BaselineAE = baseline_ae,
            ChallengerAE = challenger_ae,
            CalibrationDeterioration =
                abs(challenger_ae - 1) -
                abs(baseline_ae - 1)
        )
    })

    result <- do.call(rbind, rows)

    rownames(result) <- NULL

    result
}


# Construct approximately exposure-balanced ordered risk groups
exposure_risk_groups <- function(score, exposure, groups = 10L) {

    stopifnot(
        is.numeric(score),
        length(score) > 0,
        all(is.finite(score)),
        is_numeric_scalar(groups),
        groups >= 2,
        groups == floor(groups)
    )

    validate_evaluation_exposure(
        exposure,
        length(score)
    )

    # Sort the policies by their risk scores
    index <- order(score)

    sorted_score <- score[index]
    sorted_exposure <- exposure[index]

    # Retain identical scores within the same group
    blocks <- rle(sorted_score)

    block_index <- rep(
        seq_along(blocks$lengths),
        blocks$lengths
    )

    block_exposure <- as.numeric(rowsum(
        matrix(sorted_exposure, ncol = 1),
        block_index,
        reorder = FALSE
    ))

    midpoint <- (
        cumsum(block_exposure) -
        block_exposure / 2
    ) / sum(block_exposure)

    block_group <- pmin(
        groups,
        floor(groups * midpoint) + 1L
    )

    result <- integer(length(score))

    result[index] <- rep(
        as.integer(block_group),
        blocks$lengths
    )

    result
}


# Compare calibration across the relative tariff risk groups
double_lift_table <- function(
    observed_loss,
    observed_count,
    exposure,
    baseline_prediction,
    challenger_prediction,
    baseline_frequency,
    groups = 10L
) {

    validate_evaluation_inputs(
        observed_loss,
        baseline_prediction
    )

    validate_evaluation_inputs(
        observed_loss,
        challenger_prediction
    )

    # Rank policies by the challenger-to-baseline premium ratio
    relative_risk <-
        challenger_prediction / baseline_prediction

    risk_group <- exposure_risk_groups(
        relative_risk,
        exposure,
        groups
    )

    table <- segment_calibration(
        observed_loss,
        observed_count,
        exposure,
        baseline_prediction,
        challenger_prediction,
        baseline_frequency,
        risk_group
    )

    table$Segment <- as.integer(table$Segment)

    table <- table[
        order(table$Segment),
        ,
        drop = FALSE
    ]

    table$ObservedAnnualLossCost <-
        table$ActualLoss / table$Exposure

    table$BaselineAnnualLossCost <-
        table$ExpectedBaselineLoss / table$Exposure

    table$ChallengerAnnualLossCost <-
        table$ExpectedChallengerLoss / table$Exposure

    table$RelativePredictedLossCost <-
        table$ExpectedChallengerLoss /
        table$ExpectedBaselineLoss

    rownames(table) <- NULL

    table
}
