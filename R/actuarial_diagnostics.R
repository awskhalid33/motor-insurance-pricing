# Investigate the contributions of the frequency and severity models
analyse_actuarial_components <- function(
    selection,
    reference_cv,
    config
) {

    reference <- reference_cv$predictions

    actuarial <- selection$selected_cv$predictions

    stopifnot(
        identical(reference$IDpol, actuarial$IDpol),
        all(reference$Fold == actuarial$Fold),
        all(reference$ObservedLoss == actuarial$ObservedLoss)
    )

    # Recover the common fold-specific annual loading
    loading <- reference$AnnualRiskCost -
        reference$AnnualFrequency *
        reference$MeanSeverity

    stopifnot(
        all(loading >= -0.000001),
        isTRUE(all.equal(
            actuarial$AnnualRiskCost,
            actuarial$AnnualFrequency *
                actuarial$MeanSeverity + loading
        ))
    )

    predictions <- list(
        M0 = reference$AnnualRiskCost,

        FrequencyContribution =
            actuarial$AnnualFrequency *
            reference$MeanSeverity + loading,

        SeverityContribution =
            reference$AnnualFrequency *
            actuarial$MeanSeverity + loading,

        M1 = actuarial$AnnualRiskCost
    )

    baseline <- loss_cost_deviance(
        reference$ObservedLoss,
        predictions$M0,
        reference$Exposure,
        power = config$evaluation$tweedie_power
    )

    results <- lapply(names(predictions), function(name) {

        prediction <- predictions[[name]]

        deviance <- loss_cost_deviance(
            reference$ObservedLoss,
            prediction,
            reference$Exposure,
            power = config$evaluation$tweedie_power
        )

        data.frame(
            Model = name,
            TweedieDeviance = deviance,
            ImprovementOverM0 =
                relative_deviance_improvement(
                    baseline,
                    deviance
                ),
            ActualExpectedRatio = actual_expected_ratio(
                reference$ObservedLoss,
                prediction,
                reference$Exposure
            )
        )
    })

    do.call(rbind, results)
}


# Investigate calibration across the predefined risk groups
analyse_actuarial_calibration <- function(
    selection,
    reference_cv,
    training,
    config
) {

    reference <- reference_cv$predictions

    actuarial <- selection$selected_cv$predictions

    policies <- training$eligible

    stopifnot(
        identical(reference$IDpol, actuarial$IDpol),
        identical(policies$IDpol, actuarial$IDpol)
    )

    rating <- initial_rating_groups(policies)

    groups <- list(
        DriverAge = rating$DriverAge,
        VehiclePower = rating$VehiclePower,
        VehicleBrand = rating$VehicleBrand,
        PredictedRiskGroup = exposure_risk_groups(
            reference$AnnualRiskCost,
            reference$Exposure,
            groups = config$evaluation$risk_groups
        )
    )

    results <- lapply(names(groups), function(name) {

        table <- segment_calibration(
            reference$ObservedLoss,
            reference$ObservedCount,
            reference$Exposure,
            reference$AnnualRiskCost,
            actuarial$AnnualRiskCost,
            reference$AnnualFrequency,
            groups[[name]]
        )

        table$Factor <- name

        # Apply the predefined segment review criteria
        table$Credible <-
            table$Exposure >= 1000 &
            table$ExpectedBaselineClaims >= 100

        table$MaterialDeterioration <-
            table$Credible &
            (
                table$ChallengerAE < 0.90 |
                table$ChallengerAE > 1.10
            ) &
            table$CalibrationDeterioration > 0.05

        table
    })

    results <- do.call(rbind, results)

    rownames(results) <- NULL

    results
}


# Investigate the distribution of improvement across folds
analyse_actuarial_fold_influence <- function(selection) {

    results <- selection$selected_cv$folds

    reduction <- results$Exposure *
        (results$ReferenceDeviance -
            results$TweedieDeviance)

    results$ShareOfImprovement <- if (sum(reduction) != 0) {

        reduction / sum(reduction)

    } else {

        rep(NA_real_, nrow(results))
    }

    results$ImprovementWithoutFold <- vapply(
        results$Fold,
        function(fold) {

            retained <- results$Fold != fold

            baseline <- sum(
                results$ReferenceDeviance[retained] *
                results$Exposure[retained]
            )

            challenger <- sum(
                results$TweedieDeviance[retained] *
                results$Exposure[retained]
            )

            1 - challenger / baseline
        },
        numeric(1)
    )

    results
}


# Summarise the fitted actuarial models
summarise_actuarial_tariff <- function(
    model,
    training,
    config
) {

    frequency <- model$frequency_model

    severity <- model$severity_model

    dispersion_frequency <- sum(
        residuals(
            frequency,
            type = "pearson"
        )^2
    ) / df.residual(frequency)

    dispersion_severity <- sum(
        residuals(
            severity,
            type = "pearson"
        )^2
    ) / df.residual(severity)

    frequency_coefficients <- coef(
        summary(frequency)
    )

    severity_coefficients <- coef(
        summary(severity)
    )

    coefficients <- rbind(

        data.frame(
            Component = "Frequency",
            Term = rownames(frequency_coefficients),
            Estimate = frequency_coefficients[, 1],
            ModelStandardError =
                frequency_coefficients[, 2],
            ReviewStandardError =
                frequency_coefficients[, 2] *
                sqrt(dispersion_frequency)
        ),

        data.frame(
            Component = "Severity",
            Term = rownames(severity_coefficients),
            Estimate = severity_coefficients[, 1],
            ModelStandardError =
                severity_coefficients[, 2],
            ReviewStandardError =
                severity_coefficients[, 2]
        )
    )

    coefficients$Relativity <- exp(
        coefficients$Estimate
    )

    coefficients$LowerCI <- exp(
        coefficients$Estimate -
            qnorm(0.975) *
            coefficients$ReviewStandardError
    )

    coefficients$UpperCI <- exp(
        coefficients$Estimate +
            qnorm(0.975) *
            coefficients$ReviewStandardError
    )

    policies <- training$eligible

    claims <- training$severity

    predictions <- predict_actuarial_tariff(
        model,
        policies
    )

    claim_index <- match(
        claims$IDpol,
        predictions$IDpol
    )

    stopifnot(!anyNA(claim_index))

    metrics <- data.frame(
        Geography = model$geography,
        Transformation = model$transformation,
        FrequencyParameters = length(coef(frequency)),
        SeverityParameters = length(coef(severity)),
        FrequencyAIC = AIC(frequency),
        SeverityAIC = AIC(severity),
        FrequencyDispersion = dispersion_frequency,
        SeverityDispersion = dispersion_severity,
        FrequencyDeviance = frequency_deviance(
            policies$ModelCount,
            predictions$AnnualFrequency,
            policies$Exposure
        ),
        SeverityDeviance = severity_deviance(
            pmin(
                claims$ClaimAmount,
                model$threshold
            ),
            predictions$MeanSeverity[claim_index]
        ),
        TweedieDeviance = loss_cost_deviance(
            policies$ModelLoss,
            predictions$AnnualRiskCost,
            policies$Exposure,
            power = config$evaluation$tweedie_power
        ),
        ActualExpectedRatio = actual_expected_ratio(
            policies$ModelLoss,
            predictions$AnnualRiskCost,
            policies$Exposure
        )
    )

    list(
        coefficients = coefficients,
        metrics = metrics
    )
}
