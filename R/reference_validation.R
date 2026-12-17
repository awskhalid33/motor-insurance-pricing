# Evaluate M0 using the frozen training cross-validation folds
cross_validate_reference_tariff <- function(
    training,
    config,
    large_losses
) {

    policies <- training$eligible
    severity <- training$severity

    folds <- seq_len(config$cross_validation$folds)

    probability <- config$large_losses$primary_quantile

    power <- config$evaluation$tweedie_power

    claim_index <- match(
        severity$IDpol,
        policies$IDpol
    )

    stopifnot(
        !anyNA(claim_index),
        !anyNA(policies$Fold),
        !anyNA(severity$Fold),
        setequal(unique(policies$Fold), folds),
        all(severity$Fold == policies$Fold[claim_index])
    )

    prediction_results <- vector("list", length(folds))

    fold_results <- vector("list", length(folds))

    for (fold in folds) {

        # Separate fitting and assessment observations
        fitting <- policies[
            policies$Fold != fold,
            ,
            drop = FALSE
        ]

        assessment <- policies[
            policies$Fold == fold,
            ,
            drop = FALSE
        ]

        fitting_claims <- severity[
            severity$Fold != fold,
            ,
            drop = FALSE
        ]

        assessment_claims <- severity[
            severity$Fold == fold,
            ,
            drop = FALSE
        ]

        stopifnot(
            length(intersect(
                fitting$IDpol,
                assessment$IDpol
            )) == 0
        )

        # Obtain the previously established fold threshold
        specification <- large_losses$fold_training[
            large_losses$fold_training$AssessmentFold == fold &
                large_losses$fold_training$Probability == probability,
            ,
            drop = FALSE
        ]

        stopifnot(nrow(specification) == 1L)

        threshold <- specification$Threshold

        # Independently verify the fold-training threshold
        expected_threshold <- if (probability == 1) {
            Inf
        } else {
            as.numeric(quantile(
                fitting_claims$ClaimAmount,
                probs = probability,
                type = 7
            ))
        }

        stopifnot(
            isTRUE(all.equal(
                threshold,
                expected_threshold
            ))
        )

        model <- fit_reference_tariff(
            fitting,
            fitting_claims,
            threshold
        )

        predictions <- predict_reference_tariff(
            model,
            assessment
        )

        stopifnot(
            identical(
                predictions$IDpol,
                assessment$IDpol
            )
        )

        # Estimate the constant benchmark using fitting data
        constant_risk <- sum(fitting$ModelLoss) /
            sum(fitting$Exposure)

        predictions$Fold <- fold

        predictions$ObservedCount <- assessment$ModelCount

        predictions$ObservedLoss <- assessment$ModelLoss

        predictions$ConstantBenchmark <- constant_risk

        reference_deviance <- loss_cost_deviance(
            predictions$ObservedLoss,
            predictions$AnnualRiskCost,
            predictions$Exposure,
            power = power
        )

        benchmark_deviance <- loss_cost_deviance(
            predictions$ObservedLoss,
            predictions$ConstantBenchmark,
            predictions$Exposure,
            power = power
        )

        fold_results[[fold]] <- data.frame(
            Fold = fold,
            TrainingPolicies = nrow(fitting),
            AssessmentPolicies = nrow(assessment),
            AssessmentExposure = sum(assessment$Exposure),
            AssessmentClaims = nrow(assessment_claims),
            Threshold = threshold,
            FrequencyDeviance = frequency_deviance(
                predictions$ObservedCount,
                predictions$AnnualFrequency,
                predictions$Exposure
            ),
            SeverityDeviance = severity_deviance(
                pmin(
                    assessment_claims$ClaimAmount,
                    threshold
                ),
                rep(
                    model$mean_severity,
                    nrow(assessment_claims)
                )
            ),
            TweedieDeviance = reference_deviance,
            ConstantDeviance = benchmark_deviance,
            RelativeImprovement =
                relative_deviance_improvement(
                    benchmark_deviance,
                    reference_deviance
                ),
            ActualExpectedRatio = actual_expected_ratio(
                predictions$ObservedLoss,
                predictions$AnnualRiskCost,
                predictions$Exposure
            )
        )

        prediction_results[[fold]] <- predictions
    }

    predictions <- do.call(rbind, prediction_results)

    fold_metrics <- do.call(rbind, fold_results)

    # Restore the original training policy order
    predictions <- predictions[
        match(policies$IDpol, predictions$IDpol),
        ,
        drop = FALSE
    ]

    rownames(predictions) <- NULL

    stopifnot(
        nrow(predictions) == nrow(policies),
        !anyDuplicated(predictions$IDpol),
        identical(predictions$IDpol, policies$IDpol),
        all(predictions$Fold == policies$Fold)
    )

    # Calculate the combined out-of-fold metrics
    reference_deviance <- loss_cost_deviance(
        predictions$ObservedLoss,
        predictions$AnnualRiskCost,
        predictions$Exposure,
        power = power
    )

    benchmark_deviance <- loss_cost_deviance(
        predictions$ObservedLoss,
        predictions$ConstantBenchmark,
        predictions$Exposure,
        power = power
    )

    overall <- data.frame(
        Policies = nrow(predictions),

        Exposure = sum(predictions$Exposure),

        FrequencyDeviance = frequency_deviance(
            predictions$ObservedCount,
            predictions$AnnualFrequency,
            predictions$Exposure
        ),

        SeverityDeviance = weighted.mean(
            fold_metrics$SeverityDeviance,
            fold_metrics$AssessmentClaims
        ),

        TweedieDeviance = reference_deviance,

        ConstantDeviance = benchmark_deviance,

        RelativeImprovement =
            relative_deviance_improvement(
                benchmark_deviance,
                reference_deviance
            ),

        ActualExpectedRatio = actual_expected_ratio(
            predictions$ObservedLoss,
            predictions$AnnualRiskCost,
            predictions$Exposure
        )
    )

    list(
        predictions = predictions,
        folds = fold_metrics,
        overall = overall
    )
}
