# Evaluate the actuarial tariff using the frozen training folds
cross_validate_actuarial_tariff <- function(
    training,
    config,
    large_losses,
    reference_cv,
    geography,
    transformation
) {

    policies <- training$eligible
    severity <- training$severity

    folds <- seq_len(config$cross_validation$folds)

    probability <- config$large_losses$primary_quantile

    power <- config$evaluation$tweedie_power

    reference <- reference_cv$predictions

    stopifnot(
        identical(reference$IDpol, policies$IDpol),
        all(reference$Fold == policies$Fold),
        all(reference$Exposure == policies$Exposure),
        all(reference$ObservedLoss == policies$ModelLoss)
    )

    predictions <- vector("list", length(folds))
    metrics <- vector("list", length(folds))

    for (fold in folds) {

        fitting_index <- policies$Fold != fold

        assessment_index <- !fitting_index

        fitting <- policies[fitting_index, , drop = FALSE]

        assessment <- policies[
            assessment_index,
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

        specification <- large_losses$fold_training[
            large_losses$fold_training$AssessmentFold == fold &
                large_losses$fold_training$Probability == probability,
            ,
            drop = FALSE
        ]

        stopifnot(nrow(specification) == 1L)

        expected_threshold <- if (probability == 1) {
            Inf
        } else {
            as.numeric(quantile(
                fitting_claims$ClaimAmount,
                probability,
                type = 7
            ))
        }

        stopifnot(isTRUE(all.equal(
            specification$Threshold,
            expected_threshold
        )))

        model <- fit_actuarial_tariff(
            fitting,
            fitting_claims,
            specification$Threshold,
            geography,
            transformation
        )

        predicted <- predict_actuarial_tariff(
            model,
            assessment
        )

        stopifnot(
            identical(predicted$IDpol, assessment$IDpol)
        )

        claim_index <- match(
            assessment_claims$IDpol,
            assessment$IDpol
        )

        stopifnot(!anyNA(claim_index))

        predicted$Fold <- fold

        predicted$ObservedCount <- assessment$ModelCount

        predicted$ObservedLoss <- assessment$ModelLoss

        predicted$ReferenceCost <-
            reference$AnnualRiskCost[assessment_index]

        deviance <- loss_cost_deviance(
            predicted$ObservedLoss,
            predicted$AnnualRiskCost,
            predicted$Exposure,
            power = power
        )

        reference_deviance <- loss_cost_deviance(
            predicted$ObservedLoss,
            predicted$ReferenceCost,
            predicted$Exposure,
            power = power
        )

        metrics[[fold]] <- data.frame(
            Fold = fold,

            Policies = nrow(assessment),

            Exposure = sum(assessment$Exposure),

            Claims = nrow(assessment_claims),

            BoundaryRestrictions = sum(
                spline_boundary_flags(
                    assessment,
                    model$spline_specification
                )
            ),

            FrequencyDeviance = frequency_deviance(
                predicted$ObservedCount,
                predicted$AnnualFrequency,
                predicted$Exposure
            ),

            SeverityDeviance = severity_deviance(
                pmin(
                    assessment_claims$ClaimAmount,
                    model$threshold
                ),
                predicted$MeanSeverity[claim_index]
            ),

            ReferenceDeviance = reference_deviance,

            TweedieDeviance = deviance,

            ImprovementOverM0 =
                relative_deviance_improvement(
                    reference_deviance,
                    deviance
                ),

            ActualExpectedRatio = actual_expected_ratio(
                predicted$ObservedLoss,
                predicted$AnnualRiskCost,
                predicted$Exposure
            )
        )

        predictions[[fold]] <- predicted

        rm(model)

        invisible(gc())
    }

    predictions <- do.call(rbind, predictions)

    fold_metrics <- do.call(rbind, metrics)

    predictions <- predictions[
        match(policies$IDpol, predictions$IDpol),
        ,
        drop = FALSE
    ]

    rownames(predictions) <- NULL

    stopifnot(
        nrow(predictions) == nrow(policies),
        !anyDuplicated(predictions$IDpol),
        identical(predictions$IDpol, policies$IDpol)
    )

    deviance <- loss_cost_deviance(
        predictions$ObservedLoss,
        predictions$AnnualRiskCost,
        predictions$Exposure,
        power = power
    )

    reference_deviance <- loss_cost_deviance(
        predictions$ObservedLoss,
        predictions$ReferenceCost,
        predictions$Exposure,
        power = power
    )

    overall <- data.frame(
        Geography = geography,

        Transformation = transformation,

        Policies = nrow(predictions),

        BoundaryRestrictions =
            sum(fold_metrics$BoundaryRestrictions),

        FrequencyDeviance = frequency_deviance(
            predictions$ObservedCount,
            predictions$AnnualFrequency,
            predictions$Exposure
        ),

        SeverityDeviance = weighted.mean(
            fold_metrics$SeverityDeviance,
            fold_metrics$Claims
        ),

        ReferenceDeviance = reference_deviance,

        TweedieDeviance = deviance,

        ImprovementOverM0 =
            relative_deviance_improvement(
                reference_deviance,
                deviance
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
