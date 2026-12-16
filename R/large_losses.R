# Separate capped and excess claim amounts
decompose_claim_amounts <- function(amounts, threshold) {

    stopifnot(
        is.numeric(amounts),
        all(is.finite(amounts)),
        all(amounts > 0),
        is.numeric(threshold),
        length(threshold) == 1L,
        !is.na(threshold),
        threshold > 0
    )

    capped <- pmin(amounts, threshold)
    excess <- pmax(amounts - threshold, 0)

    stopifnot(
        isTRUE(all.equal(
            capped + excess,
            amounts
        ))
    )

    data.frame(
        OriginalAmount = amounts,
        CappedAmount = capped,
        ExcessAmount = excess
    )
}


# Estimate the large-loss treatment using training observations
fit_large_loss_treatment <- function(
    policies,
    severity,
    probability = 0.995
) {

    stopifnot(
        is.numeric(probability),
        length(probability) == 1L,
        is.finite(probability),
        probability > 0,
        probability <= 1,
        nrow(policies) > 0,
        nrow(severity) > 0,
        all(policies$Partition == "train"),
        all(severity$Partition == "train"),
        all(is.finite(policies$Exposure)),
        all(policies$Exposure > 0),
        all(is.finite(severity$ClaimAmount)),
        all(severity$ClaimAmount > 0),
        !anyDuplicated(policies$IDpol)
    )

    # Verify the relationship between policies and claim records
    index <- match(severity$IDpol, policies$IDpol)

    stopifnot(
        !anyNA(index),
        all(
            tabulate(index, nbins = nrow(policies)) ==
                policies$ModelCount
        ),
        isTRUE(all.equal(
            sum(policies$ModelLoss),
            sum(severity$ClaimAmount)
        ))
    )

    # A probability of one represents the uncapped treatment
    threshold <- if (probability == 1) {

        Inf

    } else {

        unname(quantile(
            severity$ClaimAmount,
            probs = probability,
            type = 7,
            names = FALSE
        ))
    }

    amounts <- decompose_claim_amounts(
        severity$ClaimAmount,
        threshold
    )

    exposure <- sum(policies$Exposure)
    claims <- nrow(severity)

    original_loss <- sum(amounts$OriginalAmount)
    capped_loss <- sum(amounts$CappedAmount)
    excess_loss <- sum(amounts$ExcessAmount)

    annual_frequency <- claims / exposure
    mean_capped_severity <- capped_loss / claims
    annual_loading <- excess_loss / exposure

    annual_loss_cost <- original_loss / exposure

    # Verify that capping preserves the total recorded loss
    stopifnot(
        isTRUE(all.equal(
            capped_loss + excess_loss,
            original_loss
        )),

        isTRUE(all.equal(
            annual_frequency * mean_capped_severity +
                annual_loading,
            annual_loss_cost
        ))
    )

    data.frame(
        Probability = probability,
        Threshold = threshold,
        Policies = nrow(policies),
        Exposure = exposure,
        Claims = claims,
        ClaimsAboveThreshold =
            sum(severity$ClaimAmount > threshold),
        OriginalLoss = original_loss,
        CappedLoss = capped_loss,
        ExcessLoss = excess_loss,
        ExcessLossProportion = excess_loss / original_loss,
        AnnualFrequency = annual_frequency,
        MeanOriginalSeverity = original_loss / claims,
        MeanCappedSeverity = mean_capped_severity,
        MeanExcessPerClaim = excess_loss / claims,
        AnnualLargeLossLoading = annual_loading,
        AnnualCappedLossCost = capped_loss / exposure,
        AnnualRecordedLossCost = annual_loss_cost
    )
}


# Estimate the large-loss treatments for the training population
analyse_large_losses <- function(training, probabilities) {

    probabilities <- sort(unique(unlist(probabilities)))

    stopifnot(
        length(probabilities) > 0,
        all(is.finite(probabilities)),
        all(probabilities > 0 & probabilities <= 1),
        all(training$eligible$Partition == "train"),
        all(training$severity$Partition == "train"),
        !anyNA(training$eligible$Fold),
        !anyNA(training$severity$Fold)
    )

    # Estimate the thresholds using all training observations
    full_training <- do.call(
        rbind,
        lapply(probabilities, function(probability) {

            fit_large_loss_treatment(
                training$eligible,
                training$severity,
                probability
            )
        })
    )

    # Recalculate the thresholds within each cross-validation fold
    folds <- sort(unique(training$eligible$Fold))

    stopifnot(
        length(folds) >= 2L,
        all(training$severity$Fold %in% folds)
    )

    fold_training <- lapply(folds, function(fold) {

        policies <- training$eligible[
            training$eligible$Fold != fold,
            ,
            drop = FALSE
        ]

        severity <- training$severity[
            training$severity$Fold != fold,
            ,
            drop = FALSE
        ]

        results <- do.call(
            rbind,
            lapply(probabilities, function(probability) {

                fit_large_loss_treatment(
                    policies,
                    severity,
                    probability
                )
            })
        )

        data.frame(
            AssessmentFold = fold,
            results
        )
    })

    list(
        full_training = full_training,
        fold_training = do.call(rbind, fold_training)
    )
}
