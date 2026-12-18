# Compare alternative treatments of large claim amounts
analyse_actuarial_sensitivity <- function(
    training,
    config,
    selection,
    large_losses
) {

    policies <- training$eligible
    claims <- training$severity

    preferred <- selection$preferred

    stopifnot(nrow(preferred) == 1L)

    folds <- seq_len(config$cross_validation$folds)

    probabilities <- unique(c(
        config$large_losses$primary_quantile,
        config$large_losses$sensitivity_quantiles
    ))

    power <- config$evaluation$tweedie_power

    claim_index <- match(claims$IDpol, policies$IDpol)

    stopifnot(
        !anyNA(claim_index),
        !anyDuplicated(policies$IDpol),
        all(claims$Fold == policies$Fold[claim_index]),
        setequal(unique(policies$Fold), folds)
    )

    overall_results <- list()
    fold_results <- list()
    segment_results <- list()

    groups <- list(
        Under25 = policies$DrivAge < 25,
        Power8to9 = policies$VehPower %in% c(8, 9),
        BrandB11 = policies$VehBrand == "B11",
        BrandB12 = policies$VehBrand == "B12"
    )

    for (probability in probabilities) {

        methods <- if (probability == 1) {
            "constant"
        } else {
            c("constant", "frequency_linked")
        }

        reference_cost <- matrix(
            NA_real_,
            nrow = nrow(policies),
            ncol = length(methods),
            dimnames = list(NULL, methods)
        )

        actuarial_cost <- reference_cost

        for (fold in folds) {

            fitting_index <- policies$Fold != fold
            assessment_index <- policies$Fold == fold

            fitting <- policies[
                fitting_index,
                ,
                drop = FALSE
            ]

            assessment <- policies[
                assessment_index,
                ,
                drop = FALSE
            ]

            fitting_claims <- claims[
                claims$Fold != fold,
                ,
                drop = FALSE
            ]

            specification <- large_losses$fold_training[
                large_losses$fold_training$AssessmentFold ==
                    fold &
                large_losses$fold_training$Probability ==
                    probability,
                ,
                drop = FALSE
            ]

            stopifnot(nrow(specification) == 1L)

            threshold <- specification$Threshold

            expected_threshold <- if (probability == 1) {
                Inf
            } else {
                as.numeric(quantile(
                    fitting_claims$ClaimAmount,
                    probability,
                    type = 7
                ))
            }

            stopifnot(
                isTRUE(all.equal(
                    threshold,
                    expected_threshold
                ))
            )

            # Fit both models using identical assumptions
            reference <- fit_reference_tariff(
                fitting,
                fitting_claims,
                threshold
            )

            actuarial <- fit_actuarial_tariff(
                fitting,
                fitting_claims,
                threshold,
                preferred$Geography,
                preferred$Transformation
            )

            for (method in methods) {

                prediction_m0 <- predict_reference_tariff(
                    reference,
                    assessment,
                    method
                )

                prediction_m1 <- predict_actuarial_tariff(
                    actuarial,
                    assessment,
                    method
                )

                stopifnot(
                    identical(
                        prediction_m0$IDpol,
                        assessment$IDpol
                    ),
                    identical(
                        prediction_m1$IDpol,
                        assessment$IDpol
                    )
                )

                reference_cost[assessment_index, method] <-
                    prediction_m0$AnnualRiskCost

                actuarial_cost[assessment_index, method] <-
                    prediction_m1$AnnualRiskCost
            }

            rm(reference, actuarial)

            invisible(gc())
        }

        stopifnot(
            all(is.finite(reference_cost)),
            all(is.finite(actuarial_cost)),
            all(reference_cost > 0),
            all(actuarial_cost > 0)
        )

        for (method in methods) {

            label <- if (probability == 1) {
                "uncapped"
            } else {
                method
            }

            key <- paste(probability, label, sep = "_")

            m0 <- reference_cost[, method]
            m1 <- actuarial_cost[, method]

            # Evaluate the original uncapped recorded losses
            calculate_metrics <- function(index) {

                observed <- policies$ModelLoss[index]
                exposure <- policies$Exposure[index]

                baseline <- loss_cost_deviance(
                    observed,
                    m0[index],
                    exposure,
                    power = power
                )

                challenger <- loss_cost_deviance(
                    observed,
                    m1[index],
                    exposure,
                    power = power
                )

                data.frame(
                    Probability = probability,
                    Method = label,
                    Policies = sum(index),
                    Exposure = sum(exposure),
                    M0Deviance = baseline,
                    M1Deviance = challenger,
                    ImprovementOverM0 =
                        relative_deviance_improvement(
                            baseline,
                            challenger
                        ),
                    M0AE = actual_expected_ratio(
                        observed,
                        m0[index],
                        exposure
                    ),
                    M1AE = actual_expected_ratio(
                        observed,
                        m1[index],
                        exposure
                    )
                )
            }

            overall_results[[key]] <- calculate_metrics(
                rep(TRUE, nrow(policies))
            )

            fold_results[[key]] <- do.call(
                rbind,
                lapply(folds, function(fold) {

                    result <- calculate_metrics(
                        policies$Fold == fold
                    )

                    result$Fold <- fold

                    result
                })
            )

            segment_results[[key]] <- do.call(
                rbind,
                lapply(names(groups), function(name) {

                    result <- calculate_metrics(
                        groups[[name]]
                    )

                    result$Segment <- name

                    result
                })
            )

            # Confirm that the primary predictions are reproduced
            if (
                probability ==
                    config$large_losses$primary_quantile &&
                method == "constant"
            ) {

                original <- selection$selected_cv$predictions

                stopifnot(
                    identical(original$IDpol, policies$IDpol),
                    isTRUE(all.equal(
                        m1,
                        original$AnnualRiskCost,
                        check.attributes = FALSE
                    )),
                    isTRUE(all.equal(
                        m0,
                        original$ReferenceCost,
                        check.attributes = FALSE
                    ))
                )
            }
        }
    }

    list(
        overall = do.call(rbind, overall_results),
        folds = do.call(rbind, fold_results),
        segments = do.call(rbind, segment_results)
    )
}
