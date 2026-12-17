# Summarise the fitted reference tariff
summarise_reference_tariff <- function(
    model,
    training,
    config
) {

    policies <- training$eligible
    severity <- training$severity

    predictions <- predict_reference_tariff(
        model,
        policies
    )

    coefficients <- coef(
        summary(model$frequency_model)
    )

    relativities <- data.frame(
        Term = rownames(coefficients),
        Estimate = coefficients[, 1],
        StandardError = coefficients[, 2],
        Relativity = exp(coefficients[, 1])
    )

    # Nominal Poisson confidence intervals
    relativities$LowerCI <- exp(
        relativities$Estimate -
            qnorm(0.975) * relativities$StandardError
    )

    relativities$UpperCI <- exp(
        relativities$Estimate +
            qnorm(0.975) * relativities$StandardError
    )

    dispersion <- sum(
        residuals(
            model$frequency_model,
            type = "pearson"
        )^2
    ) / df.residual(model$frequency_model)

    power <- config$evaluation$tweedie_power

    constant <- sum(policies$ModelLoss) /
        sum(policies$Exposure)

    deviance <- loss_cost_deviance(
        policies$ModelLoss,
        predictions$AnnualRiskCost,
        policies$Exposure,
        power = power
    )

    benchmark <- loss_cost_deviance(
        policies$ModelLoss,
        rep(constant, nrow(policies)),
        policies$Exposure,
        power = power
    )

    metrics <- data.frame(
        Policies = nrow(policies),
        Exposure = sum(policies$Exposure),
        RecordedClaims = sum(policies$ModelCount),
        ExpectedClaims = sum(predictions$ExpectedClaims),
        RecordedLoss = sum(policies$ModelLoss),
        ExpectedLoss = sum(predictions$ExpectedLoss),
        Dispersion = dispersion,
        AIC = AIC(model$frequency_model),
        MeanCappedSeverity = model$mean_severity,
        AnnualLoading = model$loading$annual_loading,
        FrequencyDeviance = frequency_deviance(
            policies$ModelCount,
            predictions$AnnualFrequency,
            policies$Exposure
        ),
        SeverityDeviance = severity_deviance(
            pmin(
                severity$ClaimAmount,
                model$threshold
            ),
            rep(model$mean_severity, nrow(severity))
        ),
        TweedieDeviance = deviance,
        ConstantDeviance = benchmark,
        RelativeImprovement =
            relative_deviance_improvement(
                benchmark,
                deviance
            ),
        ActualExpectedRatio = actual_expected_ratio(
            policies$ModelLoss,
            predictions$AnnualRiskCost,
            policies$Exposure
        )
    )

    list(
        coefficients = relativities,
        metrics = metrics
    )
}


# Investigate the concentration of improvement across folds
summarise_reference_fold_influence <- function(
    cross_validation,
    training
) {

    results <- cross_validation$folds

    severity <- training$severity

    results$WeightedDevianceReduction <-
        results$AssessmentExposure *
        (results$ConstantDeviance -
            results$TweedieDeviance)

    total <- sum(results$WeightedDevianceReduction)

    results$ShareOfImprovement <- if (total != 0) {

        results$WeightedDevianceReduction / total

    } else {

        rep(NA_real_, nrow(results))
    }

    results$LargestObservedClaim <- vapply(
        results$Fold,
        function(fold) {

            max(
                severity$ClaimAmount[
                    severity$Fold == fold
                ]
            )
        },
        numeric(1)
    )

    results$AssessmentExcessLossProportion <- vapply(
        seq_len(nrow(results)),
        function(i) {

            amounts <- severity$ClaimAmount[
                severity$Fold == results$Fold[i]
            ]

            sum(
                pmax(amounts - results$Threshold[i], 0)
            ) / sum(amounts)
        },
        numeric(1)
    )

    # Diagnostic comparison when omitting each fold
    results$ImprovementWithoutFold <- vapply(
        results$Fold,
        function(fold) {

            retained <- results$Fold != fold

            baseline <- sum(
                results$ConstantDeviance[retained] *
                    results$AssessmentExposure[retained]
            )

            reference <- sum(
                results$TweedieDeviance[retained] *
                    results$AssessmentExposure[retained]
            )

            1 - reference / baseline
        },
        numeric(1)
    )

    results
}


# Export the aggregate risk-factor experience
export_training_rating_factors <- function(
    results,
    output_dir
) {

    dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
    )

    path <- file.path(
        output_dir,
        "training_rating_factors.csv"
    )

    write.csv(results, path, row.names = FALSE)

    path
}


# Export the reference tariff results
export_reference_results <- function(
    summary,
    cross_validation,
    training,
    output_dir
) {

    tables <- list(
        reference_coefficients = summary$coefficients,
        reference_training_metrics = summary$metrics,
        reference_cv_folds = cross_validation$folds,
        reference_cv_overall = cross_validation$overall,
        reference_cv_influence =
            summarise_reference_fold_influence(
                cross_validation,
                training
            )
    )

    dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
    )

    paths <- file.path(
        output_dir,
        paste0(names(tables), ".csv")
    )

    for (i in seq_along(tables)) {

        write.csv(
            tables[[i]],
            paths[i],
            row.names = FALSE
        )
    }

    stopifnot(all(file.exists(paths)))

    paths
}


# Plot the training experience for a selected risk characteristic
plot_rating_experience <- function(
    results,
    factor_name,
    factor_label,
    path
) {

    data <- results[
        results$Factor == factor_name,
        ,
        drop = FALSE
    ]

    stopifnot(nrow(data) > 0)

    labels <- sub(
        " and above",
        "+",
        data$Level,
        fixed = TRUE
    )

    png(
        filename = path,
        width = 2000,
        height = 1000,
        res = 160
    )

    on.exit(dev.off(), add = TRUE)

    par(
        mfrow = c(1, 2),
        mar = c(5, 5, 4, 1),
        bg = "white"
    )

    frequency <- 100 * data$AnnualFrequency

    barplot(
        frequency,
        names.arg = labels,
        col = "#365B79",
        border = NA,
        las = 1,
        cex.names = 0.85,
        ylim = c(0, max(frequency) * 1.15),
        main = "Observed claim frequency",
        xlab = factor_label,
        ylab = "Claims per 100 policy-years"
    )

    components <- rbind(
        data$CappedAnnualLossCost,
        data$AnnualLossCost -
            data$CappedAnnualLossCost
    )

    barplot(
        components,
        names.arg = labels,
        col = c("#365B79", "#C58C42"),
        border = NA,
        las = 1,
        cex.names = 0.85,
        ylim = c(0, max(data$AnnualLossCost) * 1.30),
        main = "Observed annual loss cost",
        xlab = factor_label,
        ylab = "EUR per policy-year"
    )

    legend(
        "topright",
        legend = c("Capped losses", "Excess losses"),
        fill = c("#365B79", "#C58C42"),
        border = NA,
        bty = "n",
        cex = 0.8
    )

    invisible(path)
}


# Generate the training experience figures
export_training_rating_figures <- function(
    results,
    output_dir
) {

    dir.create(
        output_dir,
        recursive = TRUE,
        showWarnings = FALSE
    )

    paths <- file.path(
        output_dir,
        c(
            "training_driver_age_experience.png",
            "training_vehicle_power_experience.png"
        )
    )

    plot_rating_experience(
        results,
        "DriverAge",
        "Driver age",
        paths[1]
    )

    plot_rating_experience(
        results,
        "VehiclePower",
        "Vehicle power",
        paths[2]
    )

    stopifnot(all(file.exists(paths)))

    paths
}
