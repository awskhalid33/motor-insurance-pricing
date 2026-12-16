# Calculate the standardised mean difference
standardised_mean_difference <- function(x, excluded) {

    stopifnot(
        is.numeric(x),
        is.logical(excluded),
        length(x) == length(excluded),
        all(is.finite(x)),
        !anyNA(excluded),
        sum(excluded) >= 2,
        sum(!excluded) >= 2
    )

    x_q <- x[excluded]
    x_e <- x[!excluded]

    difference <- mean(x_q) - mean(x_e)

    pooled_sd <- sqrt(
        (var(x_q) + var(x_e)) / 2
    )

    if (pooled_sd == 0) {

        return(
            if (difference == 0) 0 else NA_real_
        )
    }

    difference / pooled_sd
}


# Compare numerical policy characteristics
compare_numeric_characteristics <- function(
    data,
    excluded,
    variables
) {

    rows <- lapply(variables, function(variable) {

        x <- data[[variable]]

        smd <- standardised_mean_difference(
            x,
            excluded
        )

        data.frame(
            Variable = variable,
            ExcludedMean = mean(x[excluded]),
            RetainedMean = mean(x[!excluded]),
            ExcludedSD = sd(x[excluded]),
            RetainedSD = sd(x[!excluded]),
            SMD = smd,
            AbsoluteSMD = abs(smd)
        )
    })

    result <- do.call(rbind, rows)

    result[
        order(result$AbsoluteSMD, decreasing = TRUE),
        ,
        drop = FALSE
    ]
}


# Examine exclusion rates for categorical risk characteristics
compare_categorical_characteristics <- function(
    data,
    excluded,
    variables
) {

    stopifnot(
        is.logical(excluded),
        length(excluded) == nrow(data),
        !anyNA(excluded),
        all(is.finite(data$Exposure)),
        all(data$Exposure > 0)
    )

    rows <- lapply(variables, function(variable) {

        x <- as.character(data[[variable]])

        stopifnot(!anyNA(x))

        groups <- split(
            seq_len(nrow(data)),
            x
        )

        results <- lapply(names(groups), function(level) {

            index <- groups[[level]]

            n <- length(index)

            n_excluded <- sum(excluded[index])

            exposure <- sum(data$Exposure[index])

            excluded_exposure <- sum(
                data$Exposure[index][excluded[index]]
            )

            data.frame(
                Variable = variable,
                Level = level,
                Policies = n,
                ExcludedPolicies = n_excluded,
                ExclusionRate = n_excluded / n,
                Exposure = exposure,
                ExcludedExposure = excluded_exposure,
                ExposureExclusionRate =
                    excluded_exposure / exposure
            )
        })

        do.call(rbind, results)
    })

    do.call(rbind, rows)
}


# Calculate ROC-AUC using the ranks of predicted probabilities
binary_auc <- function(outcome, probability) {

    stopifnot(
        length(outcome) == length(probability),
        all(outcome %in% c(0, 1)),
        all(is.finite(probability)),
        all(probability >= 0 & probability <= 1)
    )

    n_positive <- sum(outcome == 1)
    n_negative <- sum(outcome == 0)

    if (n_positive == 0 || n_negative == 0) {
        stop("Both outcome classes are required.")
    }

    ranks <- rank(
        probability,
        ties.method = "average"
    )

    (
        sum(ranks[outcome == 1]) -
        n_positive * (n_positive + 1) / 2
    ) / (n_positive * n_negative)
}


# Investigate severity availability using training-only folds
severity_availability_diagnostic <- function(positive) {

    stopifnot(
        all(positive$Partition == "train"),
        all(positive$ClaimNb > 0),
        !anyNA(positive$Fold),
        all(positive$Exposure > 0),
        all(positive$Density >= 0)
    )

    positive$MissingSeverity <-
        as.integer(positive$RecordedCount == 0)

    # Use numerical policy characteristics for the diagnostic
    formula <- MissingSeverity ~
        log(Exposure) +
        DrivAge +
        VehAge +
        VehPower +
        BonusMalus +
        log1p(Density)

    folds <- sort(unique(positive$Fold))

    stopifnot(length(folds) >= 2)

    probability <- rep(NA_real_, nrow(positive))
    benchmark <- rep(NA_real_, nrow(positive))

    fold_results <- vector("list", length(folds))

    for (i in seq_along(folds)) {

        assessment <- positive$Fold == folds[i]

        fit_data <- positive[
            !assessment,
            ,
            drop = FALSE
        ]

        assessment_data <- positive[
            assessment,
            ,
            drop = FALSE
        ]

        stopifnot(
            length(unique(fit_data$MissingSeverity)) == 2,
            length(unique(assessment_data$MissingSeverity)) == 2
        )

        model <- glm(
            formula,
            data = fit_data,
            family = binomial(link = "logit"),
            na.action = na.fail
        )

        if (!isTRUE(model$converged)) {
            stop("Availability diagnostic did not converge.")
        }

        probability[assessment] <- predict(
            model,
            newdata = assessment_data,
            type = "response"
        )

        benchmark[assessment] <-
            mean(fit_data$MissingSeverity)

        actual <- assessment_data$MissingSeverity

        brier <- mean(
            (actual - probability[assessment])^2
        )

        baseline_brier <- mean(
            (actual - benchmark[assessment])^2
        )

        fold_results[[i]] <- data.frame(
            Fold = folds[i],
            Policies = sum(assessment),
            MissingRate = mean(actual),
            AUC = binary_auc(
                actual,
                probability[assessment]
            ),
            Brier = brier,
            BenchmarkBrier = baseline_brier,
            BrierSkill = 1 - brier / baseline_brier
        )
    }

    stopifnot(
        all(is.finite(probability)),
        all(is.finite(benchmark))
    )

    actual <- positive$MissingSeverity

    brier <- mean((actual - probability)^2)

    baseline_brier <- mean(
        (actual - benchmark)^2
    )

    overall <- data.frame(
        Policies = nrow(positive),
        MissingRate = mean(actual),
        AUC = binary_auc(actual, probability),
        Brier = brier,
        BenchmarkBrier = baseline_brier,
        BrierSkill = 1 - brier / baseline_brier
    )

    list(
        overall = overall,
        folds = do.call(rbind, fold_results)
    )
}


# Investigate the effect of the reconciliation exclusions
analyse_selection_bias <- function(training) {

    policies <- training$policies

    stopifnot(
        all(policies$Partition == "train"),
        !anyNA(policies$ModelEligible)
    )

    numeric_variables <- c(
        "Exposure",
        "DrivAge",
        "VehAge",
        "VehPower",
        "BonusMalus",
        "Density"
    )

    categorical_variables <- c(
        "Area",
        "VehBrand",
        "VehGas",
        "Region"
    )

    # Compare the eligible and quarantined training populations
    excluded <- !policies$ModelEligible

    overall_numeric <- compare_numeric_characteristics(
        policies,
        excluded,
        numeric_variables
    )

    overall_categorical <- compare_categorical_characteristics(
        policies,
        excluded,
        categorical_variables
    )

    # Restrict the second comparison to positive reported counts
    positive <- policies[
        policies$ClaimNb > 0,
        ,
        drop = FALSE
    ]

    missing <- positive$RecordedCount == 0

    positive_numeric <- compare_numeric_characteristics(
        positive,
        missing,
        c(numeric_variables, "ClaimNb")
    )

    positive_categorical <- compare_categorical_characteristics(
        positive,
        missing,
        categorical_variables
    )

    diagnostic <- severity_availability_diagnostic(
        positive
    )

    list(
        overall_numeric = overall_numeric,
        overall_categorical = overall_categorical,
        positive_numeric = positive_numeric,
        positive_categorical = positive_categorical,
        diagnostic_overall = diagnostic$overall,
        diagnostic_folds = diagnostic$folds
    )
}
