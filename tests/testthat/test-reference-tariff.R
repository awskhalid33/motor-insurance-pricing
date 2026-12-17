reference_tariff_fixture <- function() {

    policies <- expand.grid(
        DrivAge = c(22, 30, 42, 57, 70),
        VehPower = c(5, 7, 9, 11),
        Fold = 1:2
    )

    policies$IDpol <- seq_len(nrow(policies))

    policies$Exposure <- rep(
        c(0.5, 1),
        length.out = nrow(policies)
    )

    policies$ModelCount <- policies$IDpol %% 3

    severity <- data.frame(
        IDpol = rep(
            policies$IDpol,
            policies$ModelCount
        )
    )

    severity$ClaimAmount <-
        100 + 25 * seq_len(nrow(severity))

    severity$Fold <- policies$Fold[
        match(severity$IDpol, policies$IDpol)
    ]

    policies$ModelLoss <- 0

    amounts <- rowsum(
        severity$ClaimAmount,
        severity$IDpol
    )

    policies$ModelLoss[
        as.integer(rownames(amounts))
    ] <- amounts[, 1]

    list(
        eligible = policies,
        severity = severity
    )
}


test_that("the predefined rating boundaries are retained", {

    policies <- data.frame(
        DrivAge = c(24, 25, 35, 50, 65),
        VehPower = c(5, 6, 8, 10, 12),
        Exposure = rep(1, 5)
    )

    rating <- reference_rating_data(policies)

    expect_identical(
        as.character(rating$DriverAgeBand),
        c(
            "Under 25",
            "25-34",
            "35-49",
            "50-64",
            "65 and above"
        )
    )

    expect_identical(
        as.character(rating$VehiclePowerBand),
        c(
            "Up to 5",
            "6-7",
            "8-9",
            "10 and above",
            "10 and above"
        )
    )
})


test_that("the reference tariff reconciles training predictions", {

    fixture <- reference_tariff_fixture()

    model <- fit_reference_tariff(
        fixture$eligible,
        fixture$severity,
        threshold = 500
    )

    predictions <- predict_reference_tariff(
        model,
        fixture$eligible
    )

    expect_true(model$frequency_model$converged)

    expect_equal(
        sum(predictions$ExpectedClaims),
        sum(fixture$eligible$ModelCount),
        tolerance = 0.000001
    )

    expect_equal(
        sum(predictions$ExpectedLoss),
        sum(fixture$eligible$ModelLoss),
        tolerance = 0.000001
    )

    expect_equal(
        model$mean_severity,
        mean(pmin(fixture$severity$ClaimAmount, 500))
    )
})


test_that("prediction does not require observed claim outcomes", {

    fixture <- reference_tariff_fixture()

    model <- fit_reference_tariff(
        fixture$eligible,
        fixture$severity,
        threshold = 500
    )

    predictors <- fixture$eligible[
        ,
        c("IDpol", "DrivAge", "VehPower", "Exposure")
    ]

    expect_equal(
        predict_reference_tariff(model, predictors),
        predict_reference_tariff(model, fixture$eligible)
    )
})


test_that("period predictions account for exposure correctly", {

    fixture <- reference_tariff_fixture()

    model <- fit_reference_tariff(
        fixture$eligible,
        fixture$severity,
        threshold = 500
    )

    policies <- data.frame(
        IDpol = 1:2,
        DrivAge = c(30, 30),
        VehPower = c(7, 7),
        Exposure = c(0.5, 1)
    )

    predictions <- predict_reference_tariff(
        model,
        policies
    )

    expect_equal(
        predictions$AnnualFrequency[1],
        predictions$AnnualFrequency[2]
    )

    expect_equal(
        predictions$ExpectedClaims[1],
        0.5 * predictions$ExpectedClaims[2]
    )

    expect_equal(
        predictions$AnnualRiskCost[1],
        predictions$AnnualRiskCost[2]
    )

    expect_equal(
        predictions$ExpectedLoss[1],
        0.5 * predictions$ExpectedLoss[2]
    )
})


test_that("inconsistent claim records are rejected", {

    fixture <- reference_tariff_fixture()

    fixture$eligible$ModelCount[1] <-
        fixture$eligible$ModelCount[1] + 1

    expect_error(
        fit_reference_tariff(
            fixture$eligible,
            fixture$severity,
            threshold = 500
        )
    )
})


reference_cv_specification <- function(
    fixture,
    probability = 0.8
) {

    folds <- sort(unique(fixture$eligible$Fold))

    list(
        fold_training = data.frame(
            AssessmentFold = folds,
            Probability = probability,
            Threshold = vapply(
                folds,
                function(fold) {

                    as.numeric(quantile(
                        fixture$severity$ClaimAmount[
                            fixture$severity$Fold != fold
                        ],
                        probs = probability,
                        type = 7
                    ))
                },
                numeric(1)
            )
        )
    )
}


reference_cv_config <- function() {

    list(
        cross_validation = list(folds = 2L),
        large_losses = list(primary_quantile = 0.8),
        evaluation = list(tweedie_power = 1.5)
    )
}


test_that("cross-validation predicts every policy exactly once", {

    fixture <- reference_tariff_fixture()

    results <- cross_validate_reference_tariff(
        fixture,
        reference_cv_config(),
        reference_cv_specification(fixture)
    )

    expect_equal(
        nrow(results$predictions),
        nrow(fixture$eligible)
    )

    expect_identical(
        results$predictions$IDpol,
        fixture$eligible$IDpol
    )

    expect_equal(
        results$predictions$Fold,
        fixture$eligible$Fold
    )

    expect_equal(
        results$overall$TweedieDeviance,
        weighted.mean(
            results$folds$TweedieDeviance,
            results$folds$AssessmentExposure
        )
    )

    expect_equal(
        results$overall$ConstantDeviance,
        weighted.mean(
            results$folds$ConstantDeviance,
            results$folds$AssessmentExposure
        )
    )

    expect_equal(
        results$overall$ActualExpectedRatio,
        sum(results$predictions$ObservedLoss) /
            sum(results$predictions$ExpectedLoss)
    )
})


test_that("assessment losses cannot alter their own predictions", {

    fixture <- reference_tariff_fixture()

    original <- cross_validate_reference_tariff(
        fixture,
        reference_cv_config(),
        reference_cv_specification(fixture)
    )

    # Alter the observed losses in the first assessment fold
    index <- fixture$severity$Fold == 1

    fixture$severity$ClaimAmount[index] <-
        fixture$severity$ClaimAmount[index] * 3

    index <- fixture$eligible$Fold == 1

    fixture$eligible$ModelLoss[index] <-
        fixture$eligible$ModelLoss[index] * 3

    altered <- cross_validate_reference_tariff(
        fixture,
        reference_cv_config(),
        reference_cv_specification(fixture)
    )

    # Predictions for the altered assessment fold must not change
    expect_equal(
        original$predictions$AnnualRiskCost[
            original$predictions$Fold == 1
        ],
        altered$predictions$AnnualRiskCost[
            altered$predictions$Fold == 1
        ]
    )

    # Evaluation against the altered outcomes should change
    expect_false(
        isTRUE(all.equal(
            original$folds$TweedieDeviance[1],
            altered$folds$TweedieDeviance[1]
        ))
    )
})


test_that("incorrect fold-training thresholds are rejected", {

    fixture <- reference_tariff_fixture()

    specification <- reference_cv_specification(fixture)

    specification$fold_training$Threshold[1] <-
        specification$fold_training$Threshold[1] + 100

    expect_error(
        cross_validate_reference_tariff(
            fixture,
            reference_cv_config(),
            specification
        )
    )
})
