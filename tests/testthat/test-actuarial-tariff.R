actuarial_tariff_fixture <- function() {

    set.seed(86)

    n <- 600

    policies <- data.frame(
        IDpol = seq_len(n),
        DrivAge = sample(
            c(20, 30, 40, 55, 70, 85),
            n, replace = TRUE
        ),
        VehPower = sample(
            c(5, 7, 9, 11),
            n, replace = TRUE
        ),
        VehAge = sample(
            c(0, 2, 4, 7, 12, 20),
            n, replace = TRUE
        ),
        BonusMalus = sample(
            c(50, 70, 85, 100, 120, 150),
            n, replace = TRUE
        ),
        Density = sample(
            c(20, 150, 700, 3000, 15000),
            n, replace = TRUE
        ),
        Area = sample(
            c("A", "B", "C"),
            n, replace = TRUE
        ),
        VehBrand = sample(
            c("B1", "B2", "B3"),
            n, replace = TRUE
        ),
        VehGas = sample(
            c("Regular", "Diesel"),
            n, replace = TRUE
        ),
        Region = sample(
            c("R11", "R12", "R13"),
            n, replace = TRUE
        ),
        Exposure = sample(
            c(0.5, 1),
            n, replace = TRUE
        ),
        ModelCount = sample(
            0:2,
            n, replace = TRUE
        ),
        Fold = rep(1:2, length.out = n)
    )

    severity <- data.frame(
        IDpol = rep(
            policies$IDpol,
            policies$ModelCount
        )
    )

    severity$ClaimAmount <- rgamma(
        nrow(severity),
        shape = 2,
        scale = 1000
    )

    severity$Fold <- policies$Fold[
        match(severity$IDpol, policies$IDpol)
    ]

    amounts <- rowsum(
        severity$ClaimAmount,
        severity$IDpol
    )

    policies$ModelLoss <- 0

    policies$ModelLoss[
        as.integer(rownames(amounts))
    ] <- amounts[, 1]

    list(
        eligible = policies,
        severity = severity
    )
}


test_that("the grouped actuarial tariff produces valid predictions", {

    fixture <- actuarial_tariff_fixture()

    model <- fit_actuarial_tariff(
        fixture$eligible,
        fixture$severity,
        threshold = 4000,
        geography = "area",
        transformation = "grouped"
    )

    predictions <- predict_actuarial_tariff(
        model,
        fixture$eligible
    )

    expect_true(model$frequency_model$converged)

    expect_true(model$severity_model$converged)

    expect_identical(
        predictions$IDpol,
        fixture$eligible$IDpol
    )

    expect_equal(
        sum(predictions$ExpectedClaims),
        sum(fixture$eligible$ModelCount),
        tolerance = 0.000001
    )

    expect_true(
        all(is.finite(predictions$AnnualRiskCost))
    )

    expect_true(
        all(predictions$AnnualRiskCost > 0)
    )

    predictors <- fixture$eligible[
        ,
        !names(fixture$eligible) %in%
            c("ModelCount", "ModelLoss", "Fold")
    ]

    expect_equal(
        predict_actuarial_tariff(model, predictors),
        predictions
    )
})


test_that("the actuarial tariff distinguishes annual and period costs", {

    fixture <- actuarial_tariff_fixture()

    model <- fit_actuarial_tariff(
        fixture$eligible,
        fixture$severity,
        threshold = 4000
    )

    policies <- fixture$eligible[c(1, 1), ]

    policies$IDpol <- 1:2

    policies$Exposure <- c(0.5, 1)

    predictions <- predict_actuarial_tariff(
        model,
        policies
    )

    expect_equal(
        predictions$AnnualFrequency[1],
        predictions$AnnualFrequency[2]
    )

    expect_equal(
        predictions$MeanSeverity[1],
        predictions$MeanSeverity[2]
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


test_that("spline predictions respect the fitted boundaries", {

    fixture <- actuarial_tariff_fixture()

    model <- fit_actuarial_tariff(
        fixture$eligible,
        fixture$severity,
        threshold = 4000,
        geography = "density",
        transformation = "spline"
    )

    policies <- fixture$eligible[c(1, 1), ]

    policies$IDpol <- 1:2

    boundary <- model$spline_specification$
        DrivAge$boundaries[2]

    policies$DrivAge <- c(
        boundary,
        boundary + 10
    )

    predictions <- predict_actuarial_tariff(
        model,
        policies
    )

    expect_identical(
        spline_boundary_flags(
            policies,
            model$spline_specification
        ),
        c(FALSE, TRUE)
    )

    expect_equal(
        predictions$AnnualRiskCost[1],
        predictions$AnnualRiskCost[2]
    )

    expect_equal(
        length(model$spline_specification),
        4
    )
})


test_that("unsupported factor levels are not silently assigned", {

    fixture <- actuarial_tariff_fixture()

    model <- fit_actuarial_tariff(
        fixture$eligible,
        fixture$severity,
        threshold = 4000
    )

    policies <- fixture$eligible[1, ]

    policies$Area <- "Unknown"

    expect_error(
        predict_actuarial_tariff(model, policies),
        "Unobserved factor level"
    )
})


test_that("actuarial cross-validation retains the same assessment policies", {

    fixture <- actuarial_tariff_fixture()

    config <- list(
        cross_validation = list(folds = 2L),
        large_losses = list(primary_quantile = 0.8),
        evaluation = list(tweedie_power = 1.5)
    )

    large_losses <- list(
        fold_training = data.frame(
            AssessmentFold = 1:2,
            Probability = 0.8,
            Threshold = vapply(
                1:2,
                function(fold) {

                    as.numeric(quantile(
                        fixture$severity$ClaimAmount[
                            fixture$severity$Fold != fold
                        ],
                        probs = 0.8,
                        type = 7
                    ))
                },
                numeric(1)
            )
        )
    )

    reference <- cross_validate_reference_tariff(
        fixture,
        config,
        large_losses
    )

    results <- cross_validate_actuarial_tariff(
        fixture,
        config,
        large_losses,
        reference,
        geography = "area",
        transformation = "grouped"
    )

    expect_identical(
        results$predictions$IDpol,
        fixture$eligible$IDpol
    )

    expect_equal(
        results$predictions$ReferenceCost,
        reference$predictions$AnnualRiskCost
    )

    expect_equal(
        results$overall$TweedieDeviance,
        weighted.mean(
            results$folds$TweedieDeviance,
            results$folds$Exposure
        )
    )

    expect_equal(
        results$overall$ReferenceDeviance,
        reference$overall$TweedieDeviance
    )

    expect_true(
        all(is.finite(
            results$predictions$AnnualRiskCost
        ))
    )
})
