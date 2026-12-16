# Create synthetic training policies and claim records
large_loss_fixture <- function() {

    policies <- data.frame(
        IDpol = c(101, 102),
        Exposure = c(1, 2),
        ModelCount = c(2, 1),
        ModelLoss = c(300, 900),
        Partition = c("train", "train"),
        Fold = c(1L, 2L)
    )

    severity <- data.frame(
        IDpol = c(101, 101, 102),
        ClaimAmount = c(100, 200, 900),
        Partition = rep("train", 3),
        Fold = c(1L, 1L, 2L)
    )

    list(
        eligible = policies,
        severity = severity
    )
}


test_that("claim amounts are separated correctly", {

    result <- decompose_claim_amounts(
        c(100, 200, 900),
        threshold = 200
    )

    expect_equal(
        result$CappedAmount,
        c(100, 200, 200)
    )

    expect_equal(
        result$ExcessAmount,
        c(0, 0, 700)
    )

    expect_equal(
        result$CappedAmount + result$ExcessAmount,
        result$OriginalAmount
    )
})


test_that("training quantiles and large-loss loadings are correct", {

    fixture <- large_loss_fixture()

    result <- fit_large_loss_treatment(
        fixture$eligible,
        fixture$severity,
        probability = 0.5
    )

    expect_equal(result$Threshold, 200)
    expect_equal(result$ClaimsAboveThreshold, 1)
    expect_equal(result$OriginalLoss, 1200)
    expect_equal(result$CappedLoss, 500)
    expect_equal(result$ExcessLoss, 700)

    expect_equal(
        result$AnnualLargeLossLoading,
        700 / 3
    )

    expect_equal(
        result$ExcessLossProportion,
        700 / 1200
    )
})


test_that("capping preserves the annual recorded loss cost", {

    fixture <- large_loss_fixture()

    result <- fit_large_loss_treatment(
        fixture$eligible,
        fixture$severity,
        probability = 0.5
    )

    expect_equal(result$AnnualRecordedLossCost, 400)

    expect_equal(
        result$AnnualFrequency *
            result$MeanCappedSeverity +
            result$AnnualLargeLossLoading,
        400
    )
})


test_that("the uncapped treatment retains all original losses", {

    fixture <- large_loss_fixture()

    result <- fit_large_loss_treatment(
        fixture$eligible,
        fixture$severity,
        probability = 1
    )

    expect_equal(result$Threshold, Inf)
    expect_equal(result$CappedLoss, 1200)
    expect_equal(result$ExcessLoss, 0)
    expect_equal(result$AnnualLargeLossLoading, 0)
    expect_equal(result$ClaimsAboveThreshold, 0)
})


test_that("assessment folds are excluded from threshold estimation", {

    fixture <- large_loss_fixture()

    result <- analyse_large_losses(
        fixture,
        probabilities = 0.5
    )

    fold_one <- subset(
        result$fold_training,
        AssessmentFold == 1
    )

    fold_two <- subset(
        result$fold_training,
        AssessmentFold == 2
    )

    expect_equal(fold_one$Threshold, 900)
    expect_equal(fold_one$Claims, 1)

    expect_equal(fold_two$Threshold, 150)
    expect_equal(fold_two$Claims, 2)
})


test_that("non-training observations are rejected", {

    fixture <- large_loss_fixture()

    fixture$severity$Partition[1] <- "validation"

    expect_error(
        fit_large_loss_treatment(
            fixture$eligible,
            fixture$severity
        )
    )
})


test_that("inconsistent claim counts are rejected", {

    fixture <- large_loss_fixture()

    fixture$eligible$ModelCount[1] <- 1

    expect_error(
        fit_large_loss_treatment(
            fixture$eligible,
            fixture$severity
        )
    )
})


test_that("invalid claim amounts are rejected", {

    expect_error(
        decompose_claim_amounts(
            c(100, -200),
            threshold = 200
        )
    )

    expect_error(
        decompose_claim_amounts(
            c(100, NA),
            threshold = 200
        )
    )
})


test_that("invalid thresholds and probabilities are rejected", {

    fixture <- large_loss_fixture()

    expect_error(
        decompose_claim_amounts(
            c(100, 200),
            threshold = 0
        )
    )

    expect_error(
        fit_large_loss_treatment(
            fixture$eligible,
            fixture$severity,
            probability = 1.5
        )
    )
})


test_that("large-loss analysis does not modify the original data", {

    fixture <- large_loss_fixture()

    original <- fixture

    analyse_large_losses(
        fixture,
        probabilities = c(0.5, 1)
    )

    expect_identical(fixture, original)
})
