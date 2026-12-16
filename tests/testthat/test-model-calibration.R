test_that("segment calibration is calculated correctly", {

    result <- segment_calibration(
        observed_loss = c(0, 200, 300, 100),
        observed_count = c(0, 1, 1, 1),
        exposure = c(1, 1, 2, 1),
        baseline_prediction = rep(100, 4),
        challenger_prediction = c(50, 100, 100, 150),
        baseline_frequency = rep(0.5, 4),
        segment = c("A", "A", "B", "B")
    )

    expect_equal(result$Policies, c(2, 2))
    expect_equal(result$Exposure, c(2, 3))
    expect_equal(result$ActualLoss, c(200, 400))
    expect_equal(result$BaselineAE, c(1, 4 / 3))

    expect_equal(
        result$ChallengerAE,
        c(200 / 150, 400 / 350)
    )

    expect_equal(
        result$ExpectedBaselineClaims,
        c(1, 1.5)
    )

    expect_equal(
        result$CalibrationDeterioration,
        c(
            abs(200 / 150 - 1),
            abs(400 / 350 - 1) - abs(4 / 3 - 1)
        )
    )
})


test_that("risk groups are ordered by score", {

    result <- exposure_risk_groups(
        score = 1:10,
        exposure = rep(1, 10),
        groups = 5
    )

    expect_equal(
        result,
        rep(1:5, each = 2)
    )
})


test_that("risk groups preserve tied scores", {

    result <- exposure_risk_groups(
        score = c(1, 1, 2, 3),
        exposure = rep(1, 4),
        groups = 4
    )

    expect_equal(result[1], result[2])
    expect_true(all(diff(result) >= 0))
})


test_that("constant scores occupy a single risk group", {

    result <- exposure_risk_groups(
        score = rep(1, 10),
        exposure = rep(1, 10),
        groups = 10
    )

    expect_length(unique(result), 1)
})


test_that("risk grouping accounts for unequal exposures", {

    result <- exposure_risk_groups(
        score = 1:4,
        exposure = c(2, 2, 1, 1),
        groups = 2
    )

    expect_equal(result, c(1, 2, 2, 2))
})


test_that("double lift preserves the original portfolio totals", {

    result <- double_lift_table(
        observed_loss = c(0, 100, 200, 300),
        observed_count = c(0, 1, 1, 1),
        exposure = rep(1, 4),
        baseline_prediction = rep(150, 4),
        challenger_prediction = c(50, 100, 200, 250),
        baseline_frequency = rep(0.75, 4),
        groups = 4
    )

    expect_equal(sum(result$Policies), 4)
    expect_equal(sum(result$Exposure), 4)
    expect_equal(sum(result$ActualLoss), 600)
    expect_equal(sum(result$ExpectedBaselineLoss), 600)
    expect_equal(sum(result$ExpectedChallengerLoss), 600)

    expect_true(
        all(diff(result$RelativePredictedLossCost) >= 0)
    )
})


test_that("invalid risk groups and missing segments are rejected", {

    expect_error(
        exposure_risk_groups(
            c(1, 2),
            c(1, 0)
        )
    )

    expect_error(
        segment_calibration(
            c(100, 200),
            c(1, 1),
            c(1, 1),
            c(100, 100),
            c(100, 200),
            c(0.1, 0.1),
            c("A", NA)
        )
    )
})
