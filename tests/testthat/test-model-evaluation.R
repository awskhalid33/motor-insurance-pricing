test_that("perfect frequency predictions have zero deviance", {

    expect_equal(
        poisson_deviance(
            c(1, 2, 3),
            c(1, 2, 3)
        ),
        c(0, 0, 0)
    )
})


test_that("Poisson deviance handles zero claim counts", {

    expect_equal(
        poisson_deviance(0, 2),
        4
    )

    expect_equal(
        poisson_deviance(2, 1),
        2 * (2 * log(2) - 1)
    )
})


test_that("frequency predictions account for exposure", {

    expect_equal(
        frequency_deviance(
            observed_count = c(1, 2),
            predicted_frequency = c(1, 1),
            exposure = c(1, 2)
        ),
        0
    )
})


test_that("Gamma deviance is calculated correctly", {

    expect_equal(
        gamma_deviance(100, 100),
        0
    )

    expect_equal(
        gamma_deviance(200, 100),
        2 * (1 - log(2))
    )
})


test_that("Tweedie deviance handles zero losses", {

    expect_equal(
        tweedie_deviance(0, 100),
        40
    )

    expect_equal(
        tweedie_deviance(100, 100),
        0
    )

    expect_equal(
        tweedie_deviance(400, 100),
        40
    )
})


test_that("annual loss-cost deviance is exposure weighted", {

    result <- loss_cost_deviance(
        observed_loss = c(0, 200),
        predicted_loss_cost = c(100, 100),
        exposure = c(1, 2)
    )

    expect_equal(result, 40 / 3)
})


test_that("actual-to-expected ratios use period losses", {

    expect_equal(
        actual_expected_ratio(
            observed_loss = c(100, 200),
            predicted_loss_cost = c(100, 100),
            exposure = c(1, 2)
        ),
        1
    )

    expect_equal(
        actual_expected_ratio(
            observed_loss = c(100, 300),
            predicted_loss_cost = c(100, 100),
            exposure = c(1, 2)
        ),
        4 / 3
    )
})


test_that("relative deviance improvements have the correct sign", {

    expect_equal(
        relative_deviance_improvement(100, 98),
        0.02
    )

    expect_equal(
        relative_deviance_improvement(100, 102),
        -0.02
    )
})


test_that("invalid predictions and exposures are rejected", {

    expect_error(poisson_deviance(1, 0))

    expect_error(gamma_deviance(0, 100))

    expect_error(tweedie_deviance(100, -1))

    expect_error(
        loss_cost_deviance(100, 100, 0)
    )

    expect_error(
        tweedie_deviance(100, 100, power = 2)
    )
})


test_that("outcome-derived variables are excluded from predictors", {

    data <- as.data.frame(
        setNames(
            as.list(rep(1, 9)),
            pricing_predictors()
        )
    )

    data$IDpol <- 101
    data$ClaimNb <- 2
    data$ModelCount <- 2
    data$ModelLoss <- 500
    data$Exposure <- 1
    data$Fold <- 1

    predictors <- select_pricing_predictors(data)

    expect_identical(
        names(predictors),
        pricing_predictors()
    )

    expect_equal(ncol(predictors), 9)

    expect_false(
        any(
            c(
                "IDpol",
                "ClaimNb",
                "ModelCount",
                "ModelLoss",
                "Exposure",
                "Fold"
            ) %in% names(predictors)
        )
    )
})
