test_that("both loading methods recover the original excess loss", {

    frequency <- c(0.1, 0.2)
    exposure <- c(2, 1)

    loading <- fit_excess_loading(
        frequency,
        exposure,
        excess_loss = 80
    )

    expect_equal(loading$training_exposure, 3)
    expect_equal(loading$expected_claims, 0.4)

    expect_equal(
        sum(exposure * loading$annual_loading),
        80
    )

    expect_equal(
        sum(
            exposure * frequency *
                loading$excess_per_predicted_claim
        ),
        80
    )
})


test_that("the combined predictions are calculated correctly", {

    frequency <- c(0.1, 0.2)
    severity <- c(500, 1000)
    exposure <- c(2, 1)

    loading <- fit_excess_loading(
        frequency,
        exposure,
        excess_loss = 80
    )

    constant <- combine_annual_loss_cost(
        frequency,
        severity,
        loading,
        method = "constant"
    )

    linked <- combine_annual_loss_cost(
        frequency,
        severity,
        loading,
        method = "frequency_linked"
    )

    expect_equal(
        constant,
        c(50, 200) + 80 / 3
    )

    expect_equal(
        linked,
        c(70, 240)
    )

    expect_equal(
        sum(constant * exposure),
        sum(linked * exposure)
    )
})


test_that("uncapped severity does not require additional loading", {

    frequency <- c(0.1, 0.2)
    severity <- c(500, 1000)

    loading <- fit_excess_loading(
        frequency,
        c(2, 1),
        excess_loss = 0
    )

    expect_equal(
        combine_annual_loss_cost(
            frequency,
            severity,
            loading,
            "constant"
        ),
        frequency * severity
    )

    expect_equal(
        combine_annual_loss_cost(
            frequency,
            severity,
            loading,
            "frequency_linked"
        ),
        frequency * severity
    )
})


test_that("invalid risk cost inputs are rejected", {

    expect_error(
        fit_excess_loading(
            c(0.1, 0.2),
            c(1, 0),
            100
        )
    )

    expect_error(
        fit_excess_loading(
            c(0.1, 0.2),
            c(1, 1),
            -100
        )
    )

    expect_error(
        combine_annual_loss_cost(
            c(0.1, 0.2),
            c(500, -1000),
            list(annual_loading = 30)
        )
    )

    expect_error(
        combine_annual_loss_cost(
            c(0.1, 0.2),
            500,
            list(annual_loading = 30)
        )
    )
})
