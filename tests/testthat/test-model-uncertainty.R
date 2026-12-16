test_that("identical predictions have zero improvement", {

    result <- paired_deviance_bootstrap(
        observed_loss = c(0, 100, 400, 0),
        baseline_prediction = rep(80, 4),
        challenger_prediction = rep(80, 4),
        exposure = rep(1, 4),
        iterations = 100
    )

    expect_equal(result$summary$RelativeImprovement, 0)
    expect_equal(result$summary$LowerCI, 0)
    expect_equal(result$summary$UpperCI, 0)
    expect_equal(result$replicates, rep(0, 100))
})


test_that("perfect challenger predictions improve deviance", {

    result <- paired_deviance_bootstrap(
        observed_loss = c(100, 200, 300),
        baseline_prediction = c(50, 100, 150),
        challenger_prediction = c(100, 200, 300),
        exposure = rep(1, 3),
        iterations = 100
    )

    expect_equal(result$summary$RelativeImprovement, 1)
    expect_equal(result$replicates, rep(1, 100))
})


test_that("bootstrap estimates agree with the evaluation metric", {

    observed <- c(0, 100, 500, 0)
    baseline <- rep(100, 4)
    challenger <- c(50, 100, 300, 50)
    exposure <- c(1, 1, 2, 0.5)

    result <- paired_deviance_bootstrap(
        observed,
        baseline,
        challenger,
        exposure,
        iterations = 100
    )

    expected <- relative_deviance_improvement(
        loss_cost_deviance(
            observed, baseline, exposure
        ),
        loss_cost_deviance(
            observed, challenger, exposure
        )
    )

    expect_equal(
        result$summary$RelativeImprovement,
        expected
    )
})


test_that("bootstrap simulations are reproducible", {

    observed <- c(0, 100, 400, 0)

    first <- paired_deviance_bootstrap(
        observed,
        rep(80, 4),
        c(40, 120, 300, 50),
        rep(1, 4),
        iterations = 100,
        seed = 42
    )

    second <- paired_deviance_bootstrap(
        observed,
        rep(80, 4),
        c(40, 120, 300, 50),
        rep(1, 4),
        iterations = 100,
        seed = 42
    )

    expect_identical(first, second)
})


test_that("bootstrap simulations preserve the RNG state", {

    set.seed(123)

    original_seed <- .Random.seed
    original_kind <- RNGkind()

    paired_deviance_bootstrap(
        c(0, 100, 400),
        rep(80, 3),
        c(50, 120, 300),
        rep(1, 3),
        iterations = 100
    )

    expect_identical(.Random.seed, original_seed)
    expect_identical(RNGkind(), original_kind)
})


test_that("invalid bootstrap inputs are rejected", {

    expect_error(
        paired_deviance_bootstrap(
            c(0, 100),
            c(50, 50),
            c(25, 75),
            c(1, 0),
            iterations = 100
        )
    )

    expect_error(
        paired_deviance_bootstrap(
            c(0, 100),
            c(50, 50),
            c(25, 75),
            c(1, 1),
            iterations = 0
        )
    )
})
