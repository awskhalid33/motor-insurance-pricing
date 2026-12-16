test_that("standardised mean differences are calculated correctly", {

    x <- c(1, 3, 5, 7)

    excluded <- c(TRUE, TRUE, FALSE, FALSE)

    expect_equal(
        standardised_mean_difference(x, excluded),
        -4 / sqrt(2)
    )
})


test_that("identical groups have no standardised difference", {

    expect_equal(
        standardised_mean_difference(
            c(1, 2, 1, 2),
            c(TRUE, TRUE, FALSE, FALSE)
        ),
        0
    )
})


test_that("constant variables are handled correctly", {

    expect_equal(
        standardised_mean_difference(
            rep(1, 4),
            c(TRUE, TRUE, FALSE, FALSE)
        ),
        0
    )
})


test_that("categorical exclusion rates account for exposure", {

    data <- data.frame(
        Area = c("A", "A", "B", "B"),
        Exposure = c(1, 2, 3, 4)
    )

    excluded <- c(TRUE, FALSE, TRUE, FALSE)

    result <- compare_categorical_characteristics(
        data,
        excluded,
        "Area"
    )

    area_a <- result[result$Level == "A", ]

    expect_equal(area_a$Policies, 2)
    expect_equal(area_a$ExcludedPolicies, 1)
    expect_equal(area_a$ExclusionRate, 0.5)
    expect_equal(area_a$ExposureExclusionRate, 1 / 3)
})


test_that("perfect discrimination has an AUC of one", {

    expect_equal(
        binary_auc(
            c(0, 0, 1, 1),
            c(0.1, 0.2, 0.8, 0.9)
        ),
        1
    )
})


test_that("constant predictions have an AUC of one half", {

    expect_equal(
        binary_auc(
            c(0, 0, 1, 1),
            rep(0.5, 4)
        ),
        0.5
    )
})


test_that("reversed discrimination has an AUC of zero", {

    expect_equal(
        binary_auc(
            c(0, 0, 1, 1),
            c(0.9, 0.8, 0.2, 0.1)
        ),
        0
    )
})


test_that("AUC calculations require both outcome classes", {

    expect_error(
        binary_auc(
            c(1, 1, 1),
            c(0.1, 0.2, 0.3)
        ),
        "Both outcome classes are required"
    )
})
