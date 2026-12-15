# Create a portfolio with inconsistent claim records
sensitivity_fixture <- function() {

    frequency <- data.frame(
        IDpol = 101:106,
        ClaimNb = c(0, 2, 1, 2, 1, 0),
        Exposure = c(1, 0.75, 0.5, 0.8, 1.2, 0.25)
    )

    severity <- data.frame(
        IDpol = c(102, 102, 104, 105, 105, 106, 999),
        ClaimAmount = c(100, 200, 500, 40, 60, 50, 400)
    )

    reconcile_motor_data(frequency, severity)
}


test_that("primary portfolio metrics are calculated correctly", {

    result <- analyse_reconciliation_sensitivity(
        sensitivity_fixture()
    )

    primary <- result$portfolio[1, ]

    expect_equal(primary$Policies, 4)
    expect_equal(primary$Exposure, 3.75)
    expect_equal(primary$RecordedClaims, 5)
    expect_equal(primary$RecordedLoss, 900)
    expect_equal(primary$AnnualLossCost, 240)
})


test_that("all-policy recorded losses are calculated correctly", {

    result <- analyse_reconciliation_sensitivity(
        sensitivity_fixture()
    )

    alternative <- result$portfolio[2, ]

    expect_equal(alternative$Policies, 6)
    expect_equal(alternative$Exposure, 4.5)
    expect_equal(alternative$RecordedClaims, 6)
    expect_equal(alternative$RecordedLoss, 950)
    expect_equal(alternative$AnnualLossCost, 950 / 4.5)
})


test_that("strict reconciliation excludes unequal counts", {

    result <- analyse_reconciliation_sensitivity(
        sensitivity_fixture()
    )

    strict <- result$portfolio[3, ]

    expect_equal(strict$Policies, 2)
    expect_equal(strict$Exposure, 1.75)
    expect_equal(strict$RecordedClaims, 2)
    expect_equal(strict$RecordedLoss, 300)
    expect_equal(strict$AnnualLossCost, 300 / 1.75)
})


test_that("exposure capping does not change recorded losses", {

    result <- analyse_reconciliation_sensitivity(
        sensitivity_fixture()
    )

    capped <- result$portfolio[4, ]

    expect_equal(capped$Exposure, 3.55)
    expect_equal(capped$RecordedClaims, 5)
    expect_equal(capped$RecordedLoss, 900)
    expect_equal(capped$AnnualLossCost, 900 / 3.55)
})


test_that("hypothetical additional losses are calculated correctly", {

    result <- analyse_reconciliation_sensitivity(
        sensitivity_fixture()
    )

    row <- subset(
        result$missing_losses,
        AssumedProportion == 0.5 &
        AssumedMeanAmount == 1000
    )

    expect_equal(row$UnresolvedReportedCounts, 2)
    expect_equal(row$ObservedRecordedLoss, 950)
    expect_equal(row$HypotheticalAdditionalLoss, 1000)
    expect_equal(row$HypotheticalTotalLoss, 1950)

    expect_equal(
        row$HypotheticalAnnualLossCost,
        1950 / 4.5
    )
})


test_that("zero additional losses reproduce the recorded-loss benchmark", {

    result <- analyse_reconciliation_sensitivity(
        sensitivity_fixture()
    )

    baseline <- result$missing_losses[1, ]

    expect_equal(baseline$HypotheticalAdditionalLoss, 0)

    expect_equal(
        baseline$HypotheticalAnnualLossCost,
        result$portfolio$AnnualLossCost[2]
    )
})


test_that("the frequency-severity identity holds across scenarios", {

    result <- analyse_reconciliation_sensitivity(
        sensitivity_fixture()
    )

    expect_equal(
        result$portfolio$Frequency *
            result$portfolio$Severity,
        result$portfolio$AnnualLossCost
    )
})


test_that("sensitivity analysis preserves the reconciled datasets", {

    reconciliation <- sensitivity_fixture()

    original <- reconciliation

    analyse_reconciliation_sensitivity(
        reconciliation
    )

    expect_identical(reconciliation, original)
})


test_that("invalid exposures are rejected", {

    expect_error(
        calculate_portfolio_metrics(
            scenario = "Invalid",
            policies = 1,
            exposure = 0,
            counts = 1,
            losses = 100
        )
    )
})
