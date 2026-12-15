# Create a synthetic insurance portfolio
reconciliation_fixture <- function() {

    frequency <- data.frame(
        IDpol = 101:106,
        ClaimNb = c(0, 2, 1, 2, 1, 0),
        Exposure = c(1, 0.75, 0.5, 0.8, 1.2, 0.25)
    )

    severity <- data.frame(
        IDpol = c(102, 102, 104, 105, 105, 106, 999),
        ClaimAmount = c(100, 200, 500, 40, 60, 50, 400)
    )

    list(
        frequency = frequency,
        severity = severity
    )
}


test_that("severity observations are aggregated correctly", {

    fixture <- reconciliation_fixture()

    recorded <- aggregate_claim_records(fixture$severity)

    row <- recorded[recorded$IDpol == 102, ]

    expect_equal(row$RecordedCount, 2)
    expect_equal(row$RecordedAmount, 300)
    expect_false(anyDuplicated(recorded$IDpol) > 0)
})


test_that("all reconciliation groups are identified correctly", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    expect_identical(
        result$policies$ReconciliationGroup,
        c(
            "Zero reported and recorded counts",
            "Equal positive counts",
            "Positive reported count without severity",
            "Reported count exceeds recorded count",
            "Recorded count exceeds reported count",
            "Zero reported count with severity"
        )
    )
})


test_that("original policy information is preserved", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    expect_identical(
        result$policies[names(fixture$frequency)],
        fixture$frequency
    )

    expect_equal(nrow(result$policies), 6)

    expect_equal(
        sum(result$policies$Exposure),
        4.5
    )
})


test_that("eligible and unresolved policies are separated correctly", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    expect_equal(
        result$eligible$IDpol,
        c(101, 102, 104, 105)
    )

    expect_equal(
        result$quarantined$IDpol,
        c(103, 106)
    )

    expect_true(all(is.na(result$quarantined$ModelCount)))
    expect_true(all(is.na(result$quarantined$ModelLoss)))
    expect_false(anyNA(result$eligible$ModelLoss))
})


test_that("confirmed zero-count policies have zero model losses", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    row <- result$eligible[result$eligible$IDpol == 101, ]

    expect_equal(row$ModelCount, 0)
    expect_equal(row$ModelLoss, 0)
})


test_that("unequal positive counts use recorded severity experience", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    row <- result$eligible[result$eligible$IDpol == 104, ]

    expect_equal(row$ClaimNb, 2)
    expect_equal(row$ModelCount, 1)
    expect_equal(row$ModelLoss, 500)
    expect_equal(row$CountDifference, 1)
})


test_that("all severity observations and losses are conserved", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    expect_equal(nrow(result$eligible_severity), 5)
    expect_equal(nrow(result$quarantined_severity), 1)
    expect_equal(nrow(result$unmatched_severity), 1)

    expect_equal(
        sum(result$unmatched_severity$ClaimAmount),
        400
    )

    expect_equal(
        sum(result$eligible$ModelLoss),
        900
    )

    expect_equal(
        sum(result$policies$RecordedAmount) +
            sum(result$unmatched_severity$ClaimAmount),
        1350
    )
})


test_that("policy exposure is not duplicated during reconciliation", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    expect_equal(sum(result$eligible$Exposure), 3.75)
    expect_equal(sum(result$quarantined$Exposure), 0.75)

    expect_equal(
        sum(result$eligible$Exposure) +
            sum(result$quarantined$Exposure),
        sum(fixture$frequency$Exposure)
    )
})


test_that("actuarial quantities are calculated correctly", {

    fixture <- reconciliation_fixture()

    result <- reconcile_motor_data(
        fixture$frequency,
        fixture$severity
    )

    summary <- summarise_reconciliation(result)

    values <- setNames(
        summary$actuarial$Value,
        summary$actuarial$Metric
    )

    expect_equal(
        unname(values["Annual claim frequency"]),
        5 / 3.75
    )

    expect_equal(
        unname(values["Mean claim severity"]),
        180
    )

    expect_equal(
        unname(values["Annual recorded loss cost"]),
        240
    )

    expect_equal(
        unname(values["Annual claim frequency"]) *
            unname(values["Mean claim severity"]),
        unname(values["Annual recorded loss cost"])
    )
})


test_that("duplicate frequency identifiers are rejected", {

    fixture <- reconciliation_fixture()

    fixture$frequency$IDpol[2] <-
        fixture$frequency$IDpol[1]

    expect_error(
        reconcile_motor_data(
            fixture$frequency,
            fixture$severity
        ),
        "Duplicate frequency identifiers"
    )
})


test_that("invalid policy identifiers are rejected", {

    fixture <- reconciliation_fixture()

    fixture$frequency$IDpol[1] <- NA

    expect_error(
        reconcile_motor_data(
            fixture$frequency,
            fixture$severity
        ),
        "Invalid policy identifiers"
    )
})


test_that("non-positive exposures are rejected", {

    fixture <- reconciliation_fixture()

    fixture$frequency$Exposure[1] <- 0

    expect_error(
        reconcile_motor_data(
            fixture$frequency,
            fixture$severity
        ),
        "Invalid policy exposures"
    )
})


test_that("invalid reported claim counts are rejected", {

    fixture <- reconciliation_fixture()

    fixture$frequency$ClaimNb[1] <- -1

    expect_error(
        reconcile_motor_data(
            fixture$frequency,
            fixture$severity
        ),
        "Invalid reported claim counts"
    )

    fixture$frequency$ClaimNb[1] <- 0.5

    expect_error(
        reconcile_motor_data(
            fixture$frequency,
            fixture$severity
        ),
        "Invalid reported claim counts"
    )
})


test_that("invalid recorded claim amounts are rejected", {

    fixture <- reconciliation_fixture()

    fixture$severity$ClaimAmount[1] <- 0

    expect_error(
        reconcile_motor_data(
            fixture$frequency,
            fixture$severity
        ),
        "Invalid recorded claim amounts"
    )
})


test_that("an empty severity dataset is handled correctly", {

    fixture <- reconciliation_fixture()

    severity <- fixture$severity[0, , drop = FALSE]

    result <- reconcile_motor_data(
        fixture$frequency,
        severity
    )

    expect_equal(sum(result$policies$RecordedCount), 0)
    expect_equal(nrow(result$eligible), 2)
    expect_equal(nrow(result$quarantined), 4)
    expect_equal(nrow(result$unmatched_severity), 0)
})
