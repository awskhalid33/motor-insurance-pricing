# Create a synthetic motor insurance portfolio
audit_fixture <- function() {

    frequency <- data.frame(
        IDpol = c(101, 102, 103, 104),
        ClaimNb = c(0, 2, 1, 0),
        Exposure = c(1, 0.75, 1.20, 0.50)
    )

    severity <- data.frame(
        IDpol = c(102, 102, 104, 999),
        ClaimAmount = c(100, 200, 50, 400)
    )

    audit_motor_data(frequency, severity)
}

# Extract a specified value from an audit table
audit_value <- function(table, metric) {

    table$value[table$metric == metric]
}

test_that("policy identifiers are counted correctly", {

    audit <- audit_fixture()

    expect_equal(
        audit_value(audit$identifiers, "Frequency records"),
        4
    )

    expect_equal(
        audit_value(
            audit$identifiers,
            "Unique valid frequency identifiers"
        ),
        4
    )

    expect_equal(
        audit_value(
            audit$identifiers,
            "Repeated valid severity identifiers"
        ),
        1
    )
})

test_that("exposure and claim totals are calculated correctly", {

    audit <- audit_fixture()

    expect_equal(
        audit_value(audit$totals, "Total finite exposure"),
        3.45
    )

    expect_equal(
        audit_value(
            audit$totals,
            "Total finite reported claim counts"
        ),
        3
    )

    expect_equal(
        audit_value(
            audit$totals,
            "Total finite recorded claim amounts"
        ),
        750
    )
})

test_that("unusual exposures are identified", {

    audit <- audit_fixture()

    expect_equal(
        audit_value(
            audit$quality,
            "Exposures greater than one year"
        ),
        1
    )

    expect_equal(
        audit_value(audit$quality, "Non-positive exposures"),
        0
    )
})

test_that("unmatched severity records are identified", {

    audit <- audit_fixture()

    expect_equal(
        audit_value(
            audit$matching,
            "Unmatched severity records"
        ),
        1
    )

    expect_equal(
        audit_value(
            audit$matching,
            "Unique unmatched severity identifiers"
        ),
        1
    )
})

test_that("positive reported counts without severity are identified", {

    audit <- audit_fixture()

    expect_equal(
        audit_value(
            audit$matching,
            "Positive-count frequency records without severity"
        ),
        1
    )
})

test_that("unexpected severity records are identified", {

    audit <- audit_fixture()

    expect_equal(
        audit_value(
            audit$matching,
            "Zero-count frequency records with severity"
        ),
        1
    )
})

test_that("missing observations are counted correctly", {

    audit <- audit_fixture()

    expect_equal(sum(audit$missing_frequency$missing), 0)
    expect_equal(sum(audit$missing_severity$missing), 0)
})
