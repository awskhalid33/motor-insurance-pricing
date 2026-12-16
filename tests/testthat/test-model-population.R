# Create a portfolio with multiple claims and unresolved policies
population_fixture <- function() {

    frequency <- data.frame(
        IDpol = 101:106,
        ClaimNb = c(0, 2, 1, 1, 0, 1),
        Exposure = c(1, 0.75, 0.5, 0.8, 1, 0.5)
    )

    severity <- data.frame(
        IDpol = c(102, 102, 104, 106, 999),
        ClaimAmount = c(100, 200, 500, 600, 400)
    )

    assignments <- data.frame(
        IDpol = 101:106,
        Partition = c(
            "train", "train", "train",
            "validation", "validation", "test"
        ),
        Fold = c(1L, 2L, 3L, NA, NA, NA)
    )

    list(
        reconciliation = reconcile_motor_data(
            frequency,
            severity
        ),
        assignments = assignments
    )
}


test_that("training policies are selected correctly", {

    fixture <- population_fixture()

    result <- select_model_partition(
        fixture$reconciliation,
        fixture$assignments,
        "train"
    )

    expect_equal(result$policies$IDpol, 101:103)
    expect_equal(result$eligible$IDpol, 101:102)
    expect_equal(result$quarantined$IDpol, 103)
})


test_that("all claims inherit their corresponding policy fold", {

    fixture <- population_fixture()

    result <- select_model_partition(
        fixture$reconciliation,
        fixture$assignments,
        "train"
    )

    expect_equal(result$severity$IDpol, c(102, 102))
    expect_equal(result$severity$Fold, c(2, 2))
    expect_true(all(result$severity$Partition == "train"))

    expect_equal(
        sum(result$severity$ClaimAmount),
        sum(result$eligible$ModelLoss)
    )
})


test_that("validation and test observations have no training folds", {

    fixture <- population_fixture()

    for (partition in c("validation", "test")) {

        result <- select_model_partition(
            fixture$reconciliation,
            fixture$assignments,
            partition
        )

        expect_true(all(is.na(result$policies$Fold)))
        expect_true(all(is.na(result$severity$Fold)))

        expect_true(
            all(result$severity$Partition == partition)
        )
    }
})


test_that("policy partitions are mutually exclusive", {

    fixture <- population_fixture()

    partitions <- lapply(
        c("train", "validation", "test"),
        function(partition) {

            select_model_partition(
                fixture$reconciliation,
                fixture$assignments,
                partition
            )
        }
    )

    ids <- unlist(
        lapply(
            partitions,
            function(x) x$policies$IDpol
        )
    )

    expect_false(anyDuplicated(ids) > 0)
    expect_equal(sort(ids), 101:106)
})


test_that("missing policy assignments are rejected", {

    fixture <- population_fixture()

    expect_error(
        select_model_partition(
            fixture$reconciliation,
            fixture$assignments[-1, ],
            "train"
        ),
        "Policy assignments are inconsistent"
    )
})


test_that("duplicate policy assignments are rejected", {

    fixture <- population_fixture()

    fixture$assignments$IDpol[2] <- 101

    expect_error(
        select_model_partition(
            fixture$reconciliation,
            fixture$assignments,
            "train"
        ),
        "Policy assignments are inconsistent"
    )
})


test_that("invalid partition labels are rejected", {

    fixture <- population_fixture()

    fixture$assignments$Partition[1] <- "unknown"

    expect_error(
        select_model_partition(
            fixture$reconciliation,
            fixture$assignments,
            "train"
        ),
        "Invalid partition assignments"
    )
})


test_that("fold assignments outside training are rejected", {

    fixture <- population_fixture()

    fixture$assignments$Fold[4] <- 1L

    expect_error(
        select_model_partition(
            fixture$reconciliation,
            fixture$assignments,
            "train"
        ),
        "Invalid cross-validation assignments"
    )
})
