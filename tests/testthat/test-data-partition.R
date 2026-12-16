# Create a small reproducible policy population
partition_fixture <- function(ids = 1:20, seed = 42L) {

    create_policy_split(
        policy_ids = ids,
        proportions = c(
            train = 0.70,
            validation = 0.15,
            test = 0.15
        ),
        folds = 5L,
        seed = seed
    )
}


test_that("partition sizes agree with the specified proportions", {

    result <- partition_fixture()

    expect_equal(sum(result$Partition == "train"), 14)
    expect_equal(sum(result$Partition == "validation"), 3)
    expect_equal(sum(result$Partition == "test"), 3)
})


test_that("all original policies are retained exactly once", {

    result <- partition_fixture()

    expect_equal(nrow(result), 20)
    expect_equal(result$IDpol, 1:20)
    expect_false(anyDuplicated(result$IDpol) > 0)
    expect_false(anyNA(result$Partition))
})


test_that("partition assignments are reproducible", {

    first <- partition_fixture()
    second <- partition_fixture()

    expect_identical(first, second)
})


test_that("partition assignments do not depend on row order", {

    first <- partition_fixture(1:20)
    second <- partition_fixture(20:1)

    expect_identical(first, second)
})


test_that("different seeds produce different assignments", {

    first <- partition_fixture(seed = 42L)
    second <- partition_fixture(seed = 43L)

    expect_false(identical(first, second))
})


test_that("cross-validation is restricted to training policies", {

    result <- partition_fixture()

    training <- result$Partition == "train"

    expect_false(anyNA(result$Fold[training]))
    expect_true(all(is.na(result$Fold[!training])))

    expect_equal(
        sort(unique(result$Fold[training])),
        1:5
    )
})


test_that("training cross-validation folds are balanced", {

    result <- partition_fixture()

    counts <- as.integer(table(result$Fold))

    expect_equal(sum(counts), 14)
    expect_equal(length(counts), 5)
    expect_true(max(counts) - min(counts) <= 1)
})


test_that("duplicate policy identifiers are rejected", {

    expect_error(
        partition_fixture(c(1:19, 19)),
        "Invalid or duplicate policy identifiers"
    )
})


test_that("invalid policy identifiers are rejected", {

    expect_error(
        partition_fixture(c(1:19, NA)),
        "Invalid or duplicate policy identifiers"
    )
})


test_that("invalid partition proportions are rejected", {

    expect_error(
        create_policy_split(
            policy_ids = 1:20,
            proportions = c(
                train = 0.7,
                validation = 0.2,
                test = 0.2
            )
        ),
        "Invalid partition proportions"
    )
})


test_that("invalid cross-validation fold counts are rejected", {

    expect_error(
        create_policy_split(
            policy_ids = 1:20,
            proportions = c(
                train = 0.7,
                validation = 0.15,
                test = 0.15
            ),
            folds = 1
        ),
        "Invalid number of folds"
    )
})


test_that("insufficient policy populations are rejected", {

    expect_error(
        partition_fixture(1:3),
        "Insufficient policies for partitioning"
    )
})


test_that("partitioning preserves the random generator state", {

    set.seed(123)

    original_seed <- .Random.seed
    original_kind <- RNGkind()

    partition_fixture()

    expect_identical(.Random.seed, original_seed)
    expect_identical(RNGkind(), original_kind)
})
