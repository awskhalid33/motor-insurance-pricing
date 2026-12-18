m1_exposure_fixture <- function() {
    data.frame(IDpol = 1:6, Exposure = c(1/12, 0.25, 0.5, 1, 1.1, 0.05),
               ModelCount = c(1, 0, 2, 0, 1, 0), Fold = c(1, 2, 1, 2, 1, 2),
               Partition = "train")
}

test_that("exposure boundaries and pooled ratios use the correct denominators", {
    p <- m1_exposure_fixture()
    expected <- c(0.25, 0.5, 1, 1, 0.75, 0.5)
    result <- m1_exposure_tables(p, expected)
    a <- result$exposure_cv
    expect_equal(a$Policies, c(2, 1, 1, 1, 1))
    expect_equal(a$AE[1], 1 / 0.75)
    expect_equal(a$FoldsAboveOne[1], 1)
    expect_equal(a$FoldsObserved[1], 2)
    expect_equal(sum(a$ExposurePct), 100)
    expect_equal(sum(a$PolicyPct), 100)
    expect_equal(sum(a$PearsonPct), 100)
    expect_equal(sum(a$PearsonSum), sum((p$ModelCount - expected)^2 / expected))
    expect_equal(sum(result$exposure_cv_folds$Expected), sum(expected))
})

test_that("the exposure diagnostic rejects invalid inputs", {
    p <- m1_exposure_fixture()
    expect_error(m1_exposure_tables(p, rep(0, 6)))
    expect_error(m1_exposure_tables(p, rep(1, 5)))
    expect_error(m1_exposure_tables(transform(p, Partition = "test"), rep(1, 6)))
    expect_error(m1_exposure_tables(transform(p, Exposure = 0), rep(1, 6)))
    expect_error(m1_exposure_tables(transform(p, IDpol = 1), rep(1, 6)))
})

test_that("out-of-fold predictions are aligned by policy and exposure is applied once", {
    p <- m1_exposure_fixture()
    s <- p[c(1, 3, 3, 5), c("IDpol", "Fold", "Partition")]
    rate <- seq(0.1, 0.6, by = 0.1)
    pred <- data.frame(IDpol = p$IDpol, AnnualFrequency = rate, Fold = p$Fold)
    cv <- list(predictions = pred[6:1, ], overall = data.frame(
        FrequencyDeviance = frequency_deviance(p$ModelCount, rate, p$Exposure)
    ))
    cfg <- list(cross_validation = list(folds = 2L))
    training <- list(eligible = p, severity = s)
    get_counts <- function(cv) m1_expected_claims(training, list(selected_cv = cv), cfg)
    expect_equal(get_counts(cv), rate * p$Exposure)
    cv$predictions$ExpectedClaims <- rev(rate * p$Exposure)
    expect_equal(get_counts(cv), rate * p$Exposure)
    cv$predictions$ExpectedClaims[1] <- 50
    expect_error(get_counts(cv))
    cv$predictions$ExpectedClaims <- NULL
    cv$predictions$Fold[1] <- 1L
    expect_error(get_counts(cv))
})

test_that("a perfect fit has no defined share of the Pearson statistic", {
    p <- transform(m1_exposure_fixture(), ModelCount = 1)
    a <- m1_exposure_tables(p, rep(1, 6))$exposure_cv
    expect_true(all(is.na(a$PearsonPct)))
    expect_true(all(a$AE == 1))
})
