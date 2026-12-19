test_that("M1 risk bands preserve ties and do not depend on row order", {
    x <- c(30, 10, 20, 20, 40)
    e <- c(1, 1, 1, 5, 2)
    bands <- m2_reference_bands(x, e, 10)
    expect_equal(bands, c(8L, 1L, 5L, 5L, 10L))
    expect_equal(rev(m2_reference_bands(rev(x), rev(e), 10)), bands)
    expect_error(m2_reference_bands(x, e * 0, 10))
    expect_error(m2_reference_bands(x, e, 0))
})

test_that("calibration review requires both support and deterioration", {
    rule <- m2_review_rule(c(1000, 999, 2000, 1000, 1000, 1000, 1000),
                           c(100, 100, 99, 100, 100, 100, 100),
                           c(1, 1, 1, 1, 1, 1.10, 0.98),
                           c(1.20, 1.20, 0.70, 1.10, 0.90, 1.15, 0.80))
    expect_identical(rule$Supported, c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE))
    expect_identical(rule$Deterioration, c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))
    expect_identical(rule$Review, c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))
})

test_that("bootstrap resampling retains policy pairs", {
    z <- m2_segment_intervals(c(0, 30, 80), c(1, 2, 1), c(10, 30, 20),
                              c(10, 30, 20), 100, 0.95)
    expect_equal(z$M1Lower, z$M2Lower)
    expect_equal(z$M1Upper, z$M2Upper)
    expect_equal(z$ChangeLower, 0)
    expect_equal(z$ChangeUpper, 0)
})

test_that("the three loss gaps reconcile and validation records are rejected", {
    p <- data.frame(IDpol = 1:10, Fold = rep(1:5, 2), Partition = "train",
                    Exposure = 1, ModelCount = c(rep(1L, 5), rep(0L, 5)),
                    ModelLoss = c(rep(100, 5), rep(0, 5)), VehBrand = "B11")
    s <- p[1:5, c("IDpol", "Fold", "Partition")]
    s$ClaimAmount <- 100
    cfg <- list(project = list(seed = 42L), large_losses = list(primary_quantile = 0.995),
                evaluation = list(risk_groups = 10L, bootstrap_iterations = 20L,
                                  confidence_level = 0.95))
    groups <- list(DriverAge = rep("25-34", 10), VehiclePower = rep("6-7", 10))
    act <- list(selected_cv = list(predictions = data.frame(IDpol = 1:10, AnnualRiskCost = 50)))
    z <- data.frame(IDpol = p$IDpol, Fold = p$Fold, ExpectedClaims = 0.4,
                    MeanSeverity = 100, AnnualExcessLoading = 0, AnnualRiskCost = 40)
    cv <- list(predictions = z[10:1, ], overall = data.frame(ExpectedLoss = 400, M2LossAE = 1.25))
    run <- function(data) m2_training_diagnostics(
        list(eligible = data, severity = s), act, cv, cfg, groups, rep(0.5, 10))
    set.seed(55)
    original <- .Random.seed
    result <- run(p)
    expect_identical(.Random.seed, original)
    tab <- result$calibration
    expect_equal(nrow(tab), 4L)
    expect_equal(tab$TotalGap, rep(10, 4))
    expect_equal(tab$FrequencyGap, tab$TotalGap)
    expect_equal(tab$SeverityGap + tab$ExcessGap, rep(0, 4))
    expect_true(all(tab$Deterioration))
    expect_false(any(tab$Review))
    expect_equal(nrow(result$intervals), 4L)
    expect_equal(result$residuals$Rows, c(10L, 5L))
    p$Partition[1] <- "validation"
    expect_error(run(p), "training records")
})
