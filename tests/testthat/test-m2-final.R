m2_final_fixture <- function() {
    p <- data.frame(
        IDpol = 1:40, Fold = rep(1:5, 8), Partition = "train",
        Exposure = rep(c(.1, .5, .75, 1), 10),
        Area = rep(c("A", "B"), 20), VehPower = 6, VehAge = 2,
        DrivAge = 20:59, BonusMalus = 60, VehBrand = "B2",
        VehGas = "Diesel", Density = 350, Region = "R11"
    )
    p$Region[40] <- "R99"
    s <- p[c(1, 1:20), c("IDpol", "Fold", "Partition")]
    s$ClaimAmount <- c(100000, 100 * seq_len(20))
    p$ModelCount <- tabulate(s$IDpol, nbins = nrow(p))
    p$ModelLoss <- c(100100, 100 * (2:20), rep(0, 20))
    config <- list(project = list(seed = 42), cross_validation = list(folds = 5L),
                   large_losses = list(primary_quantile = .995))
    search <- function(kind) {
        a <- m2_design(config)[[kind]]
        a$Policies <- nrow(p)
        a$Exposure <- sum(p$Exposure)
        a$Claims <- nrow(s)
        a$MedianRounds <- 3L
        a$FrequencyDeviance <- a$SeverityDeviance <- seq_len(6)
        list(comparison = a, selected = a[1, , drop = FALSE],
             folds = data.frame(Candidate = "C01", AssessmentFold = 1:5,
                                BestRound = c(4L, 3L, 5L, 1L, 2L)))
    }
    list(training = list(eligible = p, severity = s), config = config,
         frequency_search = search("frequency"), severity_search = search("severity"))
}

test_that("M2 uses separate policy and claim encoders and the fitting excess", {
    a <- m2_final_fixture()
    model <- do.call(fit_m2_tariff, a)
    p <- a$training$eligible
    y <- a$training$severity$ClaimAmount
    cap <- as.numeric(quantile(y, .995, type = 7))
    expect_equal(model$threshold, cap)
    expect_equal(model$annual_loading, sum(pmax(0, y - cap)) / sum(p$Exposure))
    expect_equal(model$severity$params$base_score, mean(pmin(y, cap)))
    expect_equal(model$parameters$Rows, c(40, 21))
    expect_equal(model$parameters$Rounds, c(3, 3))
    expect_true(is.raw(model$frequency$bytes) && is.raw(model$severity$bytes))
    summary <- summarise_m2_training(a$training, model)
    expect_equal(summary$fallback$Region, c(0, 1))
    expect_equal(summary$metrics$RecordedLoss, sum(y))
    expect_equal(summary$metrics$ExcessLoss, sum(pmax(y - cap, 0)))
})

test_that("M2 reloads, scores without outcomes and scales counts with exposure", {
    a <- m2_final_fixture()
    model <- do.call(fit_m2_tariff, a)
    p <- a$training$eligible[rep(1, 3), ]
    p$IDpol <- 1:3
    p$Exposure <- c(.25, .5, 1)
    x <- p[, c("IDpol", "Exposure", pricing_predictors())]
    z <- predict_m2_tariff(unserialize(serialize(model, NULL)), x)
    expect_equal(z, predict_m2_tariff(model, p))
    expect_equal(z$AnnualFrequency, rep(z$AnnualFrequency[3], 3), tolerance = 1e-5)
    expect_equal(z$MeanSeverity, rep(z$MeanSeverity[3], 3))
    expect_equal(z$ExpectedLoss, z$ExpectedClaims * z$MeanSeverity +
                     p$Exposure * model$annual_loading)
    expect_error(predict_m2_tariff(model, rbind(x, x)))
    x$Exposure[2] <- 0
    expect_error(predict_m2_tariff(model, x), "Invalid exposure")
})

test_that("M2 rejects a changed selection, inconsistent losses and holdout records", {
    a <- m2_final_fixture()
    a$severity_search$folds$BestRound <- rep(4, 5)
    expect_error(do.call(fit_m2_tariff, a), "five-fold median")
    a <- m2_final_fixture()
    a$frequency_search$selected <- a$frequency_search$comparison[2, , drop = FALSE]
    expect_error(do.call(fit_m2_tariff, a), "pooled result")
    a <- m2_final_fixture()
    a$training$eligible$ModelLoss[1] <- 0
    expect_error(do.call(fit_m2_tariff, a))
    a <- m2_final_fixture()
    a$training$eligible$Partition[1] <- "validation"
    expect_error(do.call(fit_m2_tariff, a), "training records only")
    a <- m2_final_fixture()
    a$training$severity$Partition[1] <- "test"
    expect_error(do.call(fit_m2_tariff, a), "training records only")
})
