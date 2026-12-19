m2_severity_fixture <- function() {
    i <- seq_len(500L)
    p <- data.frame(IDpol = i, Fold = (i - 1L) %% 5L + 1L, Partition = "train",
                    Exposure = (i %% 7 + 1) / 7, ModelCount = as.integer(i %% 3 == 0),
                    Area = "A", VehBrand = "B1", VehGas = "Diesel", Region = "R11",
                    VehPower = 6, VehAge = 3, DrivAge = 40, Density = 100, BonusMalus = 50)
    p$ModelCount[1L] <- 2L
    p$Region[1L] <- "R99"
    owner <- rep(i, p$ModelCount)
    s <- p[owner, c("IDpol", "Fold", "Partition")]
    s$ClaimAmount <- c(100000, 250, 500 + seq_len(nrow(s) - 2L))
    p$ModelLoss <- 0
    amounts <- rowsum(s$ClaimAmount, owner)
    p$ModelLoss[as.integer(rownames(amounts))] <- amounts[, 1L]
    list(training = list(eligible = p, severity = s),
         config = list(project = list(seed = 42), cross_validation = list(folds = 5L),
                       large_losses = list(primary_quantile = 0.995),
                       evaluation = list(tweedie_power = 1.5)))
}

test_that("individual claims are capped within fitting folds and predictions exclude outcomes", {
    x <- m2_severity_fixture()
    t <- x$training
    set.seed(2026L)
    seed <- .Random.seed
    a <- m2_severity_fold(t, x$config, "C01", 1L)
    expect_identical(seed, .Random.seed)
    s <- t$severity
    cap <- function(y) as.numeric(quantile(y, 0.995, type = 7))
    expect_equal(a$metrics$InitialThreshold, cap(s$ClaimAmount[s$Fold %in% 3:5]))
    expect_equal(a$metrics$Threshold, cap(s$ClaimAmount[s$Fold != 1L]))
    expect_equal(a$metrics$AssessmentClaims, sum(s$Fold == 1L))
    expect_equal(a$metrics$ObservedCapped,
                 sum(pmin(s$ClaimAmount[s$Fold == 1L], a$metrics$Threshold)))
    expect_equal(a$metrics$BestRound, which.min(a$history$GammaDeviance))
    expect_equal(nrow(a$predictions), 100L)
    expect_equal(unname(a$fallback["AssessmentPolicies", "Region"]), 1L)
    expect_true(all(a$predictions$MeanSeverity > 0))
    t$severity$ClaimAmount[2L] <- 100
    t$eligible$ModelLoss[1L] <- t$eligible$ModelLoss[1L] - 150
    b <- m2_severity_fold(t, x$config, "C01", 1L)
    expect_equal(a$predictions, b$predictions)
    expect_equal(a$history, b$history)
    expect_equal(a$metrics$Threshold, b$metrics$Threshold)
    expect_equal(a$metrics$AnnualExcessLoading, b$metrics$AnnualExcessLoading)
    expect_equal(a$metrics$ObservedCapped - b$metrics$ObservedCapped, 150)
})

test_that("only valid training claims and candidate specifications are accepted", {
    x <- m2_severity_fixture()
    expect_error(m2_severity_fold(x$training, x$config, "C07", 1L))
    x$training$severity$ClaimAmount[1L] <- 0
    expect_error(m2_severity_fold(x$training, x$config, "C01", 1L))
    x$training$severity$ClaimAmount[1L] <- 100000
    x$training$eligible$Partition[1L] <- "validation"
    expect_error(m2_severity_fold(x$training, x$config, "C01", 1L), "training records")
})

test_that("claim weighting, ties and policy-level risk costs reconcile", {
    x <- m2_severity_fixture()
    t <- x$training
    p <- t$eligible
    # Reuse each fold to construct an exact tie across six candidates.
    base <- lapply(1:5, function(k) m2_severity_fold(t, x$config, "C01", k))
    runs <- list()
    for (id in m2_design(x$config)$severity$Candidate) for (r in base) {
        r$metrics$Candidate <- id
        runs[[length(runs) + 1L]] <- r
    }
    a <- summarise_m2_severity(rev(runs), t, x$config)
    expect_identical(a$selected$Candidate, "C01")
    expect_identical(a$predictions$IDpol, p$IDpol)
    m <- a$folds[1:5, ]
    expect_equal(a$selected$SeverityDeviance,
                 weighted.mean(m$SeverityDeviance, m$AssessmentClaims))
    expect_equal(a$selected$MedianRounds, median(m$BestRound))
    expect_error(summarise_m2_severity(runs[-1], t, x$config), "exactly once")
    bad <- runs
    bad[[1]]$predictions$IDpol[1] <- -1
    expect_error(summarise_m2_severity(bad, t, x$config), "coverage")
    f <- list(predictions = data.frame(IDpol = p$IDpol, Fold = p$Fold, Exposure = p$Exposure,
                                       AnnualFrequency = 0.1, ExpectedClaims = p$Exposure * 0.1))
    ref <- data.frame(IDpol = p$IDpol, AnnualRiskCost = 100, ReferenceCost = 120)
    d <- loss_cost_deviance(p$ModelLoss, ref$AnnualRiskCost, p$Exposure)
    act <- list(selected_cv = list(predictions = ref, overall = data.frame(TweedieDeviance = d)))
    result <- m2_training_costs(t, f, a, act, x$config)
    expect_equal(result$overall$ObservedLoss, sum(t$severity$ClaimAmount))
    expect_equal(result$predictions$ExpectedLoss,
                 p$Exposure * (0.1 * a$predictions$MeanSeverity + a$predictions$AnnualExcessLoading))
    expect_equal(sum(result$folds$ExpectedLoss), result$overall$ExpectedLoss)
    directory <- tempfile()
    tryCatch({
        paths <- export_m2_severity(a, result, directory)
        expect_equal(length(paths), 6L)
        expect_false(any(vapply(paths, function(path) {
            "IDpol" %in% names(utils::read.csv(path))
        }, logical(1))))
    }, finally = unlink(directory, recursive = TRUE))
})
