test_that("the two allowances recover the same fitting excess", {
    z <- m2_tail_allowances(c(50, 200, 500), 150, 100, 8)
    expect_equal(z$excess, 400)
    expect_equal(z$flat, 4)
    expect_equal(z$linked, 50)
    expect_equal(z$flat * 100, z$linked * 8)
    uncapped <- m2_tail_allowances(c(50, 200, 500), Inf, 100, 8)
    expect_equal(unlist(uncapped, use.names = FALSE), rep(0, 3))
    expect_error(m2_tail_allowances(10, 100, 0, 1))
    expect_error(m2_tail_allowances(10, 100, 1, 0))
    expect_error(m2_tail_allowances(NA_real_, 100, 1, 1))
})

test_that("the assessment outcomes cannot change the fitted allowances or risk costs", {
    i <- 1:500
    p <- data.frame(IDpol = i, Fold = (i - 1L) %% 5L + 1L, Partition = "train",
                    Exposure = (i %% 7 + 1) / 7, ModelCount = as.integer(i %% 3 == 0),
                    Area = "A", VehBrand = "B1", VehGas = "Diesel", Region = "R11",
                    VehPower = 6, VehAge = 3, DrivAge = 40, Density = 100, BonusMalus = 50)
    s <- p[p$ModelCount > 0, c("IDpol", "Partition", "Fold")]
    s$ClaimAmount <- 100 + seq_len(nrow(s))
    s$ClaimAmount[1] <- 10000
    t <- list(eligible = p, severity = s)
    cfg <- list(project = list(seed = 42), cross_validation = list(folds = 5L),
                large_losses = list(primary_quantile = 0.995, sensitivity_quantiles = c(0.99, 1)),
                evaluation = list(tweedie_power = 1.5))
    plan <- m2_design(cfg)
    fit <- p$Fold != 1L
    cnt <- m2_frequency_refit(p[fit, ], p[!fit, ], m2_frequency_params(plan, "C06"), plan, 3L)
    amounts <- s$ClaimAmount[s$Fold != 1L]
    cap <- as.numeric(quantile(amounts, 0.995, type = 7))
    freq <- list(selected = data.frame(Candidate = "C06"),
                 folds = data.frame(Candidate = "C06", AssessmentFold = 1L, BestRound = 3L))
    sev <- list(selected = data.frame(Candidate = "C03"),
                folds = data.frame(Candidate = "C03", AssessmentFold = 1L,
                                   BestRound = 2L, Threshold = cap))
    pred <- p[, c("IDpol", "Fold", "Exposure")]
    pred$ExpectedClaims <- 1
    pred$ExpectedClaims[!fit] <- cnt$expected
    pred$AnnualFrequency <- pred$ExpectedClaims / pred$Exposure
    pred$AnnualExcessLoading <- sum(pmax(amounts - cap, 0)) / sum(p$Exposure[fit])
    pred$MeanSeverity <- 200
    pred$AnnualRiskCost <- pred$AnnualFrequency * 200 + pred$AnnualExcessLoading
    run <- function(x, z) m2_sensitivity_fold(x, cfg, freq, sev, list(predictions = z), 1L)
    set.seed(123)
    seed <- .Random.seed
    a <- run(t, pred)
    expect_identical(.Random.seed, seed)
    expect_equal(length(a$results), 5L)
    expect_equal(a$results[[1]]$risk, pred$AnnualRiskCost[!fit])
    expect_equal(a$results[[5]]$audit$ExcessLoss, 0)
    expect_equal(a$results[[5]]$audit$Threshold, Inf)
    expect_equal(a$results[[3]]$audit$Threshold, as.numeric(quantile(amounts, 0.99, type = 7)))
    t$severity$ClaimAmount[t$severity$Fold == 1L] <- 1e6
    expect_equal(run(t, pred), a)
    pred$AnnualRiskCost[1] <- pred$AnnualRiskCost[1] + 50
    expect_error(run(t, pred), "reconcile")
    t$eligible$Partition[1] <- "test"
    expect_error(run(t, pred), "training records")
})
