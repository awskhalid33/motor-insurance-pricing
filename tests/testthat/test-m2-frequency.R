# A deterministic training fixture. Every fifth policy is in the same fold.
m2_frequency_example <- function() {
    i <- 1:2000
    group <- (i - 1L) %/% 5L
    p <- data.frame(
        IDpol = i, Partition = "train", Fold = (i - 1L) %% 5L + 1L,
        Exposure = (group %% 4L + 1) / 4,
        ModelCount = as.integer(group %% 10L %in% c(1L, 3L, 7L)),
        Area = ifelse(group %% 3L == 0, "B", "A"),
        VehPower = 5 + group %% 4L, VehAge = group %% 10L,
        DrivAge = 21 + group %% 30L, BonusMalus = 50 + group %% 5L,
        VehBrand = "B1", VehGas = "Diesel", Density = 500, Region = "R11"
    )
    # Introduce a level confined to the assessment fold.
    p$Region[1] <- "R99"
    s <- p[p$ModelCount > 0, c("IDpol", "Partition", "Fold")]
    s$ClaimAmount <- 1500
    list(eligible = p, severity = s)
}

test_that("M2 frequency parameters follow the prescribed design", {
    cfg <- list(project = list(seed = 42), cross_validation = list(folds = 5L),
                large_losses = list(primary_quantile = 0.995))
    plan <- m2_design(cfg)
    a <- m2_frequency_params(plan, "C01")
    b <- m2_frequency_params(plan, "C06")
    expect_equal(a$objective, "count:poisson")
    expect_equal(a$max_depth, 2L)
    expect_equal(a$min_child_weight, 50)
    expect_equal(b$max_depth, 4L)
    expect_equal(b$min_child_weight, 10)
    expect_error(m2_frequency_params(plan, "C07"), "Unknown frequency")
})

test_that("frequency training excludes overlapping policies and invalid exposures", {
    p <- m2_frequency_example()$eligible
    enc <- fit_m2_encoder(p)
    expect_error(m2_frequency_matrix(transform(p, Exposure = 0), enc, 1L))
    expect_error(m2_frequency_matrix(transform(p, Partition = "test"), enc, 1L))
    expect_error(m2_frequency_stopping(p, p, NULL, NULL), "overlap")
    expect_error(m2_frequency_refit(p, p, NULL, NULL, 3L), "overlap")
})

test_that("assessment responses cannot alter stopping or refit predictions", {
    cfg <- list(project = list(seed = 42), cross_validation = list(folds = 5L),
                large_losses = list(primary_quantile = 0.995))
    x <- m2_frequency_example()
    set.seed(302L)
    seed <- .Random.seed
    a <- m2_frequency_fold(x, cfg, "C01", 1L)
    expect_identical(.Random.seed, seed)
    expect_equal(a$metrics$BestRound, which.min(a$history$PoissonDeviance))
    expect_equal(a$metrics$RoundsEvaluated, min(a$metrics$BestRound + 40L, 600L))
    expect_equal(a$metrics$AssessmentPolicies, 400L)
    expect_equal(a$metrics$StoppingFold, 2L)
    expect_equal(unname(a$fallback["Assessment", "Region"]), 1)
    pred <- a$predictions
    expect_identical(pred$IDpol, x$eligible$IDpol[x$eligible$Fold == 1L])
    expect_equal(pred$AnnualFrequency * pred$Exposure, pred$ExpectedClaims)
    expect_true(all(pred$ExpectedClaims > 0))
    # Add a claim only to the assessment fold. Keep the two tables consistent.
    x$eligible$ModelCount[1] <- x$eligible$ModelCount[1] + 1L
    x$severity <- rbind(x$severity, data.frame(IDpol = 1L, Partition = "train",
                                             Fold = 1L, ClaimAmount = 900))
    b <- m2_frequency_fold(x, cfg, "C01", 1L)
    expect_equal(a$history, b$history, tolerance = 1e-7)
    expect_equal(a$predictions, b$predictions, tolerance = 1e-7)
    expect_equal(a$metrics$Claims + 1, b$metrics$Claims)
})
