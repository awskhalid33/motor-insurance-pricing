validation_test_settings <- function() {
    list(tweedie_power = 1.5, bootstrap_iterations = 2000L,
         confidence_level = .95, minimum_deviance_improvement = .01,
         improvement_sensitivity = c(.005, .02), calibration_lower = .95,
         calibration_upper = 1.05, glm_preference_tolerance = .005,
         risk_groups = 10L, maximum_interactions = 2L)
}

test_that("the frozen settings are checked before evaluation", {
    cfg <- list(project = list(seed = 42), large_losses = list(primary_quantile = .995),
                evaluation = validation_test_settings())
    expect_equal(validation_settings(cfg)$bootstrap_iterations, 2000)
    cfg$evaluation$minimum_deviance_improvement <- .005
    expect_error(validation_settings(cfg), "minimum_deviance_improvement")
})

test_that("validation excludes test and training rows and reconciles repeated claims", {
    p <- data.frame(IDpol = 1:3, Partition = "validation", Fold = NA_integer_,
                    Exposure = 1, ModelEligible = TRUE, ModelCount = c(2, 0, 1),
                    ModelLoss = c(50, 0, 100))
    s <- data.frame(IDpol = c(3, 1, 1), ClaimAmount = c(100, 30, 20),
                    Partition = "validation", Fold = NA_integer_)
    check <- function(a, b) validation_owners(a, b, "validation")
    expect_equal(check(p, s), c(3, 1, 1))
    expect_error(validation_owners(p, s, "test"), "Unexpected")
    expect_error(check(transform(p, Partition = "test"), s), "partition")
    expect_error(check(p, transform(s, Partition = "train")), "partition")
    expect_error(check(p, transform(s, Fold = 1)), "fold")
    expect_error(check(p, transform(s, IDpol = c(4, 1, 1))), "ownership")
    expect_error(check(transform(p, ModelLoss = 1), s), "losses")
    expect_error(check(transform(p, ModelEligible = FALSE), s))
})

test_that("outcomes cannot reach the predictors and rates are annualised once", {
    x <- data.frame(IDpol = 1:2, Exposure = c(.25, 1), ModelLoss = 100,
                    ClaimNb = 1, Fold = 2, ModelCount = 1, Partition = "train")
    for (key in pricing_predictors()) x[[key]] <- 1
    x <- validation_features(x)
    expect_equal(ncol(x), 11)
    expect_false(any(c("ModelLoss", "ClaimNb", "Fold", "ModelCount", "Partition") %in% names(x)))
    z <- data.frame(IDpol = 1:2, Exposure = x$Exposure, ExpectedClaims = c(.025, .1),
                    AnnualFrequency = .1, MeanSeverity = 500, AnnualRiskCost = 70,
                    ExpectedLoss = c(17.5, 70))
    expect_equal(validation_align(z[2:1, ], x, 20)$IDpol, 1:2)
    expect_error(validation_align(transform(z, IDpol = 1), x, 20))
    expect_error(validation_align(transform(z, IDpol = 3:4), x, 20), "identifiers")
    expect_error(validation_align(transform(z, ExpectedClaims = .1), x, 20))
    expect_error(validation_align(z, x, 0))
})

test_that("the policy contributions reproduce weighted Tweedie deviance", {
    y <- c(0, 1000, 25, 0)
    e <- c(.05, .5, .75, 1)
    cost <- c(100, 500, 150, 60)
    expect_equal(sum(validation_contributions(y, e, cost)) / sum(e),
                 loss_cost_deviance(y, cost, e), tolerance = 1e-9)
    expect_error(validation_contributions(y, e, c(0, 1, 1, 1)))
})

test_that("all tariffs use the same bootstrap indices and restore the seed", {
    set.seed(43)
    before <- .Random.seed
    z <- cbind(a = 1:6, b = 2 * (1:6), c = 7 - (1:6))
    draws <- validation_draws(z, 50, 42)
    expect_identical(before, .Random.seed)
    expect_identical(draws, validation_draws(z, 50, 42))
    expect_equal(draws[, 2], 2 * draws[, 1])
    expect_equal(draws[, 1] + draws[, 3], rep(42, 50))
})

test_that("ties are retained and calibration uses the reference count", {
    band <- validation_bands(c(1, 1 + 1e-14, 1, 2), c(.5, .2, 1, 1), 10)
    expect_equal(length(unique(band[1:3])), 1)
    expect_true(band[4] > band[1])
    expect_true(m2_review_rule(1000, 100, 1, 1.11)$Review)
    expect_false(m2_review_rule(999, 100, 1, 1.11)$Review)
    expect_false(m2_review_rule(1000, 99, 1, 1.11)$Review)
    expect_false(m2_review_rule(1000, 100, 1, 1.10)$Review)
    expect_false(m2_review_rule(1000, 100, 1.10, 1.15)$Review)
})

test_that("the M1 gate, open interval bound and M3 preference are applied in order", {
    met <- data.frame(Model = paste0("M", 0:3), LossAE = c(1, .95, 1.05, 1))
    pairs <- data.frame(Reference = c("M0","M0","M0","M1","M1"),
                        Challenger = c("M1","M2","M3","M2","M3"),
                        GainPct = c(1, 3, 2, 2, 1.5), LowerPct = .05,
                        ChallengerDeviance = c(103, 100, 100.5, 100, 100.5))
    flags <- data.frame(Challenger = c("M1", "M2", "M3"), Review = FALSE)
    choose <- function() validation_gates(met, pairs, flags, validation_test_settings())
    expect_equal(choose()$ProvisionalPreference[1], "M3")
    expect_equal(choose()$ProvisionalPreference[7], "M0 provisional")
    pairs$ChallengerDeviance[5] <- 100.51
    expect_equal(choose()$ProvisionalPreference[1], "M2")
    pairs$LowerPct[5] <- 0
    flags$Review[2] <- TRUE
    expect_equal(choose()$ProvisionalPreference[1], "M1")
    flags$Review[1] <- TRUE
    expect_equal(choose()$ProvisionalPreference[1], "Review M1 calibration")
    met$LossAE[2] <- 1.051
    expect_equal(choose()$ProvisionalPreference[1], "M0 provisional")
})

test_that("the lift analysis removes just one individual claim in its sensitivity", {
    x <- list(data = data.frame(Exposure = c(1, .5), Claims = c(2, 0), Loss = c(500, 0),
                               Largest = c(400, 0)),
              cost = cbind(M1 = c(100, 100), M3 = c(90, 150)))
    tab <- validation_lift(x, list(settings = validation_test_settings()))
    expect_equal(sum(tab$Exposure * tab$ObservedCost), 500)
    expect_equal(sum(tab$Exposure * tab$CostWithoutPortfolioMaximum), 100)
    expect_equal(tab$RelativeCost, c(.9, 1.5))
})
