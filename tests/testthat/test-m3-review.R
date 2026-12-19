test_that("the F review preserves other claims on the largest policy", {
    n <- c(2, 0, 1)
    e <- c(.5, 1, .4)
    y <- c(1300, 0, 90)
    a <- c(.2, .1, .2)
    b <- c(.3, .1, .1)
    u <- c(400, 150, 110)
    v <- c(500, 150, 90)
    d <- m3_f_scores(n, e, y, a, b, u, v, 1, 1000)
    expect_equal(unname(sum(d[, 1]) / sum(e)), frequency_deviance(n, a / e, e))
    expect_equal(unname(sum(d[, 2]) / sum(e)), frequency_deviance(n, b / e, e))
    expect_equal(unname(sum(d[, 3]) / sum(e)), loss_cost_deviance(y, u, e))
    expect_equal(unname(sum(d[, 4]) / sum(e)), loss_cost_deviance(y, v, e))
    expect_equal(unname(sum(d[, 5]) / sum(e)), loss_cost_deviance(c(300, 0, 90), u, e))
    expect_equal(unname(sum(d[, 6]) / sum(e)), loss_cost_deviance(c(300, 0, 90), v, e))
    expect_equal(y, c(1300, 0, 90))
    expect_error(m3_f_scores(n, e, y, a, b, u, v, 1, 1400))
})

test_that("the paired F bootstrap uses common draws and preserves the random state", {
    d <- cbind(P1 = 1:20, PF = .75 * (1:20), T1 = 20:1, TF = 1.125 * (20:1),
               T1Stress = 1:20, TFStress = 1:20)
    set.seed(3)
    before <- .Random.seed
    x <- m3_f_bootstrap(d, 100L, .95, 42L)
    expect_identical(.Random.seed, before)
    expect_identical(x, m3_f_bootstrap(d, 100L, .95, 42L))
    expect_equal(x$GainPct, c(25, -12.5, 0))
    expect_equal(x$LowerPct, x$GainPct)
    expect_equal(x$UpperPct, x$GainPct)
    expect_equal(x$PositiveDrawPct, c(100, 0, 0))
    expect_error(m3_f_bootstrap(d, 0L, .95, 42L))
    d[, 1] <- 0
    expect_error(m3_f_bootstrap(d, 100L, .95, 42L), "Undefined relative gain")
})

test_that("F cell and segment totals reconcile and exclude held-out policies", {
    p <- data.frame(Partition = "train", Exposure = 1, VehBrand = "B1",
                    ModelCount = rep(0:1, 5), Fold = rep(1:5, 2))
    p$ModelLoss <- p$ModelCount * 100
    a <- rep(.3, 10)
    b <- rep(.4, 10)
    u <- rep(30, 10)
    v <- rep(40, 10)
    scores <- m3_f_scores(p$ModelCount, p$Exposure, p$ModelLoss, a, b, u, v, 2, 100)
    x <- list(scores = scores, expected1 = a, expected_f = b, cost1 = u, cost_f = v,
              largest_row = 2, largest_amount = 100)
    groups <- list(DriverAge = rep(c("A", "B"), each = 5), BonusMalus = rep("Low", 10),
                   VehiclePower = rep("High", 10))
    cfg <- list(evaluation = list(risk_groups = 10L))
    out <- m3_f_review(list(eligible = p), x, groups, cfg)
    expect_equal(nrow(out$cells), 2L)
    expect_equal(sum(out$cells$ContainsLargest), 1)
    expect_equal(sort(out$cells$MinFittingClaims), c(1, 2))
    expect_equal(sum(out$cells$Claims), 5)
    expect_equal(nrow(out$calibration), 5L)
    expect_equal(sum(out$calibration$Review), 0)
    p$Partition[1] <- "validation"
    expect_error(m3_f_review(list(eligible = p), x, groups, cfg))
})
