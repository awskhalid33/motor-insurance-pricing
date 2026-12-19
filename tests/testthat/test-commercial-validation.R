commercial_example <- function() {
    list(currency = "EUR", fixed_expense = 30, reinsurance_premium = 0,
         commission_rate = .10, variable_expense_rate = .05, profit_margin = .05,
         rate_change_thresholds = list(.10, .25), claims_inflation_stresses = c(.10, .20))
}

test_that("the annual quote covers fixed costs and premium-based charges", {
    cfg <- commercial_example()
    t <- commercial_terms(cfg)
    expect_equal(commercial_quote(300, t), 412.50)
    expect_equal(commercial_quote(c(0, 50), t), c(37.5, 100))
    expect_error(commercial_quote(c(1, NA_real_), t))
    expect_error(commercial_quote(-1, t))
    expect_error(commercial_terms(modifyList(cfg, list(profit_margin = .85))), "denominator")
    expect_error(commercial_terms(modifyList(cfg, list(fixed_expense = -1))))
    expect_error(commercial_terms(modifyList(cfg, list(reinsurance_premium = 1))))
    expect_error(commercial_terms(modifyList(cfg, list(commission_rate = Inf))))
})

test_that("the validation book fixes exposure-weighted premium factors", {
    a <- cbind(M0 = c(100, 200), M1 = c(200, 100), M2 = c(80, 70), M3 = c(50, 100))
    e <- c(.25, 1)
    f <- commercial_multipliers(a, e)
    expect_equal(f$Multiplier[1], 225/150)
    expect_equal(f$Multiplier[3], 2)
    expect_equal(f$ChallengerEUR * f$Multiplier, f$ReferenceEUR)
    expect_error(commercial_multipliers(a, c(1, 0)))
    expect_error(commercial_multipliers(a[, 4:1], e))
    expect_error(commercial_multipliers(a, c(1, NA)))
})

test_that("movement limits are strict and shares use policy counts", {
    z <- commercial_movement(rep(100, 7), c(74,75,90,100,110,125,126),
                             c(1,1,1,1,1,1,.1), rep(10, 7),
                             list(Age = c(rep("A", 3), rep("B", 4))), c(.1,.25))
    expect_equal(z$UpOver25Pct[1], 100/7)
    expect_equal(z$DownOver25Pct[1], 100/7)
    expect_equal(z$UpOver10Pct[1], 200/7)
    expect_equal(z$DownOver10Pct[1], 200/7)
    expect_equal(z$Within10Pct[1], 300/7)
    expect_equal(z$Policies, c(7,3,4))
    expect_equal(z$ReferenceEUR[1], 610)
    expect_equal(z$ChallengerEUR[1], sum(z$ChallengerEUR[-1]))
})

test_that("stress holds premiums fixed and distinguishes the two rate requirements", {
    z <- commercial_stress(412.50, 1, 300, commercial_terms(commercial_example()))
    expect_equal(z$MarginPct[1], 5)
    expect_equal(z$RestoreOriginalLRPct, c(0,10,20))
    expect_equal(z$ReachTargetMarginPct, 100 * c(0,30,60)/330)
    expect_equal(z$ResultEUR[3], z$ResultEUR[1] - 60)
    expect_error(commercial_stress(100, 1, 0, commercial_terms(commercial_example())))
})

test_that("observed losses cannot change the quotes or neutral multipliers", {
    t <- commercial_terms(commercial_example())
    a <- cbind(M0 = c(100, 200), M1 = c(200, 100), M2 = c(80, 70), M3 = c(50, 100))
    d <- data.frame(Exposure = c(.25,1), Loss = c(0, 80), DriverAge = c("A","B"),
                    VehiclePower = c("Low","Low"))
    m <- data.frame(Model = colnames(a), Policies = 2, ExpectedLoss = colSums(a*d$Exposure),
                    RecordedLoss = 80)
    f <- commercial_multipliers(commercial_quote(a,t), d$Exposure)
    z <- commercial_review(list(data = d, cost = a, metrics = m), t, f)
    d$Loss <- d$Loss * 2
    m$RecordedLoss <- 160
    u <- commercial_review(list(data = d, cost = a, metrics = m), t, f)
    expect_equal(z$factors, u$factors)
    expect_equal(z$portfolio$EarnedEUR, u$portfolio$EarnedEUR)
    expect_equal(z$portfolio$ObservedLRPct * 2, u$portfolio$ObservedLRPct)
    i <- z$movements$Basis == "Neutral" & z$movements$Factor == "Portfolio"
    expect_true(all(abs(z$movements$BookChangePct[i]) < 1e-9))
    expect_error(commercial_review(list(data = d, cost = a, metrics = m), t, f[5:1, ]))
    where <- tempfile()
    tryCatch({
        paths <- commercial_export(z, where)
        expect_true(all(file.exists(paths)))
        expect_equal(length(paths), 4)
    }, finally = unlink(where, recursive = TRUE))
})
