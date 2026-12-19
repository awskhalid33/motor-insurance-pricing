impact_example <- function() {
    terms <- commercial_terms(list(currency = "EUR", fixed_expense = 30,
        reinsurance_premium = 0, commission_rate = .10, variable_expense_rate = .05,
        profit_margin = .05, rate_change_thresholds = c(.1, .25),
        claims_inflation_stresses = c(.1, .2)))
    # Both books earn EUR 250. The first policy gains EUR 50 and the other loses EUR 50.
    price <- cbind(M0 = c(100,100), M1 = c(100,100), M2 = c(200,75), M3 = c(100,100))
    cost <- price * .8 - 30
    d <- data.frame(Exposure = c(.5,2), Loss = c(125,70), Largest = c(100,0),
                    DriverAge = c("A","B"), VehiclePower = c("Low","Low"))
    m <- data.frame(Model = colnames(price), Policies = 2,
                    ExpectedLoss = colSums(cost * d$Exposure), RecordedLoss = sum(d$Loss))
    scored <- list(data = d, cost = cost, metrics = m)
    f <- commercial_multipliers(price,d$Exposure)
    list(scored = scored, terms = terms, review = commercial_review(scored,terms,f))
}

test_that("the transfer counts one side and uses earned premium", {
    x <- do.call(commercial_impact, impact_example())$neutral_transfers
    r <- x[x$Reference == "M1" & x$Challenger == "M2", ]
    expect_equal(r$IncreasesEUR, 50)
    expect_equal(r$DecreasesEUR, 50)
    expect_equal(r$TransferPct, 20)
    expect_equal(r$Beyond10, 2)
    expect_equal(r$Beyond25, 1)
    expect_equal(r$Down25, 0)
    expect_true(all(x$TransferPct[x$Challenger == "M3"] == 0))
})

test_that("the influence check retains other claims on the same policy", {
    x <- do.call(commercial_impact, impact_example())$margin_influence
    expect_equal(x$WithoutMaxEUR - x$ResultEUR, rep(100,4))
    expect_equal(x$WithoutMaxMarginPct - x$MarginPct, rep(40,4))
    expect_equal(x$WithoutMaxTargetRateChangePct, rep(-15,4))
})

test_that("inconsistent largest claims and movement counts are rejected", {
    a <- impact_example()
    a$scored$data$Largest <- c(100,5)
    expect_error(do.call(commercial_impact,a))
    a$scored$data$Largest <- c(130,0)
    expect_error(do.call(commercial_impact,a))
    a <- impact_example()
    a$review$movements$UpOver25Pct <- 50.5
    expect_error(do.call(commercial_impact,a))
})
