m3_screen_fixture <- function() {
    p <- data.frame(IDpol = 1:20, Exposure = rep(c(.25, 1), 10),
                    Fold = rep(1:5, 4), Partition = "train")
    s <- p[c(1:10, 1:5), c("IDpol", "Fold", "Partition")]
    s$ClaimAmount <- c(10000, 2:15 * 20)
    owner <- match(s$IDpol, p$IDpol)
    p$ModelCount <- tabulate(owner, nbins = 20)
    p$ModelLoss <- c(10000 + 220, (2:5 + 12:15) * 20, 6:10 * 20, rep(0, 10))
    rotations <- lapply(1:5, function(k) {
        a <- p$Fold == k
        amounts <- s$ClaimAmount[s$Fold != k]
        cap <- as.numeric(quantile(amounts, .995, type = 7))
        loading <- sum(pmax(amounts - cap, 0)) / sum(p$Exposure[!a])
        list(predictions = data.frame(IDpol = p$IDpol[a], Fold = k, Frequency = .9,
                                      Severity = 150, Loading = loading, Cap = cap),
             support = data.frame(Fold = k))
    })
    z <- do.call(rbind, lapply(rotations, function(r) r$predictions))
    z <- z[match(p$IDpol, z$IDpol), ]
    rate <- rep(1.1, nrow(p))
    base <- rate * 220 + z$Loading
    cv <- list(
        predictions = data.frame(IDpol = p$IDpol, Fold = p$Fold, AnnualRiskCost = base),
        overall = data.frame(
            FrequencyDeviance = frequency_deviance(p$ModelCount, rate, p$Exposure),
            SeverityDeviance = severity_deviance(pmin(s$ClaimAmount, z$Cap[owner]), rep(220, nrow(s))),
            TweedieDeviance = loss_cost_deviance(p$ModelLoss, base, p$Exposure)
        )
    )
    list(training = list(eligible = p, severity = s),
         selection = list(preferred = data.frame(Geography = "area", Transformation = "grouped"),
                          selected_cv = cv),
         config = list(large_losses = list(primary_quantile = .995),
                       evaluation = list(tweedie_power = 1.5)),
         rotations = rotations, expected = rate * p$Exposure)
}

test_that("the two proposed interactions retain all eight main effects", {
    x <- expand.grid(DriverAge = 1:2, VehiclePower = 1:2, VehicleAge = 1:2,
                     BonusMalus = 1:2, Area = 1:2, VehicleBrand = 1:2,
                     VehicleFuel = 1:2, Region = 1:2)
    y <- 1 + as.numeric(x$DriverAge == x$BonusMalus)
    f <- m3_screen_fit(x, y, rep(1, nrow(x)), "frequency")
    amount <- 100 + 40 * (x$VehicleAge == x$DriverAge) + ifelse(x$Area == x$Region, 10, -10)
    g <- m3_screen_fit(x, amount, NULL, "severity")
    expect_equal(f$fit$rank, 10L)
    expect_equal(g$fit$rank, 10L)
    expect_setequal(names(f$fit$xlevels), names(x))
    expect_setequal(names(g$fit$xlevels), names(x))
    expect_equal(f$cells, 4L)
    expect_equal(g$cells, 4L)
    rate <- m3_screen_predict(f, x, rep(.25, nrow(x)))
    expect_equal(rate, m3_screen_predict(f, x, rep(1, nrow(x))), tolerance = 1e-8)
    expect_equal(rate, y, tolerance = 1e-6)
    expect_equal(m3_screen_predict(g, x), 100 + 40 * (x$VehicleAge == x$DriverAge),
                 tolerance = 1e-6)
    unseen <- x
    unseen$DriverAge[1] <- 3
    expect_error(m3_screen_predict(f, unseen, rep(1, nrow(x))), "unseen level")
    y[x$DriverAge == 2 & x$BonusMalus == 2] <- 0
    expect_error(m3_screen_fit(x, y, rep(1, nrow(x)), "frequency"), "no fitting claims")
})

test_that("the screen isolates each interaction and reconciles to M1", {
    a <- m3_screen_fixture()
    out <- do.call(m3_screen_compare, a)
    o <- out$overall
    expect_identical(o$Model, c("M1", "F", "S", "FS"))
    expect_equal(o$GainPct[1], 0, tolerance = 1e-8)
    expect_equal(o$FrequencyDeviance[1], o$FrequencyDeviance[3])
    expect_equal(o$SeverityDeviance[1], o$SeverityDeviance[2])
    expect_equal(o$FrequencyDeviance[2], o$FrequencyDeviance[4])
    expect_equal(o$SeverityDeviance[3], o$SeverityDeviance[4])
    expect_equal(nrow(out$folds), 20L)
    expect_equal(nrow(out$support), 5L)
    expect_true(all(o$Claims == 15))
    expect_true(all(o$Policies == 20))
    expect_true(any(abs(o$GainPct - o$GainWithoutMaxPct) > .01))
    a$rotations <- rev(a$rotations)
    a$selection$selected_cv$predictions <- a$selection$selected_cv$predictions[20:1, ]
    expect_equal(do.call(m3_screen_compare, a)$overall, o)
})

test_that("the M3 screen rejects leakage, altered caps and inconsistent data", {
    a <- m3_screen_fixture()
    a$training$eligible$Partition[1] <- "test"
    expect_error(do.call(m3_screen_compare, a), "training records only")
    a <- m3_screen_fixture()
    a$training$severity$Partition[1] <- "validation"
    expect_error(m3_screen_fold(a$training, 2L), "training records only")
    a <- m3_screen_fixture()
    a$rotations[[2]]$predictions$Cap <- 1
    expect_error(do.call(m3_screen_compare, a))
    a <- m3_screen_fixture()
    a$rotations[[2]]$predictions$IDpol[1] <- 1
    expect_error(do.call(m3_screen_compare, a))
    a <- m3_screen_fixture()
    a$training$eligible$ModelLoss[1] <- 0
    expect_error(do.call(m3_screen_compare, a))
    a <- m3_screen_fixture()
    a$expected <- 2 * a$expected
    expect_error(do.call(m3_screen_compare, a), "does not reconcile")
})
