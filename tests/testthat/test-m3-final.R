m3_test_groups <- function() {
    x <- expand.grid(DriverAge = 1:2, VehiclePower = 1:2, VehicleAge = 1:2,
                     BonusMalus = 1:2, Area = 1:2, VehicleBrand = 1:2,
                     VehicleFuel = 1:2, Region = 1:2, KEEP.OUT.ATTRS = FALSE)
    x[] <- lapply(x, factor)
    x
}

test_that("saved M3 frequency scores agree with the offset Poisson GLM", {
    x <- m3_test_groups()
    e <- rep(c(.4, 1, .75), length.out = nrow(x))
    y <- 1 + as.integer(x$DriverAge == x$BonusMalus)
    fit <- m3_screen_fit(x, y, e, "frequency")
    part <- unserialize(serialize(m3_component(fit$fit, TRUE), NULL))
    rate <- m3_component_prediction(part, x)
    expect_equal(rate, m3_screen_predict(fit, x, e), tolerance = 1e-9)
    expect_equal(rate * e, as.numeric(fitted(fit$fit)), tolerance = 1e-9)
    expect_equal(m3_component_prediction(part, x[1, , drop = FALSE]), rate[1])
    expect_equal(sum(rate * e), sum(y), tolerance = 1e-7)
    expect_error(m3_component(fit$fit, FALSE), "Unexpected specification")
    x$Region <- as.character(x$Region)
    x$Region[1] <- "new"
    expect_error(m3_component_prediction(part, x), "unseen M3 level")
    x$Region[1] <- NA_character_
    expect_error(m3_component_prediction(part, x), "Missing")
})

test_that("M3 retains the main effect Gamma predictions", {
    x <- m3_test_groups()
    d <- x
    d$amount <- 100 + 40 * (x$Area == x$Region) + 20 * (x$VehicleAge == "1")
    g <- stats::glm(amount ~ ., data = d, family = stats::Gamma(link = "log"))
    part <- m3_component(g, FALSE)
    expect_equal(m3_component_prediction(part, x), as.numeric(fitted(g)))
    expect_equal(m3_component_prediction(part, x[nrow(x):1, ]),
                 rev(as.numeric(fitted(g))))
    expect_error(m3_component(g, TRUE), "Unexpected specification")
    changed <- stats::update(g, . ~ . + VehicleAge:DriverAge, data = d)
    expect_error(m3_component(changed, FALSE), "Unexpected specification")
})

test_that("M3 fitting checks partition membership and claim ownership", {
    p <- data.frame(IDpol = 1:5, Partition = "train", Fold = 1:5,
                    ModelCount = 1L, Exposure = 1, ModelLoss = 100)
    s <- data.frame(IDpol = 1:5, Partition = "train", Fold = 1:5, ClaimAmount = 100)
    check <- function(a, b) {
        fit_m3_tariff(list(eligible = a, severity = b), list(),
                      list(large_losses = list(primary_quantile = .995)))
    }
    expect_error(check(transform(p, Partition = "validation"), s), "training records only")
    expect_error(check(p, transform(s, Partition = "test")), "training records only")
    expect_error(check(p, transform(s, Fold = 1L)), "fold assignments")
    expect_error(check(transform(p, ModelCount = 2L), s), "counts do not reconcile")
    expect_error(check(transform(p, ModelLoss = 120), s))
    expect_error(check(p, s), "identify the M1 severity model")
})

test_that("M3 rejects invalid exposures and duplicate identifiers before scoring", {
    p <- data.frame(IDpol = 1:2, Exposure = 1)
    for (v in pricing_predictors()) p[[v]] <- 1
    model <- list(annual_loading = 0)
    expect_error(predict_m3_tariff(model, transform(p, Exposure = 0)), "Exposure")
    expect_error(predict_m3_tariff(model, transform(p, Exposure = Inf)), "Exposure")
    expect_error(predict_m3_tariff(model, transform(p, IDpol = 1)), "IDpol")
    expect_error(predict_m3_tariff(model, transform(p, DrivAge = NA_real_)), "Missing")
})
