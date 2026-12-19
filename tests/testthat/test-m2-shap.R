test_that("SHAP aggregates signed contributions before taking magnitudes", {
    map <- data.frame(Column = c("A1", "A2", "B1"), Factor = c("A", "A", "B"))
    groups <- m2_shap_groups(map, c("A", "B"))
    phi <- rbind(c(2, -2, 3, 100), c(1, -4, 5, 100))
    x <- m2_shap_sum(phi, groups)
    expect_identical(colnames(x), c("A", "B"))
    expect_equal(unname(x[, 1]), c(0, -3))
    expect_equal(unname(x[, 2]), c(3, 5))
    expect_equal(mean(abs(x[, 1])), 1.5)
    expect_error(m2_shap_groups(map, c("A", "C")))
})

test_that("interaction pairs include both directions and exclude within-factor terms", {
    groups <- list(A = 1:2, B = 3L)
    z <- array(0, c(2, 4, 4))
    z[, 1, 2] <- z[, 2, 1] <- 15
    z[, 1, 3] <- z[, 3, 1] <- 2
    z[, 2, 3] <- z[, 3, 2] <- c(-2, -1)
    z[, 4, 4] <- 100
    phi <- rowSums(z, dims = 2L)
    a <- m2_shap_pairs(z, groups, phi)
    expect_equal(a$values[, 1], c(0, 2))
    expect_equal(a$row_error, 0)
    expect_equal(a$symmetry, 0)
    expect_error(m2_shap_pairs(z, groups, phi + 1), "interaction check")
    z[1, 1, 3] <- 0
    expect_error(m2_shap_pairs(z, groups, rowSums(z, dims = 2L)), "interaction check")
})

test_that("the policy sample is reproducible within fold and preserves the random state", {
    p <- data.frame(IDpol = 1:80, Fold = rep(1:5, 16))
    set.seed(1)
    before <- .Random.seed
    i <- m2_shap_sample(p, 7, 42)
    expect_identical(.Random.seed, before)
    revp <- p[80:1, ]
    j <- m2_shap_sample(revp, 7, 42)
    expect_identical(p$IDpol[i], revp$IDpol[j])
    expect_equal(tabulate(p$Fold[i]), rep(7, 5))
    expect_false(anyDuplicated(i) > 0)
    expect_error(m2_shap_sample(p, 0, 42))
})

test_that("pair support includes empty cells and observations without claims", {
    p <- data.frame(Partition = "train", Area = c("A", "A", "B", "B"),
                    Exposure = c(.5, 1, 1, 1), ModelCount = c(0, 1, 0, 0),
                    VehBrand = c("B1", "B1", "B1", "B2"), VehGas = "Diesel", Region = "R11")
    g <- list(DriverAge = 1:4, VehiclePower = 1:4, VehicleAge = 1:4,
              BonusMalus = 1:4, Density = 1:4)
    s <- m2_shap_support(p, g)
    z <- s[s$First == "Area" & s$Second == "VehBrand", ]
    expect_equal(nrow(s), 36)
    expect_equal(z$EmptyCells, 1)
    expect_equal(z$OccupiedWithoutClaims, 2)
    expect_equal(z$MinOccupiedExposure, 1)
    expect_equal(z$NominalExtraDF, 1)
    expect_equal(sum(s$BothInM1), 28)
    p$Partition[3] <- "test"
    expect_error(m2_shap_support(p, g))
})

test_that("saved boosters explain annual frequency and capped severity using training data", {
    p <- data.frame(IDpol = 1:100, Fold = rep(1:5, 20), Partition = "train",
                    Exposure = rep(c(.25, .5, 1, 1), 25), ModelCount = rep(c(0, 1), 50),
                    Area = rep(c("A", "B"), each = 50), VehPower = 5, VehAge = 4,
                    DrivAge = rep(20:69, 2), BonusMalus = 60, VehBrand = "B2",
                    VehGas = "Diesel", Density = 350, Region = "R11")
    s <- p[p$ModelCount > 0, c("IDpol", "Fold", "Partition")]
    s$ClaimAmount <- 100 + s$IDpol
    training <- list(eligible = p, severity = s)
    fit <- function(x, y, objective) {
        enc <- fit_m2_encoder(x)
        d <- xgboost::xgb.DMatrix(encode_m2(x, enc)$x, label = y, nthread = 1L,
                                  base_margin = if (objective == "count:poisson") log(x$Exposure) else NULL)
        params <- list(objective = objective, base_score = mean(y), max_depth = 2L,
                       min_child_weight = 1, tree_method = "hist", nthread = 1L)
        m2_fit_component(d, enc, params, 4L, 42L)
    }
    m <- list(frequency = fit(p, p$ModelCount, "count:poisson"),
              severity = fit(p[p$ModelCount > 0, ], s$ClaimAmount, "reg:gamma"),
              parameters = data.frame(Seed = 42L))
    f <- m2_shap_component(training, m, "frequency", 4L)
    g <- m2_shap_component(training, m, "severity")
    expect_equal(f$checks$Rows, 100)
    expect_equal(f$checks$PairRows, 20)
    expect_equal(g$checks$Rows, 50)
    expect_equal(g$checks$PairRows, 50)
    expect_true(max(f$checks$MaxMarginError, g$checks$MaxMarginError) < 5e-5)
    expect_equal(nrow(f$pairs), 36)
    expect_equal(nrow(g$folds), 180)
    expect_setequal(f$importance$Factor, pricing_predictors())
    x <- p
    x$Exposure <- 1
    h <- m2_shap_component(list(eligible = x, severity = s), m, "frequency", 4L)
    expect_equal(f$checks$Intercept, h$checks$Intercept)
    training$eligible$Partition[1] <- "validation"
    expect_error(m2_shap_component(training, m, "frequency"), "training records only")
})
