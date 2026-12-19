m2_example <- function() {
    p <- data.frame(
        IDpol = 1:10, Partition = "train", Fold = rep(1:5, 2),
        Exposure = seq_len(10) / 10, ModelCount = c(2L, rep(1L, 4), rep(0L, 5)),
        Area = factor(rep(c("A", "B"), 5), levels = c("A", "B", "Z")),
        VehPower = 5:14, VehAge = 0:9, DrivAge = 31:40, BonusMalus = 50:59,
        VehBrand = rep(c("B1", "B2"), 5), VehGas = "Diesel",
        Density = 201:210, Region = c("R99", rep("R11", 9))
    )
    s <- p[c(1, 1:5), c("IDpol", "Partition", "Fold")]
    s$ClaimAmount <- c(1e6, 1, 2, 3, 4, 5)
    list(eligible = p, severity = s)
}

m2_test_config <- function() {
    list(project = list(seed = 42), cross_validation = list(folds = 5L),
         large_losses = list(primary_quantile = 0.995))
}

test_that("the encoder uses fitting levels only and keeps a stable column order", {
    p <- m2_example()$eligible
    train <- p[-1, ]
    a <- fit_m2_encoder(train)
    b <- fit_m2_encoder(train[nrow(train):1, ])
    expect_identical(a, b)
    expect_false("Z" %in% a$by_factor$Area$values)
    expect_false("R99" %in% a$by_factor$Region$values)
    out <- encode_m2(p, a)
    expect_equal(unname(out$fallback["Region"]), 1)
    expect_identical(colnames(out$x), a$map$Column)
    expect_equal(unname(out$x[1, a$map$Factor == "Region"]), 1)
    expect_equal(unname(out$x[, "VehAge"]), p$VehAge)
    expect_identical(fit_m2_encoder(p)$by_factor$Area$fallback, "A")
})

test_that("identifiers, outcomes and exposure do not change the predictor matrix", {
    p <- m2_example()$eligible
    a <- fit_m2_encoder(p)
    changed <- transform(p, IDpol = rev(IDpol), Exposure = 3, Fold = 5,
                         ClaimNb = 33, ModelCount = 80, ModelLoss = 1e7)
    expect_identical(encode_m2(p, a)$x, encode_m2(changed, a)$x)
    expect_setequal(unique(a$map$Factor), pricing_predictors())
    expect_identical(encode_m2(p, a)$x, encode_m2(p[rev(names(p))], a)$x)
})

test_that("incomplete and invalid predictors are rejected", {
    p <- m2_example()$eligible
    expect_error(fit_m2_encoder(p[, names(p) != "Area"]), "Missing")
    expect_error(fit_m2_encoder(transform(p, Density = Inf)), "Invalid numerical")
    expect_error(fit_m2_encoder(transform(p, VehGas = " ")), "Empty factor")
    expect_error(fit_m2_encoder(transform(p, VehAge = NA_real_)), "Missing")
})

test_that("the rotation keeps policies and claims together", {
    d <- m2_example()
    plan <- m2_design(m2_test_config())
    for (k in 1:5) {
        idx <- m2_split_indices(d, k)
        a <- idx$policy
        expect_setequal(c(a$fit, a$stop), a$refit)
        expect_equal(length(intersect(a$fit, a$stop)), 0L)
        expect_equal(length(intersect(a$refit, a$assess)), 0L)
        expect_true(all(d$eligible$Fold[a$stop] == plan$rotation$Stopping[k]))
        expect_true(all(idx$owner[idx$claim$assess] %in% a$assess))
    }
    expect_equal(length(m2_split_indices(d, 1)$claim$assess), 2L)
})

test_that("records outside training and mismatched claims are rejected", {
    d <- m2_example()
    d$eligible$Partition[1] <- "validation"
    expect_error(m2_split_indices(d, 1), "training records")
    d <- m2_example()
    d$severity$Partition[1] <- "test"
    expect_error(m2_split_indices(d, 1), "training records")
    d <- m2_example()
    d$severity$Fold[1] <- 4
    expect_error(m2_split_indices(d, 1), "fold assignments")
    d <- m2_example()
    d$eligible$ModelCount[1] <- 0
    expect_error(m2_split_indices(d, 1), "reconcile")
})

test_that("thresholds exclude the stopping and assessment outcomes as applicable", {
    d <- m2_example()
    out <- audit_m2_design(d, m2_test_config())
    expect_equal(nrow(out), 20L)
    s <- subset(out, Component == "Severity")
    expect_true(all(s$Threshold[s$Assessment == 1] <= 5))
    expect_true(s$Threshold[s$Assessment == 5 & s$Stage == "Stopping"] <= 5)
    expect_true(s$Threshold[s$Assessment == 5 & s$Stage == "Assessment"] > 5)
    expect_equal(sum(s$ScoringRows[s$Stage == "Assessment"]), nrow(d$severity))
})
