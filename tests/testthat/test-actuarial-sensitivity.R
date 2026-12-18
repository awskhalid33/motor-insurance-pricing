# Check the sensitivity calculations on a small synthetic portfolio.
# Fixed predictions isolate the allocation, scoring and fold checks
# from the estimation of the two tariffs.
m1_sensitivity_example <- function() {
    policies <- data.frame(
        IDpol = 1:8, Fold = rep(1:2, each = 4),
        Exposure = c(1, 0.5, 1, 0.25, 0.75, 1, 1, 1),
        ModelLoss = c(100, 0, 300, 0, 500, 0, 2000, 0),
        DrivAge = rep(c(22, 25, 35, 60), 2),
        VehPower = rep(c(8, 9, 5, 10), 2),
        VehBrand = rep(c("B11", "B12", "B12", "B1"), 2)
    )
    claims <- data.frame(
        IDpol = c(1L, 3L, 5L, 7L, 7L),
        Fold = c(1L, 1L, 2L, 2L, 2L),
        ClaimAmount = c(100, 300, 500, 800, 1200)
    )
    caps <- expand.grid(AssessmentFold = 1:2, Probability = c(0.995, 0.99, 1))
    caps$Threshold <- c(1196, 299, 1192, 298, Inf, Inf)

    list(
        training = list(eligible = policies, severity = claims),
        config = list(
            cross_validation = list(folds = 2L),
            large_losses = list(
                primary_quantile = 0.995, sensitivity_quantiles = c(0.99, 1)
            ),
            evaluation = list(tweedie_power = 1.5)
        ),
        selection = list(
            preferred = data.frame(Geography = "area", Transformation = "grouped"),
            selected_cv = list(predictions = data.frame(
                IDpol = policies$IDpol, ReferenceCost = 100 + policies$IDpol,
                AnnualRiskCost = 120 + policies$IDpol
            ))
        ),
        large_losses = list(fold_training = caps)
    )
}

run_m1_sensitivity_example <- function(input, fault = "") {
    analyse <- analyse_actuarial_sensitivity
    local_models <- new.env(parent = environment(analyse))
    environment(analyse) <- local_models
    fit <- function(policies, claims, threshold, ...) {
        stopifnot(
            length(unique(policies$Fold)) == 1L,
            setequal(policies$Fold, claims$Fold),
            all(claims$IDpol %in% policies$IDpol),
            nrow(policies) == 4L,
            nrow(claims) == if (policies$Fold[1] == 1) 2L else 3L
        )
        list(fold = policies$Fold[1], threshold = threshold)
    }
    predict_cost <- function(model, assessment, method, base) {
        stopifnot(
            nrow(assessment) == 4L, all(assessment$Fold != model$fold),
            method %in% c("constant", "frequency_linked")
        )
        extra <- if (is.infinite(model$threshold)) 30 else if (
            method == "frequency_linked"
        ) 10 else 0
        cost <- base + assessment$IDpol + extra
        ids <- assessment$IDpol
        if (base == 120 && fault == "order") ids <- rev(ids)
        if (base == 120 && fault == "invalid") cost[1] <- Inf
        data.frame(IDpol = ids, AnnualRiskCost = cost)
    }
    local_models$fit_reference_tariff <- fit
    local_models$fit_actuarial_tariff <- fit
    local_models$predict_reference_tariff <- function(model, data, method) {
        predict_cost(model, data, method, 100)
    }
    local_models$predict_actuarial_tariff <- function(model, data, method) {
        predict_cost(model, data, method, 120)
    }
    do.call(analyse, input)
}

test_that("each treatment is assessed once per fold and segment", {
    results <- run_m1_sensitivity_example(m1_sensitivity_example())
    overall <- results$overall
    expect_equal(nrow(overall), 5L)
    expect_equal(nrow(results$folds), 10L)
    expect_equal(nrow(results$segments), 20L)
    expect_equal(sum(overall$Method == "uncapped"), 1L)
    expect_equal(overall$Probability[overall$Method == "uncapped"], 1)
    expect_equal(anyDuplicated(overall[c("Probability", "Method")]), 0L)
    expect_equal(anyDuplicated(results$folds[c("Probability", "Method", "Fold")]), 0L)
    expect_equal(anyDuplicated(results$segments[c("Probability", "Method", "Segment")]), 0L)
    expect_false(anyNA(results$segments))
})

test_that("uncapped outcomes and exposure determine each reported metric", {
    input <- m1_sensitivity_example()
    p <- input$training$eligible
    results <- run_m1_sensitivity_example(input)
    for (i in seq_len(nrow(results$overall))) {
        row <- results$overall[i, ]
        extra <- switch(row$Method, constant = 0, frequency_linked = 10, uncapped = 30)
        m0 <- 100 + p$IDpol + extra
        m1 <- 120 + p$IDpol + extra
        expect_equal(row$M0AE, sum(p$ModelLoss) / sum(m0 * p$Exposure))
        expect_equal(row$M1AE, sum(p$ModelLoss) / sum(m1 * p$Exposure))
        expect_equal(row$ImprovementOverM0, 1 - row$M1Deviance / row$M0Deviance)
        folds <- subset(results$folds, Probability == row$Probability & Method == row$Method)
        expect_equal(sum(folds$Policies), nrow(p))
        expect_equal(sum(folds$Exposure), sum(p$Exposure))
        expect_equal(row$M0Deviance, weighted.mean(folds$M0Deviance, folds$Exposure))
        expect_equal(row$M1Deviance, weighted.mean(folds$M1Deviance, folds$Exposure))
    }
})

test_that("overlapping segments retain the correct policies and exposure", {
    input <- m1_sensitivity_example()
    p <- input$training$eligible
    segments <- run_m1_sensitivity_example(input)$segments
    primary <- subset(segments, Probability == 0.995 & Method == "constant")
    membership <- list(
        Under25 = c(1, 5), Power8to9 = c(1, 2, 5, 6),
        BrandB11 = c(1, 5), BrandB12 = c(2, 3, 6, 7)
    )
    for (name in names(membership)) {
        idx <- membership[[name]]
        row <- primary[primary$Segment == name, ]
        expect_equal(row$Policies, length(idx))
        expect_equal(row$Exposure, sum(p$Exposure[idx]))
        expect_equal(row$M1AE, sum(p$ModelLoss[idx]) / sum((120 + idx) * p$Exposure[idx]))
    }
})

test_that("incorrect assessment thresholds are rejected", {
    input <- m1_sensitivity_example()
    input$large_losses$fold_training$Threshold[1] <- 1200
    expect_error(run_m1_sensitivity_example(input), "threshold|expected_threshold")
})

test_that("inconsistent claim folds are rejected", {
    input <- m1_sensitivity_example()
    input$training$severity$Fold[1] <- 2L
    expect_error(run_m1_sensitivity_example(input), "Fold")
})

test_that("reordered or non-finite predictions are rejected", {
    input <- m1_sensitivity_example()
    expect_error(run_m1_sensitivity_example(input, "order"), "IDpol")
    expect_error(run_m1_sensitivity_example(input, "invalid"), "finite")
})

test_that("primary predictions must agree with the original comparison", {
    input <- m1_sensitivity_example()
    input$selection$selected_cv$predictions$AnnualRiskCost[1] <- 999
    expect_error(run_m1_sensitivity_example(input), "AnnualRiskCost|all.equal")
})
