# Vary exposure by fold so that averaging the five deviances gives a different result.
m2_search_fixture <- function() {
    config <- list(project = list(seed = 42), cross_validation = list(folds = 5L),
                   large_losses = list(primary_quantile = 0.995))
    p <- data.frame(IDpol = 1:10, Fold = rep(1:5, 2), Partition = "train",
                    Exposure = rep(c(0.05, 0.2, 0.4, 0.8, 1.1), 2),
                    ModelCount = rep(c(1L, 0L), each = 5))
    claims <- p[1:5, c("IDpol", "Fold", "Partition")]
    claims$ClaimAmount <- 100
    runs <- list()
    # C03 and C04 give identical predictions. C03 takes precedence.
    for (i in 1:6) for (k in 1:5) {
        q <- p[p$Fold == k, ]
        count <- if (i %in% 3:4) c(0.9, 0.1) else c(0.5, 0.5)
        rate <- count / q$Exposure
        best <- c(600L, 581L, 60L, 10L, 80L)[k]
        step <- seq_len(min(600L, best + 40L))
        score <- 1 + abs(step - best) / 1000
        m <- data.frame(Candidate = sprintf("C%02d", i), AssessmentFold = k,
                        StoppingFold = k %% 5L + 1L, InitialPolicies = 6L,
                        StoppingPolicies = 2L, RefitPolicies = 8L, AssessmentPolicies = 2L,
                        Columns = 9L, RoundsEvaluated = length(step), BestRound = best,
                        StoppingDeviance = min(score), Exposure = sum(q$Exposure),
                        Claims = 1L, ExpectedClaims = 1, ActualExpectedRatio = 1,
                        FrequencyDeviance = frequency_deviance(q$ModelCount, rate, q$Exposure))
        pred <- data.frame(IDpol = q$IDpol, Fold = k, Exposure = q$Exposure,
                           ExpectedClaims = count, AnnualFrequency = rate)
        runs[[length(runs) + 1L]] <- list(
            metrics = m, predictions = pred[2:1, ],
            history = data.frame(Round = step, PoissonDeviance = score),
            fallback = matrix(0L, 2, 4, dimnames = list(
                c("Stopping", "Assessment"), c("Area", "VehBrand", "VehGas", "Region")))
        )
    }
    list(results = runs, training = list(eligible = p, severity = claims), config = config)
}

test_that("frequency selection uses pooled deviance, design order and median rounds", {
    x <- m2_search_fixture()
    s <- summarise_m2_frequency(rev(x$results), x$training, x$config)
    expect_identical(s$selected$Candidate, "C03")
    expect_equal(s$selected$MedianRounds, 80)
    expect_equal(s$selected$ReachedLimit, 2)
    expect_equal(s$selected$BestAtLimit, 1)
    expect_equal(nrow(s$folds), 30)
    expect_identical(s$predictions$IDpol, x$training$eligible$IDpol)
    expect_equal(s$predictions$ExpectedClaims, rep(c(0.9, 0.1), each = 5))
    rows <- s$folds[s$folds$Candidate == "C03", ]
    expect_equal(s$selected$FrequencyDeviance,
                 weighted.mean(rows$FrequencyDeviance, rows$Exposure))
    expect_true(abs(s$selected$FrequencyDeviance - mean(rows$FrequencyDeviance)) > 1e-4)
    expect_equal(sum(s$exposure_cv$Claims), 5)
    expect_equal(sum(s$exposure_cv_folds$Policies), 10)
})

test_that("incomplete searches and inconsistent policy assignments are rejected", {
    x <- m2_search_fixture()
    expect_error(summarise_m2_frequency(x$results[-1], x$training, x$config), "exactly once")
    expect_error(summarise_m2_frequency(c(x$results, x$results[1]), x$training, x$config),
                 "exactly once")
    bad <- x$results
    bad[[1]]$predictions$IDpol[1] <- bad[[1]]$predictions$IDpol[2]
    expect_error(summarise_m2_frequency(bad, x$training, x$config), "coverage")
    bad <- x$results
    bad[[1]]$metrics$FrequencyDeviance <- 0
    expect_error(summarise_m2_frequency(bad, x$training, x$config))
    bad <- x$results
    bad[[1]]$metrics$BestRound <- 599L
    expect_error(summarise_m2_frequency(bad, x$training, x$config))
    x$training$eligible$Partition[1] <- "validation"
    expect_error(do.call(summarise_m2_frequency, x), "training records")
})

test_that("only aggregate frequency results are exported", {
    s <- do.call(summarise_m2_frequency, m2_search_fixture())
    directory <- tempfile()
    tryCatch({
        paths <- export_m2_frequency(s, directory)
        expect_equal(length(paths), 6L)
        expect_true(all(file.exists(paths)))
        expect_false(any(vapply(paths, function(path) {
            "IDpol" %in% names(utils::read.csv(path))
        }, logical(1))))
    }, finally = unlink(directory, recursive = TRUE))
})
