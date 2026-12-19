# Section 6 sensitivity. Keep the four fitted models and the training cap fixed.
# Compare both loading methods on the same eligible validation policies.
check_validation_loading <- function(x, setup, original_pairs, original_segments, project) {
    models <- paste0("M", 0:3)
    tr <- setup$metrics
    d <- x$data
    e <- d$Exposure
    v <- setup$settings
    y <- d$Loss
    stopifnot(isTRUE(setup$verified), v$tweedie_power == 1.5, v$bootstrap_iterations == 2000,
              v$confidence_level == .95, setup$cap == x$population$TrainingCap,
              setup$allowance == x$population$AnnualAllowance,
              identical(tr$Model, models), identical(x$metrics$Model, models),
              identical(colnames(x$cost), models), identical(colnames(x$expected), models),
              all(tr$Policies == 468308), all(tr$Claims == 18639),
              all(tr$Exposure == tr$Exposure[1]), all(tr$ExpectedClaims > 0),
              all(x$metrics$Policies == nrow(d)), all(e > 0), all(y >= 0),
              all(x$expected > 0), all(x$cost > setup$allowance))
    close <- project$m2_check_close
    # Only training inputs determine the amount added per predicted claim.
    training_excess <- setup$allowance * tr$Exposure[1]
    allowance <- training_excess / tr$ExpectedClaims
    close(allowance * tr$ExpectedClaims, rep(training_excess, 4), 1e-10)
    close(colSums(x$expected), x$metrics$ExpectedClaims)
    close(colSums(x$cost * e), x$metrics$ExpectedLoss)
    flat <- setup$allowance * e
    variable <- sweep(x$expected, 2L, allowance, "*")
    linked <- x
    linked$cost <- x$cost - setup$allowance + variable / e
    close(as.numeric(linked$cost * e - variable), as.numeric(x$cost * e - flat), 1e-9)
    stopifnot(all(is.finite(linked$cost)), all(linked$cost > 0))
    linked$metrics$ExpectedLoss <- colSums(linked$cost * e)
    linked$metrics$LossAE <- sum(y) / linked$metrics$ExpectedLoss
    linked$metrics$TweedieDeviance <- vapply(models, function(m) {
        project$loss_cost_deviance(y, linked$cost[, m], e)
    }, numeric(1))
    paired <- project$validation_comparisons(linked, setup)
    stopifnot(identical(paired$Reference, original_pairs$Reference),
              identical(paired$Challenger, original_pairs$Challenger))
    tab <- data.frame(Model = models, TrainingExcessEUR = training_excess,
                      EURPerExpectedClaim = allowance, FlatExcessEUR = sum(flat),
                      LinkedExcessEUR = colSums(variable), FlatAE = x$metrics$LossAE,
                      LinkedAE = linked$metrics$LossAE, FlatDev = x$metrics$TweedieDeviance,
                      LinkedDev = linked$metrics$TweedieDeviance)
    tab$LinkedPortfolioPass <- tab$LinkedAE >= v$calibration_lower &
                               tab$LinkedAE <= v$calibration_upper
    cat("\n1. Validation results using the original uncapped outcomes\n\n")
    print(tab, row.names = FALSE, digits = 9)
    cat("\n2. Relative improvements in per cent against the corresponding reference\n")
    cat("The interval and largest-claim sensitivity apply to the linked method.\n\n")
    print(data.frame(Reference = paired$Reference, Challenger = paired$Challenger,
                     FlatGain = original_pairs$GainPct, LinkedGain = paired$GainPct,
                     LinkedLower = paired$LowerPct, LinkedUpper = paired$UpperPct,
                     LinkedWithoutMax = paired$GainWithoutLargestPct),
          row.names = FALSE, digits = 6)
    # Keep membership fixed to isolate the effect on the originally flagged groups.
    flags <- original_segments[original_segments$Review, , drop = FALSE]
    cat("\n3. Same policies as in the original flags\n\n")
    if (nrow(flags)) {
        results <- lapply(seq_len(nrow(flags)), function(k) {
            r <- flags[k, ]
            b <- r$Reference
            a <- r$Challenger
            group <- if (r$Factor == paste0(b, "RiskBand")) {
                project$validation_bands(x$cost[, b], e, v$risk_groups)
            } else d[[r$Factor]]
            i <- as.character(group) == r$Level
            stopifnot(!anyNA(i), sum(i) == r$Policies)
            actual <- sum(y[i])
            close(actual, r$RecordedLoss)
            close(sum(x$expected[i, b]), r$ReferenceClaims)
            close(sum(x$cost[i, a] * e[i]), r$ChallengerLoss)
            base <- sum(linked$cost[i, b] * e[i])
            alt <- sum(linked$cost[i, a] * e[i])
            rule <- project$m2_review_rule(sum(e[i]), r$ReferenceClaims, actual/base, actual/alt)
            data.frame(Reference = b, Challenger = a, Factor = r$Factor, Level = r$Level,
                       FlatRefAE = r$ReferenceAE, FlatAltAE = r$ChallengerAE,
                       LinkedRefAE = actual/base, LinkedAltAE = actual/alt,
                       LinkedReview = rule$Review,
                       FlatAllowancePerYear = setup$allowance,
                       LinkedAltAllowancePerYear = sum(variable[i, a])/sum(e[i]),
                       LinkedAltAEWithoutMax = (actual - sum(d$Largest[i])) / alt)
        })
        print(do.call(rbind, results), row.names = FALSE, digits = 6)
    } else cat("No supported primary flags.\n")
    # Rebuild the risk bands using the linked reference scores for each comparison.
    cat("\n4. All supported flags after regrouping by linked reference scores\n\n")
    new <- project$validation_calibration(linked, setup)
    print(new[new$Review, c("Reference", "Challenger", "Factor", "Level", "Policies",
                            "Exposure", "ReferenceClaims", "ReferenceAE", "ChallengerAE",
                            "ChallengerLower", "ChallengerUpper")],
          row.names = FALSE, digits = 6)
    cat("\nLoading sensitivity complete. The original decision criteria remain unchanged.\n")
    invisible(list(portfolio = tab, pairs = paired, segments = new))
}

project <- new.env(parent = globalenv())
for (path in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
    sys.source(path, envir = project)
}
check_validation_loading(
    targets::tar_read(validation_scored),
    targets::tar_read(validation_setup),
    targets::tar_read(validation_pairs),
    targets::tar_read(validation_segments),
    project
)
