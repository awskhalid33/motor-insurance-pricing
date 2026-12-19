# Post-validation diagnostic. Keep the primary results and predictions fixed.
# Run from the project root. No output files are written.
diagnose_validation_losses <- function(v, x, setup, segments, pairs, tools) {
    p <- v$eligible
    s <- v$severity
    d <- x$data
    e <- d$Exposure
    y <- d$Loss
    n <- nrow(d)
    owner <- tools$validation_owners(p, s, "validation")
    models <- paste0("M", 0:3)
    stopifnot(isTRUE(setup$verified), nrow(p) == n, all(e == p$Exposure),
              all(d$Claims == p$ModelCount), all(y == p$ModelLoss),
              all(as.character(d$VehicleBrand) == as.character(p$VehBrand)),
              identical(colnames(x$cost), models), identical(colnames(x$expected), models),
              identical(x$metrics$Model, models), all(pairs$Iterations == 2000),
              all(pairs$Confidence == .95))
    amount <- s$ClaimAmount
    q <- setup$cap
    load <- setup$allowance
    stopifnot(is.finite(q), q > 0, is.finite(load), load >= 0,
              q == x$population$TrainingCap, load == x$population$AnnualAllowance)
    total_by_policy <- function(a) {
        tmp <- rowsum(a, owner, reorder = FALSE)
        ans <- numeric(n)
        ans[as.integer(rownames(tmp))] <- tmp[, 1L]
        ans
    }
    capped <- total_by_policy(pmin(amount, q))
    excess <- total_by_policy(pmax(amount - q, 0))
    biggest <- which.max(amount)
    stopifnot(max(abs(capped + excess - y)) < 1e-5,
              sum(d$Largest > 0) == 1L, d$Largest[owner[biggest]] == amount[biggest],
              all(pairs$LargestClaimEUR == amount[biggest]))
    expected <- x$cost * e
    expected_cap <- expected - load * e
    stopifnot(all(expected_cap > 0), all(x$expected > 0),
              max(abs(colSums(expected) - x$metrics$ExpectedLoss)) < 1e-4,
              max(abs(colSums(x$expected) - x$metrics$ExpectedClaims)) < 1e-6)
    # Split actual minus expected into count, capped severity and excess terms.
    severity <- expected_cap / x$expected
    freq_gap <- (p$ModelCount - x$expected) * severity
    sev_gap <- capped - p$ModelCount * severity
    excess_gap <- excess - load * e
    stopifnot(max(abs(freq_gap + sev_gap + excess_gap - (y - expected))) < 1e-5)
    cat("\n1. Recorded losses and fitted excess allowance in EUR\n\n")
    print(data.frame(Claims = length(amount), AboveCap = sum(amount > q),
          TrainingCap = q, ObservedLoss = sum(y), CappedLoss = sum(capped),
          ObservedExcess = sum(excess), ExpectedExcess = sum(e) * load,
          ExcessGap = sum(excess_gap), LargestClaim = amount[biggest],
          LargestLossSharePct = 100 * amount[biggest] / sum(y)),
          row.names = FALSE, digits = 10)
    gap <- sum(y) - colSums(expected)
    tab <- data.frame(Model = models, FrequencyGap = colSums(freq_gap),
                      SeverityGap = colSums(sev_gap), CappedGap = sum(capped) - colSums(expected_cap),
                      ExcessGap = sum(excess_gap), TotalGap = gap,
                      ExcessShareOfGapPct = ifelse(abs(gap) > 1e-6, 100 * sum(excess_gap) / gap, NA_real_),
                      CappedLossAE = sum(capped) / colSums(expected_cap))
    cat("\n2. Contribution to actual minus expected loss in EUR\n\n")
    print(tab, row.names = FALSE, digits = 8)
    # Individual portfolio intervals conditional on the fitted tariffs.
    draws <- tools$validation_draws(cbind(Actual = y, expected), setup$settings$bootstrap_iterations,
                                    setup$seed)
    limits <- vapply(models, function(m) {
        tools$validation_ci(draws[, "Actual"] / draws[, m], setup$settings$confidence_level)
    }, numeric(2))
    ae <- sum(y) / colSums(expected)
    stopifnot(max(abs(ae - x$metrics$LossAE)) < 1e-9)
    cat("\n3. Portfolio loss A/E with individual paired policy bootstrap intervals\n\n")
    print(data.frame(Model = models, ActualExpected = ae, Lower = limits[1, ],
               Upper = limits[2, ], WithoutLargest = (sum(y) - amount[biggest]) / colSums(expected)),
          row.names = FALSE, digits = 7)
    flags <- segments[segments$Review, , drop = FALSE]
    if (nrow(flags)) {
        details <- lapply(seq_len(nrow(flags)), function(k) {
            r <- flags[k, ]
            b <- r$Reference
            a <- r$Challenger
            factor_values <- if (r$Factor == paste0(b, "RiskBand")) {
                tools$validation_bands(x$cost[, b], e, setup$settings$risk_groups)
            } else d[[r$Factor]]
            mask <- as.character(factor_values) == r$Level
            stopifnot(length(mask) == n, !anyNA(mask), sum(mask) == r$Policies)
            obs <- sum(y[mask])
            ba <- sum(expected[mask, b])
            ca <- sum(expected[mask, a])
            stopifnot(abs(obs - r$RecordedLoss) < 1e-4,
                      abs(obs/ba - r$ReferenceAE) < 1e-8, abs(obs/ca - r$ChallengerAE) < 1e-8)
            top <- max(amount[mask[owner]])
            stressed <- obs - sum(d$Largest[mask])
            review <- tools$m2_review_rule(sum(e[mask]), sum(x$expected[mask,b]),
                                           stressed/ba, stressed/ca)$Review
            list(mask = mask, row = data.frame(Group = k, Reference = b, Challenger = a,
                 Factor = r$Factor, Level = r$Level, Claims = sum(d$Claims[mask]),
                 ContainsPortfolioMax = mask[owner[biggest]], LargestInGroup = top,
                 ReferenceAE = obs/ba, ChallengerAE = obs/ca,
                 ReferenceWithoutMax = stressed/ba, ChallengerWithoutMax = stressed/ca,
                 ReviewWithoutMax = review, ChallengerWithoutGroupMax = (obs - top)/ca,
                 CappedLossAE = sum(capped[mask]) / sum(expected_cap[mask,a]),
                 ExcessGapPerYear = sum(excess_gap[mask]) / sum(e[mask])))
        })
        cat("\n4. Originally flagged comparisons with the same fixed predictions\n\n")
        print(do.call(rbind, lapply(details, function(z) z$row)), row.names = FALSE, digits = 6)
        membership <- vapply(details, function(z) z$mask, logical(n))
        colnames(membership) <- paste0("Group", seq_len(nrow(flags)))
        cat("\n5. Policies shared by the flagged groups\n\n")
        print(crossprod(membership))
    }
    cat("\nWithoutMax removes only the portfolio maximum from the assessment losses.\n")
    cat("WithoutGroupMax removes only the largest individual amount in that group.\n")
    cat("Primary decisions are unchanged. No models have been refitted.\n")
}

project <- new.env(parent = globalenv())
sys.source("R/m2_diagnostics.R", envir = project)
sys.source("R/validation.R", envir = project)
diagnose_validation_losses(
    targets::tar_read(validation_data),
    targets::tar_read(validation_scored),
    targets::tar_read(validation_setup),
    targets::tar_read(validation_segments),
    targets::tar_read(validation_pairs),
    project
)
