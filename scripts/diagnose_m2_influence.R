# Investigate the sensitivity of the training comparison to large claims.
# These calculations hold predictions fixed and leave the original targets unchanged.
diagnose_m2_influence <- function(training, actuarial, boosted, config) {
    p <- training$eligible
    s <- training$severity
    stopifnot(config$evaluation$tweedie_power == 1.5,
              all(c("IDpol", "Partition", "Exposure", "ModelCount", "ModelLoss",
                    "Fold", "DrivAge", "VehPower", "VehBrand") %in% names(p)),
              all(c("IDpol", "Partition", "Fold", "ClaimAmount") %in% names(s)),
              all(p$Partition %in% "train"), all(s$Partition %in% "train"),
              !anyNA(p$IDpol), !anyDuplicated(p$IDpol), setequal(p$Fold, 1:5),
              nrow(s) > 0L, all(is.finite(s$ClaimAmount)), all(s$ClaimAmount > 0))
    owner <- match(s$IDpol, p$IDpol)
    e <- p$Exposure
    y <- p$ModelLoss
    stopifnot(!anyNA(owner), all(s$Fold == p$Fold[owner]),
              all(tabulate(owner, nbins = nrow(p)) == p$ModelCount),
              all(is.finite(e)), all(e > 0), all(is.finite(y)), all(y >= 0))
    total_by_policy <- function(amount) {
        result <- numeric(nrow(p))
        sums <- rowsum(amount, owner, reorder = FALSE)
        result[as.integer(rownames(sums))] <- sums[, 1L]
        result
    }
    stopifnot(max(abs(total_by_policy(s$ClaimAmount) - y)) < 1e-5)
    align <- function(z) {
        j <- match(p$IDpol, z$IDpol)
        stopifnot(nrow(z) == nrow(p), !anyNA(j), !anyDuplicated(z$IDpol))
        if ("Fold" %in% names(z)) stopifnot(all(z$Fold[j] == p$Fold))
        if ("Exposure" %in% names(z)) stopifnot(all(z$Exposure[j] == e))
        z[j, , drop = FALSE]
    }
    ref <- align(actuarial$selected_cv$predictions)
    z <- align(boosted$predictions)
    m0 <- ref$ReferenceCost
    m1 <- ref$AnnualRiskCost
    m2 <- z$AnnualRiskCost
    for (mu in list(m0, m1, m2)) {
        stopifnot(length(mu) == nrow(p), all(is.finite(mu)), all(mu > 0))
    }
    same <- function(a, b) {
        stopifnot(length(a) == length(b), length(a) > 0L,
                  isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-7)))
    }
    same(m2, z$AnnualFrequency * z$MeanSeverity + z$AnnualExcessLoading)
    # At power 1.5 this is each policy's contribution before division by exposure.
    contribution <- function(loss, mu) 4 * (sqrt(loss) - sqrt(e * mu))^2 / sqrt(mu)
    d0 <- contribution(y, m0)
    d1 <- contribution(y, m1)
    d2 <- contribution(y, m2)
    same(sum(d0) / sum(e), boosted$overall$M0Deviance)
    same(sum(d1) / sum(e), boosted$overall$M1Deviance)
    same(sum(d2) / sum(e), boosted$overall$M2Deviance)
    same(sum(y) / sum(e * m2), boosted$overall$M2LossAE)
    gain <- sum(d1 - d2)
    share <- function(x) if (abs(gain) > 1e-10) 100 * x / gain else NA_real_
    improvement <- function(a, b) if (a > 0) 100 * (1 - b / a) else NA_real_
    details <- do.call(rbind, lapply(1:5, function(k) {
        use <- p$Fold == k
        f <- boosted$folds[boosted$folds$Fold == k, ]
        stopifnot(nrow(f) == 1L)
        same(sum(e[use]), f$Exposure)
        same(sum(d1[use]) / sum(e[use]), f$M1Deviance)
        same(sum(d2[use]) / sum(e[use]), f$M2Deviance)
        data.frame(Fold = k, Exposure = sum(e[use]),
                   ImprovementPct = improvement(sum(d1[use]), sum(d2[use])),
                   ShareOfGainPct = share(sum(d1[use] - d2[use])),
                   ImprovementWithoutFoldPct = improvement(sum(d1[!use]), sum(d2[!use])))
    }))
    if (abs(gain) > 1e-10) same(sum(details$ShareOfGainPct), 100)
    # The change in the M1 minus M2 deviance numerator is linear in loss.
    # This isolates the contribution of each amount even for multiple claims.
    rank <- order(-s$ClaimAmount, seq_len(nrow(s)))
    largest <- rank[1L]
    impact <- 4 * s$ClaimAmount * (1 / sqrt(m1[owner]) - 1 / sqrt(m2[owner]))
    k <- s$Fold[largest]
    top <- data.frame(Fold = k, LargestEUR = s$ClaimAmount[largest],
                      ShareOfObservedLossPct = 100 * s$ClaimAmount[largest] / sum(y),
                      ShareOfNetGainPct = share(impact[largest]),
                      M1AnnualCost = m1[owner[largest]], M2AnnualCost = m2[owner[largest]])
    # Recalculate directly after setting only the specified amounts to zero.
    # Retain all exposure and any other claims on the affected policies.
    scenarios <- do.call(rbind, lapply(unique(pmin(c(0L, 1L, 5L, 10L, 25L), nrow(s))), function(n) {
        chosen <- rank[seq_len(n)]
        amounts <- s$ClaimAmount
        amounts[chosen] <- 0
        loss <- total_by_policy(amounts)
        a <- sum(contribution(loss, m1))
        b <- sum(contribution(loss, m2))
        same((a - b) / sum(e), (gain - sum(impact[chosen])) / sum(e))
        data.frame(AmountsSetToZero = n, RemovedEUR = sum(s$ClaimAmount[chosen]),
                   M1Deviance = a / sum(e), M2Deviance = b / sum(e),
                   ImprovementPct = improvement(a, b), ShareOfGainRemovedPct = share(sum(impact[chosen])))
    }))
    same(scenarios$ImprovementPct[1L], 100 * boosted$overall$ImprovementOverM1)
    groups <- list(Portfolio = rep(TRUE, nrow(p)), Under25 = p$DrivAge < 25,
                   Power8to9 = p$VehPower %in% c(8, 9), BrandB11 = p$VehBrand == "B11",
                   BrandB12 = p$VehBrand == "B12")
    segments <- do.call(rbind, lapply(names(groups), function(label) {
        use <- groups[[label]]
        stopifnot(!anyNA(use))
        if (!any(use)) return(NULL)
        first <- sum(e[use] * m1[use])
        second <- sum(e[use] * m2[use])
        observed <- sum(y[use])
        adjusted <- observed - as.numeric(use[owner[largest]]) * s$ClaimAmount[largest]
        data.frame(Segment = label, Exposure = sum(e[use]), Claims = sum(p$ModelCount[use]),
                   M1AE = observed / first, M2AE = observed / second,
                   M1AEWithoutMax = adjusted / first, M2AEWithoutMax = adjusted / second)
    }))
    cat("\n1. Fold contributions to the pooled M2 improvement over M1 (%)\n\n")
    print(details, digits = 7, row.names = FALSE)
    cat("\n2. Influence of the largest individual training claim\n\n")
    print(top, digits = 9, row.names = FALSE)
    cat("\n3. Sensitivity to the largest observed amounts with predictions fixed\n\n")
    print(scenarios, digits = 8, row.names = FALSE)
    cat("\n4. Loss A/E before and after setting the portfolio maximum to zero\n\n")
    print(segments, digits = 6, row.names = FALSE)
    cat("\nSegments overlap. Shares of the net gain can be negative or exceed 100%.\n")
    cat("Checks passed. All policies and claims remain in the primary analysis.\n")
    invisible(list(folds = details, largest = top, sensitivity = scenarios, segments = segments))
}

if (sys.nframe() == 0L) {
    diagnose_m2_influence(targets::tar_read(training_data),
                          targets::tar_read(actuarial_candidates),
                          targets::tar_read(m2_training_cv),
                          targets::tar_read(config))
}
