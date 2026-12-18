# Investigate out-of-fold calibration under the primary constant loading.
# Run from the project root. Only the training results are read.
diagnose_m1_folds <- function(training, selection, sensitivity, config) {
    p <- training$eligible
    claims <- training$severity
    pred <- selection$selected_cv$predictions
    q <- config$large_losses$primary_quantile
    folds <- seq_len(config$cross_validation$folds)
    primary <- function(tab) {
        tab[tab$Probability == q & tab$Method == "constant", , drop = FALSE]
    }
    overall <- primary(sensitivity$overall)
    by_fold <- primary(sensitivity$folds)
    by_segment <- primary(sensitivity$segments)

    stopifnot(
        q > 0, q < 1, config$evaluation$tweedie_power == 1.5,
        "Partition" %in% names(p), "Partition" %in% names(claims),
        all(p$Partition == "train"), all(claims$Partition == "train"),
        setequal(unique(p$Fold), folds), !anyNA(p$Fold),
        !anyNA(p$IDpol), !anyDuplicated(p$IDpol), !anyDuplicated(pred$IDpol),
        nrow(p) == nrow(pred), nrow(overall) == 1L,
        nrow(by_fold) == length(folds), setequal(by_fold$Fold, folds),
        all(is.finite(p$Exposure)), all(p$Exposure > 0),
        all(is.finite(claims$ClaimAmount)), all(claims$ClaimAmount > 0)
    )
    id <- match(p$IDpol, pred$IDpol)
    owner <- match(claims$IDpol, p$IDpol)
    stopifnot(!anyNA(id), !anyNA(owner), all(claims$Fold == p$Fold[owner]))
    m0 <- pred$ReferenceCost[id]
    m1 <- pred$AnnualRiskCost[id]
    e <- p$Exposure
    stopifnot(length(m0) == nrow(p), length(m1) == nrow(p),
              all(is.finite(m0)), all(is.finite(m1)), all(m0 > 0), all(m1 > 0))

    # Reconstruct each threshold and annual loading on the fitting folds.
    amount <- claims$ClaimAmount
    excess <- rep(NA_real_, length(amount))
    loading <- rep(NA_real_, nrow(p))
    for (k in folds) {
        fit <- claims$Fold != k
        cap <- as.numeric(quantile(amount[fit], q, type = 7))
        allowance <- sum(pmax(amount[fit] - cap, 0)) / sum(e[p$Fold != k])
        excess[!fit] <- pmax(amount[!fit] - cap, 0)
        loading[p$Fold == k] <- allowance
    }
    stopifnot(all(is.finite(excess)), all(is.finite(loading)), all(m1 > loading))

    # Cap each individual claim before aggregating to policy level.
    sums <- rowsum(cbind(amount, excess), owner, reorder = FALSE)
    loss <- tail_loss <- numeric(nrow(p))
    idx <- as.integer(rownames(sums))
    loss[idx] <- sums[, 1]
    tail_loss[idx] <- sums[, 2]
    stopifnot(max(abs(loss - p$ModelLoss)) < 1e-5)
    capped_loss <- loss - tail_loss
    expected_capped <- (m1 - loading) * e
    expected_tail <- loading * e

    groups <- list(
        Portfolio = rep(TRUE, nrow(p)),
        Under25 = p$DrivAge < 25,
        Power8to9 = p$VehPower %in% c(8, 9),
        BrandB11 = p$VehBrand == "B11",
        BrandB12 = p$VehBrand == "B12"
    )
    close <- function(x, y) isTRUE(all.equal(
        x, y, tolerance = 1e-7, check.attributes = FALSE
    ))

    # The gaps are observed less expected losses in EUR per policy-year.
    summarise <- function(take) {
        years <- sum(e[take])
        stopifnot(years > 0)
        data.frame(
            M0AE = sum(loss[take]) / sum(m0[take] * e[take]),
            M1AE = sum(loss[take]) / sum(m1[take] * e[take]),
            CappedAE = sum(capped_loss[take]) / sum(expected_capped[take]),
            CappedGap = sum(capped_loss[take] - expected_capped[take]) / years,
            ExcessGap = sum(tail_loss[take] - expected_tail[take]) / years
        )
    }
    pooled <- list()
    detail <- list()
    for (name in names(groups)) {
        use <- groups[[name]]
        row <- if (name == "Portfolio") overall else by_segment[by_segment$Segment == name, ]
        s <- summarise(use)
        stopifnot(nrow(row) == 1L, sum(use) == row$Policies,
                  close(s$M0AE, row$M0AE), close(s$M1AE, row$M1AE),
                  close(s$CappedGap + s$ExcessGap,
                        sum(loss[use] - m1[use] * e[use]) / sum(e[use])))
        detail[[name]] <- do.call(rbind, lapply(folds, function(k) {
            take <- use & p$Fold == k
            a <- summarise(take)
            if (name == "Portfolio") {
                stopifnot(close(a$M1AE, by_fold$M1AE[by_fold$Fold == k]),
                          close(a$M0AE, by_fold$M0AE[by_fold$Fold == k]))
            }
            data.frame(Segment = name, Fold = k, Exposure = sum(e[take]), a)
        }))
        pooled[[name]] <- data.frame(
            Segment = name, s,
            FoldsBelowOne = sum(detail[[name]]$M1AE < 1),
            CappedFoldsBelowOne = sum(detail[[name]]$CappedAE < 1)
        )
    }

    # Compare the two tariffs with predictions fixed. Change one individual
    # claim amount only, retaining the exposure and any other claims.
    # At power 1.5 the exposure-weighted unit deviance has this closed form.
    compare <- function(y) {
        dev <- function(mu) {
            4 * sum((sqrt(y) - sqrt(e * mu))^2 / sqrt(mu)) / sum(e)
        }
        d0 <- dev(m0)
        d1 <- dev(m1)
        data.frame(M0Deviance = d0, M1Deviance = d1,
                   ImprovementPct = 100 * (1 - d1 / d0))
    }
    original <- compare(loss)
    stopifnot(close(original$M0Deviance, overall$M0Deviance),
              close(original$M1Deviance, overall$M1Deviance))
    j <- which.max(amount)
    adjusted <- loss
    adjusted[owner[j]] <- adjusted[owner[j]] - amount[j]
    stopifnot(adjusted[owner[j]] >= -1e-6)
    adjusted[owner[j]] <- max(0, adjusted[owner[j]])
    comparison <- rbind(Original = original, WithoutLargestAmount = compare(adjusted))
    cat("\n1. Pooled calibration and number of folds with A/E below one\n\n")
    print(do.call(rbind, pooled), row.names = FALSE, digits = 5)
    cat("\n2. Calibration by assessment fold. Gaps are in EUR per policy-year.\n\n")
    print(do.call(rbind, detail), row.names = FALSE, digits = 5)
    cat("\n3. Influence of the largest individual amount on portfolio deviance\n\n")
    print(comparison, digits = 7)
    cat("\nAll reconciliation checks passed. No model was refitted.\n")
    invisible(list(pooled = do.call(rbind, pooled), folds = do.call(rbind, detail),
                   comparison = comparison))
}

diagnose_m1_folds(
    targets::tar_read(training_data),
    targets::tar_read(actuarial_candidates),
    targets::tar_read(actuarial_sensitivity),
    targets::tar_read(config)
)
