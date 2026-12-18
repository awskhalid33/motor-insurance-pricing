# Assess whether calibration varies with observed exposure on the training folds.
# Exposure represents time at risk. The rating factors and fitted offset are unchanged.
m1_expected_claims <- function(training, selection, config) {
    p <- training$eligible
    claims <- training$severity
    folds <- seq_len(config$cross_validation$folds)
    cv <- selection$selected_cv
    pred <- cv$predictions
    stopifnot(
        "Partition" %in% names(p), "Partition" %in% names(claims),
        all(p$Partition == "train"), all(claims$Partition == "train"),
        !anyNA(p$IDpol), !anyDuplicated(p$IDpol),
        !anyDuplicated(pred$IDpol), nrow(p) == nrow(pred),
        setequal(p$Fold, folds), all(is.finite(p$Exposure)), all(p$Exposure > 0)
    )
    pos <- match(p$IDpol, pred$IDpol)
    owner <- match(claims$IDpol, p$IDpol)
    stopifnot(!anyNA(pos), !anyNA(owner), all(claims$Fold == p$Fold[owner]),
              all(tabulate(owner, nbins = nrow(p)) == p$ModelCount))
    pred <- pred[pos, , drop = FALSE]
    if ("Fold" %in% names(pred)) stopifnot(all(pred$Fold == p$Fold))
    if ("Exposure" %in% names(pred)) stopifnot(all(pred$Exposure == p$Exposure))

    # Use saved out-of-fold predictions where available.
    if ("ExpectedClaims" %in% names(pred)) {
        expected <- pred$ExpectedClaims
    } else if ("AnnualFrequency" %in% names(pred)) {
        expected <- pred$AnnualFrequency * p$Exposure
    } else {
        # Reproduce the selected tariff if only loss costs were saved.
        expected <- rep(NA_real_, nrow(p))
        preferred <- selection$preferred
        stopifnot(nrow(preferred) == 1L)
        for (k in folds) {
            assess <- p$Fold == k
            fitting_claims <- claims[claims$Fold != k, , drop = FALSE]
            cap <- as.numeric(stats::quantile(
                fitting_claims$ClaimAmount, config$large_losses$primary_quantile,
                type = 7
            ))
            fit <- fit_actuarial_tariff(
                p[!assess, , drop = FALSE], fitting_claims, cap,
                preferred$Geography, preferred$Transformation
            )
            out <- predict_actuarial_tariff(fit, p[assess, , drop = FALSE], "constant")
            stopifnot(identical(out$IDpol, p$IDpol[assess]),
                      isTRUE(all.equal(out$AnnualRiskCost, pred$AnnualRiskCost[assess],
                                       check.attributes = FALSE, tolerance = 1e-7)))
            expected[assess] <- out$ExpectedClaims
            rm(fit, out)
            invisible(gc())
        }
    }

    # The selected model's frequency deviance must be reproduced.
    stopifnot(length(expected) == nrow(p), all(is.finite(expected)), all(expected > 0))
    if ("AnnualFrequency" %in% names(pred)) {
        stopifnot(isTRUE(all.equal(expected, pred$AnnualFrequency * p$Exposure,
                                   check.attributes = FALSE)))
    }
    dev <- frequency_deviance(p$ModelCount, expected / p$Exposure, p$Exposure)
    if (!isTRUE(all.equal(dev, cv$overall$FrequencyDeviance, tolerance = 1e-7,
                          check.attributes = FALSE))) {
        stop("Out-of-fold frequency deviance differs from the selected M1 result.")
    }
    expected
}

m1_exposure_tables <- function(p, expected) {
    stopifnot(nrow(p) > 0L, "Partition" %in% names(p), all(p$Partition == "train"),
              !anyDuplicated(p$IDpol), !anyNA(p$Fold),
              all(is.finite(p$Exposure)), all(p$Exposure > 0),
              all(is.finite(p$ModelCount)), all(p$ModelCount >= 0),
              length(expected) == nrow(p), all(is.finite(expected)), all(expected > 0))
    periods <- cut(p$Exposure, c(0, 1/12, 0.25, 0.5, 1, Inf),
                   labels = c("Up to 1 month", "1-3 months", "3-6 months",
                              "6-12 months", "Over 1 year"))
    statistic <- (p$ModelCount - expected)^2 / expected
    total <- sum(statistic)
    summarise <- function(i) {
        data.frame(
            Policies = sum(i), Exposure = sum(p$Exposure[i]),
            Claims = sum(p$ModelCount[i]), Expected = sum(expected[i]),
            AE = sum(p$ModelCount[i]) / sum(expected[i]),
            PearsonSum = sum(statistic[i])
        )
    }
    fold_rows <- pooled_rows <- list()
    for (g in levels(droplevels(periods))) {
        use <- periods == g
        detail <- do.call(rbind, lapply(sort(unique(p$Fold[use])), function(k) {
            data.frame(Period = g, Fold = k, summarise(use & p$Fold == k))
        }))
        a <- summarise(use)
        stopifnot(sum(detail$Claims) == a$Claims, sum(detail$Policies) == a$Policies,
                  isTRUE(all.equal(a$AE, sum(detail$Claims) / sum(detail$Expected))))
        fold_rows[[g]] <- detail
        pooled_rows[[g]] <- data.frame(
            Period = g, a, ExposurePct = 100 * a$Exposure / sum(p$Exposure),
            PolicyPct = 100 * a$Policies / nrow(p),
            PearsonPct = if (total > 0) 100 * a$PearsonSum / total else NA_real_,
            FoldsAboveOne = sum(detail$AE > 1), FoldsObserved = nrow(detail)
        )
    }
    a <- do.call(rbind, pooled_rows)
    stopifnot(sum(a$Policies) == nrow(p), sum(a$Claims) == sum(p$ModelCount),
              isTRUE(all.equal(sum(a$Expected), sum(expected))),
              isTRUE(all.equal(sum(a$Exposure), sum(p$Exposure))))
    list(exposure_cv = a, exposure_cv_folds = do.call(rbind, fold_rows))
}

export_m1_diagnostic_tables <- function(diagnostics, cv, directory) {
    if (!dir.exists(directory)) dir.create(directory, recursive = TRUE)
    tables <- c(diagnostics, cv)
    paths <- file.path(directory, paste0("m1_diagnostic_", names(tables), ".csv"))
    stopifnot(!anyDuplicated(paths))
    for (i in seq_along(tables)) {
        x <- tables[[i]]
        stopifnot(is.data.frame(x), !("IDpol" %in% names(x)))
        utils::write.csv(x, paths[i], row.names = FALSE)
        read_back <- utils::read.csv(paths[i], check.names = FALSE)
        stopifnot(identical(names(x), names(read_back)), identical(dim(x), dim(read_back)))
        for (j in seq_along(x)) {
            if (is.numeric(x[[j]])) {
                stopifnot(isTRUE(all.equal(as.numeric(x[[j]]), as.numeric(read_back[[j]]),
                                           tolerance = 1e-9)))
            } else {
                stopifnot(identical(as.character(x[[j]]), as.character(read_back[[j]])))
            }
        }
    }
    paths
}
