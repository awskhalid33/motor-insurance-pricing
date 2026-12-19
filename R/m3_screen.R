# Use the eight grouped main effects of the selected M1 specification.
m3_screen_groups <- function(p) {
    g <- initial_rating_groups(p)
    x <- list(DriverAge = g$DriverAge, VehiclePower = g$VehiclePower,
              VehicleAge = g$VehicleAge, BonusMalus = g$BonusMalus,
              Area = p$Area, VehicleBrand = p$VehBrand,
              VehicleFuel = p$VehGas, Region = p$Region)
    stopifnot(all(lengths(x) == nrow(p)), !any(vapply(x, anyNA, logical(1))))
    as.data.frame(lapply(x, as.character), stringsAsFactors = FALSE)
}

# Estimate the reference levels using the fitting observations only.
m3_screen_fit <- function(x, y, exposure, component) {
    stopifnot(component %in% c("frequency", "severity"), length(y) == nrow(x),
              nrow(x) > 0L, !anyNA(x), all(is.finite(y)))
    freq <- component == "frequency"
    x[] <- lapply(x, function(v) {
        v <- factor(as.character(v))
        stats::relevel(v, ref = which.max(tabulate(as.integer(v))))
    })
    pair <- if (freq) c("DriverAge", "BonusMalus") else c("VehicleAge", "DriverAge")
    cells <- interaction(x[[pair[1L]]], x[[pair[2L]]], drop = FALSE)
    counts <- tabulate(as.integer(cells), nbins = nlevels(cells))
    if (any(counts == 0L)) stop("An interaction cell is empty in the fitting folds.")
    support <- if (freq) rowsum(y, as.integer(cells))[, 1L] else counts
    if (any(support == 0)) stop("An interaction cell has no fitting claims.")
    x$Response <- y
    if (freq) {
        stopifnot(length(exposure) == nrow(x), all(is.finite(exposure)),
                  all(exposure > 0), all(y >= 0), all(y == floor(y)))
        x$Exposure <- exposure
        fit <- stats::glm(
            Response ~ DriverAge + VehiclePower + VehicleAge + BonusMalus +
                Area + VehicleBrand + VehicleFuel + Region +
                DriverAge:BonusMalus + offset(log(Exposure)),
            data = x, family = stats::poisson(link = "log"),
            control = stats::glm.control(maxit = 100L), singular.ok = FALSE,
            model = FALSE, y = FALSE
        )
    } else {
        stopifnot(is.null(exposure), all(y > 0))
        fit <- stats::glm(
            Response ~ DriverAge + VehiclePower + VehicleAge + BonusMalus +
                Area + VehicleBrand + VehicleFuel + Region + VehicleAge:DriverAge,
            data = x, family = stats::Gamma(link = "log"), method = fit_m1_gamma,
            control = stats::glm.control(maxit = 100L), singular.ok = FALSE,
            model = FALSE, y = FALSE
        )
    }
    stopifnot(fit$converged, fit$rank == length(coef(fit)), all(is.finite(coef(fit))),
              fit$df.residual > 0)
    list(fit = fit, min_claims = min(support), cells = length(counts))
}

m3_screen_predict <- function(model, x, exposure = NULL) {
    if (!is.null(exposure)) {
        stopifnot(length(exposure) == nrow(x), all(is.finite(exposure)), all(exposure > 0))
        x$Exposure <- exposure
    }
    for (name in names(model$fit$xlevels)) {
        x[[name]] <- factor(as.character(x[[name]]), levels = model$fit$xlevels[[name]])
        if (anyNA(x[[name]])) stop("Missing or unseen level in ", name)
    }
    mu <- as.numeric(predict(model$fit, newdata = x, type = "response"))
    stopifnot(length(mu) == nrow(x), all(is.finite(mu)), all(mu > 0))
    if (is.null(exposure)) mu else mu / exposure
}

m3_screen_fold <- function(training, k, probability = .995) {
    stopifnot(isTRUE(probability == .995))
    owner <- m2_split_indices(training, k)$owner
    p <- training$eligible
    s <- training$severity
    if ("ModelEligible" %in% names(p)) stopifnot(all(p$ModelEligible))
    i <- p$Fold != k
    j <- s$Fold != k
    stopifnot(any(j), any(!j), all(j == i[owner]))
    cap <- as.numeric(stats::quantile(s$ClaimAmount[j], probability, type = 7))
    loading <- sum(pmax(s$ClaimAmount[j] - cap, 0)) / sum(p$Exposure[i])
    x <- m3_screen_groups(p[i, , drop = FALSE])
    z <- m3_screen_groups(p[!i, , drop = FALSE])
    f <- m3_screen_fit(x, p$ModelCount[i], p$Exposure[i], "frequency")
    rate <- m3_screen_predict(f, z, p$Exposure[!i])
    min_f <- f$min_claims
    rank_f <- f$fit$rank
    rm(f)
    invisible(gc())
    # Select claim rows by their policy identifiers, including repeated claims.
    claim_index <- match(s$IDpol[j], p$IDpol[i])
    stopifnot(!anyNA(claim_index))
    g <- m3_screen_fit(x[claim_index, , drop = FALSE], pmin(s$ClaimAmount[j], cap),
                       NULL, "severity")
    mu <- m3_screen_predict(g, z)
    list(predictions = data.frame(IDpol = p$IDpol[!i], Fold = k, Frequency = rate,
                                  Severity = mu, Loading = loading, Cap = cap),
         support = data.frame(Fold = k, FittingPolicies = sum(i), FittingClaims = sum(j),
                              Threshold = cap, AnnualLoading = loading,
                              MinFrequencyCellClaims = min_f, MinSeverityCellClaims = g$min_claims,
                              FrequencyParameters = rank_f, SeverityParameters = g$fit$rank,
                              GammaRetry = isTRUE(g$fit$severity_retry)))
}

m3_screen_metrics <- function(p, s, owner, z, base, rate1, severity1, use, loss_stress) {
    e <- p$Exposure[use]
    loss <- p$ModelLoss[use]
    j <- which(use[owner])
    amount <- pmin(s$ClaimAmount[j], z$Cap[owner[j]])
    dev <- function(y, r) loss_cost_deviance(y, r, e)
    original <- dev(loss, base[use])
    stressed <- dev(loss_stress[use], base[use])
    stopifnot(original > 0, stressed > 0)
    do.call(rbind, lapply(c("M1", "F", "S", "FS"), function(id) {
        rate <- if (id %in% c("F", "FS")) z$Frequency else rate1
        sev <- if (id %in% c("S", "FS")) z$Severity else severity1
        cost <- rate[use] * sev[use] + z$Loading[use]
        d <- dev(loss, cost)
        data.frame(Model = id, Policies = sum(use), Exposure = sum(e), Claims = length(j),
                   ExpectedClaims = sum(rate[use] * e), RecordedLoss = sum(loss),
                   ExpectedLoss = sum(cost * e),
                   FrequencyDeviance = frequency_deviance(p$ModelCount[use], rate[use], e),
                   SeverityDeviance = severity_deviance(amount, sev[owner[j]]),
                   TweedieDeviance = d, LossAE = sum(loss) / sum(cost * e),
                   GainPct = 100 * (1 - d / original),
                   GainWithoutMaxPct = 100 * (1 - dev(loss_stress[use], cost) / stressed))
    }))
}

m3_screen_compare <- function(training, selection, config, rotations, expected) {
    p <- training$eligible
    s <- training$severity
    owner <- m2_split_indices(training, 1L)$owner
    cv <- selection$selected_cv
    stopifnot(isTRUE(selection$preferred$Geography == "area"),
              isTRUE(selection$preferred$Transformation == "grouped"),
              isTRUE(config$large_losses$primary_quantile == .995),
              isTRUE(config$evaluation$tweedie_power == 1.5),
              length(rotations) == 5L, length(expected) == nrow(p),
              all(is.finite(expected)), all(expected > 0))
    align <- function(a) {
        pos <- match(p$IDpol, a$IDpol)
        stopifnot(nrow(a) == nrow(p), !anyNA(pos), !anyDuplicated(a$IDpol))
        if ("Fold" %in% names(a)) stopifnot(all(a$Fold[pos] == p$Fold))
        a[pos, , drop = FALSE]
    }
    z <- align(do.call(rbind, lapply(rotations, function(r) r$predictions)))
    support <- do.call(rbind, lapply(rotations, function(r) r$support))
    stopifnot(setequal(support$Fold, 1:5), nrow(support) == 5L,
              all(is.finite(z$Frequency)), all(z$Frequency > 0),
              all(is.finite(z$Severity)), all(z$Severity > 0))
    for (k in 1:5) {
        a <- p$Fold == k
        y <- s$ClaimAmount[s$Fold != k]
        t <- as.numeric(stats::quantile(y, .995, type = 7))
        l <- sum(pmax(y - t, 0)) / sum(p$Exposure[!a])
        stopifnot(all(abs(z$Cap[a] - t) < 1e-7), all(abs(z$Loading[a] - l) < 1e-7))
    }
    # Recover both held-out M1 components from their saved policy predictions.
    base <- align(cv$predictions)$AnnualRiskCost
    rate1 <- expected / p$Exposure
    severity1 <- (base - z$Loading) / rate1
    stopifnot(length(base) == nrow(p), all(is.finite(severity1)), all(severity1 > 0))
    totals <- rowsum(s$ClaimAmount, owner, reorder = FALSE)
    losses <- numeric(nrow(p))
    losses[as.integer(rownames(totals))] <- totals[, 1]
    stopifnot(max(abs(losses - p$ModelLoss)) < 1e-5)
    biggest <- which.max(s$ClaimAmount)
    i <- owner[biggest]
    losses[i] <- max(0, losses[i] - s$ClaimAmount[biggest])
    evaluate <- function(use) {
        m3_screen_metrics(p, s, owner, z, base, rate1, severity1, use, losses)
    }
    overall <- evaluate(rep(TRUE, nrow(p)))
    for (field in c("FrequencyDeviance", "SeverityDeviance", "TweedieDeviance")) {
        if (!isTRUE(all.equal(overall[[field]][1L], cv$overall[[field]], tolerance = 1e-7))) {
            stop("Saved M1 component does not reconcile for ", field)
        }
    }
    folds <- do.call(rbind, lapply(1:5, function(k) data.frame(Fold = k, evaluate(p$Fold == k))))
    overall$FoldsImproved <- integer(4)
    overall$MinGainOmittingOneFoldPct <- numeric(4)
    base_f <- folds[folds$Model == "M1", ]
    for (j in 1:4) {
        f <- folds[folds$Model == overall$Model[j], ]
        for (field in c("FrequencyDeviance", "SeverityDeviance", "TweedieDeviance")) {
            w <- if (field == "SeverityDeviance") f$Claims else f$Exposure
            stopifnot(abs(weighted.mean(f[[field]], w) - overall[[field]][j]) < 1e-7)
        }
        overall$FoldsImproved[j] <- sum(f$GainPct > 1e-9)
        omit <- function(x) sum(x) - x
        overall$MinGainOmittingOneFoldPct[j] <- 100 * min(1 -
            omit(f$TweedieDeviance * f$Exposure) / omit(base_f$TweedieDeviance * base_f$Exposure))
    }
    stopifnot(all(is.finite(as.matrix(overall[, -1]))))
    list(overall = overall, folds = folds, support = support)
}

export_m3_screen <- function(result, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    paths <- file.path(folder, paste0("m3_screen_", names(result), ".csv"))
    for (i in seq_along(paths)) {
        utils::write.csv(result[[i]], paths[i], row.names = FALSE)
        copy <- utils::read.csv(paths[i], check.names = FALSE)
        stopifnot(identical(names(copy), names(result[[i]])),
                  isTRUE(all.equal(copy, result[[i]], tolerance = 1e-9, check.attributes = FALSE)))
    }
    paths
}
