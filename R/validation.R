# Primary comparison of the four saved tariffs. No model is estimated here.
validation_settings <- function(config) {
    v <- config$evaluation
    agreed <- list(tweedie_power = 1.5, bootstrap_iterations = 2000,
                   confidence_level = .95, minimum_deviance_improvement = .01,
                   improvement_sensitivity = c(.005, .02), calibration_lower = .95,
                   calibration_upper = 1.05, glm_preference_tolerance = .005,
                   risk_groups = 10, maximum_interactions = 2)
    for (key in names(agreed)) {
        value <- unlist(v[[key]], use.names = FALSE)
        if (!is.numeric(value) || !identical(as.numeric(value), agreed[[key]])) {
            stop("Check the frozen evaluation setting for ", key)
        }
    }
    stopifnot(isTRUE(config$project$seed == 42),
              isTRUE(config$large_losses$primary_quantile == .995))
    agreed
}

validation_population <- function(reconciled, split, setup) {
    stopifnot(isTRUE(setup$verified), nrow(split) == 678013L,
              !anyNA(split$IDpol), !anyDuplicated(split$IDpol),
              all(split$Partition %in% c("train", "validation", "test")))
    idx <- split$Partition == "validation"
    stopifnot(sum(idx) == 101702L, all(is.na(split$Fold[idx])))
    v <- select_model_partition(reconciled, split, partition = "validation")
    all_ids <- v$policies$IDpol
    good <- v$eligible$IDpol
    bad <- v$quarantined$IDpol
    stopifnot(!anyDuplicated(all_ids), setequal(all_ids, split$IDpol[idx]),
              !anyDuplicated(c(good, bad)), setequal(c(good, bad), all_ids),
              all(v$policies$Partition == "validation"),
              setequal(good, v$policies$IDpol[v$policies$ModelEligible]),
              all(v$severity$IDpol %in% good))
    v
}

validation_owners <- function(p, s, partition) {
    if (!identical(partition, "train") && !identical(partition, "validation")) {
        stop("Unexpected evaluation partition.")
    }
    for (d in list(p, s)) {
        if (!all(c("IDpol", "Partition", "Fold") %in% names(d)) ||
            !nrow(d) || anyNA(d$IDpol) || !isTRUE(all(d$Partition == partition)) ||
            (partition == "validation" && any(!is.na(d$Fold)))) {
            stop("Incorrect partition or fold assignment.")
        }
    }
    stopifnot(all(c("Exposure", "ModelCount", "ModelLoss", "ModelEligible") %in% names(p)),
              "ClaimAmount" %in% names(s), !anyDuplicated(p$IDpol), all(p$ModelEligible),
              all(is.finite(p$Exposure)), all(p$Exposure > 0),
              all(is.finite(s$ClaimAmount)), all(s$ClaimAmount > 0),
              all(is.finite(p$ModelLoss)), all(p$ModelLoss >= 0))
    owner <- match(s$IDpol, p$IDpol)
    if (anyNA(owner) || !isTRUE(all(tabulate(owner, nbins = nrow(p)) == p$ModelCount))) {
        stop("Claim ownership or counts differ from the eligible policies.")
    }
    by_owner <- rowsum(s$ClaimAmount, owner, reorder = FALSE)
    observed <- numeric(nrow(p))
    observed[as.integer(rownames(by_owner))] <- by_owner[, 1L]
    if (max(abs(observed - p$ModelLoss)) > 1e-5) stop("Policy losses do not reconcile.")
    owner
}

validation_features <- function(p) {
    fields <- c("IDpol", "Exposure", "Area", "VehPower", "VehAge", "DrivAge",
                "BonusMalus", "VehBrand", "VehGas", "Density", "Region")
    stopifnot(!anyDuplicated(names(p)), setequal(fields[-(1:2)], pricing_predictors()),
              all(fields %in% names(p)), !anyNA(p[, fields, drop = FALSE]))
    p[, fields, drop = FALSE]
}

validation_align <- function(z, x, loading) {
    numeric_fields <- c("Exposure", "AnnualFrequency", "ExpectedClaims", "MeanSeverity",
                        "AnnualRiskCost", "ExpectedLoss")
    stopifnot(is.data.frame(z), nrow(z) == nrow(x), !anyDuplicated(names(z)),
              all(c("IDpol", numeric_fields) %in% names(z)), !anyDuplicated(z$IDpol),
              !anyNA(z$IDpol), length(loading) == 1L, is.finite(loading), loading >= 0)
    j <- match(x$IDpol, z$IDpol)
    if (anyNA(j)) stop("Scored policy identifiers do not agree.")
    z <- z[j, , drop = FALSE]
    for (field in numeric_fields) {
        a <- z[[field]]
        if (!is.numeric(a) || length(a) != nrow(x) || any(!is.finite(a)) || any(a <= 0)) {
            stop("Invalid prediction in ", field)
        }
    }
    stopifnot(all(z$Exposure == x$Exposure))
    m2_check_close(z$ExpectedClaims, x$Exposure * z$AnnualFrequency, 1e-8)
    m2_check_close(z$AnnualRiskCost, z$AnnualFrequency * z$MeanSeverity + loading, 1e-8)
    m2_check_close(z$ExpectedLoss, x$Exposure * z$AnnualRiskCost, 1e-8)
    z
}

validation_predict <- function(p, m0, m1, m2, m3, loading) {
    x <- validation_features(p)
    raw <- list(M0 = predict_reference_tariff(m0, x, "constant"),
                M1 = predict_actuarial_tariff(m1, x, "constant"),
                M2 = predict_m2_tariff(m2, x),
                M3 = predict_m3_tariff(m3, x))
    fallback <- attr(raw$M2, "fallback")
    stopifnot(is.matrix(fallback), nrow(fallback) == 2L,
              all(is.finite(fallback)), all(fallback >= 0))
    out <- lapply(raw, validation_align, x = x, loading = loading)
    m2_check_close(out$M1$MeanSeverity, out$M3$MeanSeverity, 1e-7)
    list(scores = out, fallback = data.frame(Component = rownames(fallback), fallback,
                                            row.names = NULL))
}

# Verify the policy ordering and the Tweedie calculation independently.
validation_contributions <- function(loss, exposure, cost) {
    stopifnot(length(loss) == length(exposure), length(cost) == length(loss),
              length(loss) > 0L, all(is.finite(c(loss, exposure, cost))),
              all(loss >= 0), all(exposure > 0), all(cost > 0))
    4 * (sqrt(loss) - sqrt(exposure * cost))^2 / sqrt(cost)
}

validation_metrics <- function(p, s, owner, scores, cap) {
    e <- p$Exposure
    y <- p$ModelLoss
    stopifnot(identical(names(scores), paste0("M", 0:3)),
              length(cap) == 1L, is.finite(cap), cap > 0)
    capped <- pmin(s$ClaimAmount, cap)
    tab <- do.call(rbind, lapply(names(scores), function(name) {
        z <- scores[[name]]
        stopifnot(all(z$IDpol == p$IDpol), all(z$Exposure == e))
        risk <- loss_cost_deviance(y, z$AnnualRiskCost, e)
        m2_check_close(risk, sum(validation_contributions(y, e, z$AnnualRiskCost)) / sum(e),
                       1e-8)
        data.frame(Model = name, Policies = nrow(p), Exposure = sum(e),
                   Claims = nrow(s), ExpectedClaims = sum(z$ExpectedClaims),
                   RecordedLoss = sum(y), ExpectedLoss = sum(z$ExpectedLoss),
                   FrequencyAE = nrow(s) / sum(z$ExpectedClaims),
                   CappedSeverityAE = sum(capped) / sum(z$MeanSeverity[owner]),
                   LossAE = sum(y) / sum(z$ExpectedLoss),
                   FrequencyDeviance = frequency_deviance(p$ModelCount, z$AnnualFrequency, e),
                   SeverityDeviance = severity_deviance(capped, z$MeanSeverity[owner]),
                   TweedieDeviance = risk)
    }))
    stopifnot(all(is.finite(as.matrix(tab[, -1]))), all(tab$TweedieDeviance > 0))
    tab
}

validation_preflight <- function(training, config, m0, m1, m2, m3) {
    settings <- validation_settings(config)
    p <- training$eligible
    s <- training$severity
    owner <- validation_owners(p, s, "train")
    stopifnot(nrow(p) == 468308L, nrow(s) == 18639L,
              identical(m3$specification, "F"),
              length(m3$frequency$coefficients) == 69L,
              length(m3$severity$coefficients) == 53L)
    cap <- as.numeric(stats::quantile(s$ClaimAmount, .995, type = 7))
    allowance <- sum(pmax(s$ClaimAmount - cap, 0)) / sum(p$Exposure)
    for (model in list(m2, m3)) {
        m2_check_close(model$threshold, cap, 1e-9)
        m2_check_close(model$annual_loading, allowance, 1e-9)
    }
    pred <- validation_predict(p, m0, m1, m2, m3, allowance)
    met <- validation_metrics(p, s, owner, pred$scores, cap)
    # These checks use the previously reported, rounded training deviances.
    reference <- c(84.70609, 81.13939, 78.739783, 80.675294)
    if (any(abs(met$TweedieDeviance - reference) > .0001)) {
        print(met, row.names = FALSE, digits = 10)
        stop("Check the saved training predictions before validation.")
    }
    list(verified = TRUE, cap = cap, allowance = allowance, metrics = met,
         settings = settings, seed = config$project$seed)
}

validation_score <- function(population, setup, m0, m1, m2, m3) {
    stopifnot(isTRUE(setup$verified))
    p <- population$eligible
    s <- population$severity
    owner <- validation_owners(p, s, "validation")
    pred <- validation_predict(p, m0, m1, m2, m3, setup$allowance)
    g <- initial_rating_groups(validation_features(p))
    stopifnot(length(g$DriverAge) == nrow(p), length(g$VehiclePower) == nrow(p))
    max_index <- which.max(s$ClaimAmount)
    largest <- numeric(nrow(p))
    largest[owner[max_index]] <- s$ClaimAmount[max_index]
    x <- data.frame(DriverAge = g$DriverAge, VehiclePower = g$VehiclePower,
                    VehicleBrand = as.character(p$VehBrand), Exposure = p$Exposure,
                    Claims = p$ModelCount, Loss = p$ModelLoss, Largest = largest)
    stopifnot(!anyNA(x), all(x$Loss >= x$Largest - 1e-5))
    pick <- function(field) vapply(pred$scores, function(z) z[[field]], numeric(nrow(p)))
    list(data = x, cost = pick("AnnualRiskCost"), expected = pick("ExpectedClaims"),
         fallback = pred$fallback,
         metrics = validation_metrics(p, s, owner, pred$scores, setup$cap),
         population = data.frame(Original = nrow(population$policies), Eligible = nrow(p),
                                 Quarantined = nrow(population$quarantined),
                                 SeverityRows = nrow(s), TrainingCap = setup$cap,
                                 AnnualAllowance = setup$allowance))
}

# Use the same sampled policies for all tariffs. Restore the calling RNG state.
validation_draws <- function(values, iterations, seed) {
    stopifnot(is.matrix(values), nrow(values) > 0L, all(is.finite(values)),
              iterations >= 2L, iterations == floor(iterations))
    env <- globalenv()
    had <- exists(".Random.seed", envir = env, inherits = FALSE)
    if (had) original <- get(".Random.seed", envir = env)
    kinds <- RNGkind()
    on.exit({
        do.call(RNGkind, as.list(kinds))
        if (had) assign(".Random.seed", original, envir = env)
        else if (exists(".Random.seed", envir = env, inherits = FALSE)) {
            rm(".Random.seed", envir = env)
        }
    }, add = TRUE)
    set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
             sample.kind = "Rejection")
    n <- nrow(values)
    out <- matrix(0, iterations, ncol(values), dimnames = list(NULL, colnames(values)))
    for (k in seq_len(iterations)) {
        weights <- tabulate(sample.int(n, n, replace = TRUE), nbins = n)
        out[k, ] <- crossprod(weights, values)
    }
    out
}

validation_ci <- function(x, level) {
    stopifnot(all(is.finite(x)), level > 0, level < 1)
    stats::quantile(x, c((1 - level)/2, (1 + level)/2), names = FALSE, type = 7)
}

validation_comparisons <- function(scored, setup) {
    v <- setup$settings
    d <- scored$data
    values <- function(y) {
        vapply(as.data.frame(scored$cost), function(cost) {
            validation_contributions(y, d$Exposure, cost)
        }, numeric(nrow(d)))
    }
    primary <- values(d$Loss)
    stress <- values(pmax(0, d$Loss - d$Largest))
    m2_check_close(colSums(primary) / sum(d$Exposure), scored$metrics$TweedieDeviance, 1e-8)
    draws <- validation_draws(primary, v$bootstrap_iterations, setup$seed)
    if (any(draws[, c("M0", "M1")] <= 0)) stop("Undefined reference deviance in a draw.")
    refs <- c("M0", "M0", "M0", "M1", "M1")
    alts <- c("M1", "M2", "M3", "M2", "M3")
    dev <- colSums(primary) / sum(d$Exposure)
    alt_dev <- colSums(stress) / sum(d$Exposure)
    stopifnot(all(alt_dev[c("M0", "M1")] > 0))
    do.call(rbind, lapply(seq_along(refs), function(j) {
        b <- refs[j]
        a <- alts[j]
        improvement <- 1 - draws[, a] / draws[, b]
        ci <- validation_ci(improvement, v$confidence_level)
        data.frame(Reference = b, Challenger = a, ReferenceDeviance = dev[[b]],
                   ChallengerDeviance = dev[[a]], GainPct = 100 * (1 - dev[[a]] / dev[[b]]),
                   LowerPct = 100 * ci[1], UpperPct = 100 * ci[2],
                   PositiveDrawPct = 100 * mean(improvement > 0),
                   LargestClaimEUR = sum(d$Largest),
                   GainWithoutLargestPct = 100 * (1 - alt_dev[[a]] / alt_dev[[b]]),
                   Iterations = nrow(draws), Confidence = v$confidence_level)
    }))
}

# Equal scores stay together. Ignore floating point noise from annualising counts.
validation_bands <- function(score, exposure, n) {
    m2_reference_bands(signif(score, 12L), exposure, n)
}

validation_calibration <- function(scored, setup) {
    v <- setup$settings
    d <- scored$data
    e <- d$Exposure
    y <- d$Loss
    losses <- scored$cost * e
    factors <- list(DriverAge = d$DriverAge, VehiclePower = d$VehiclePower,
                    VehicleBrand = d$VehicleBrand,
                    M0RiskBand = validation_bands(scored$cost[, "M0"], e, v$risk_groups),
                    M1RiskBand = validation_bands(scored$cost[, "M1"], e, v$risk_groups))
    rows <- list()
    k <- 0L
    for (f in names(factors)) {
        group <- factors[[f]]
        stopifnot(length(group) == nrow(d), !anyNA(group))
        for (level in unique(as.character(group[order(group)]))) {
            i <- which(as.character(group) == level)
            k <- k + 1L
            years <- sum(e[i])
            actual <- sum(y[i])
            expected <- colSums(losses[i, , drop = FALSE])
            counts <- colSums(scored$expected[i, , drop = FALSE])
            ae <- actual / expected
            vals <- cbind(Observed = y[i], Years = e[i], losses[i, , drop = FALSE])
            draws <- validation_draws(vals, v$bootstrap_iterations, setup$seed + k)
            obs_ci <- validation_ci(draws[, "Observed"] / draws[, "Years"], v$confidence_level)
            for (a in c("M1", "M2", "M3")) {
                b <- if (a == "M1") "M0" else "M1"
                if (f %in% c("M0RiskBand", "M1RiskBand") && f != paste0(b, "RiskBand")) next
                b_ci <- validation_ci(draws[, "Observed"] / draws[, b], v$confidence_level)
                a_ci <- validation_ci(draws[, "Observed"] / draws[, a], v$confidence_level)
                rule <- m2_review_rule(years, counts[[b]], ae[[b]], ae[[a]])
                rows[[length(rows) + 1L]] <- data.frame(
                    Reference = b, Challenger = a, Factor = f, Level = level,
                    Policies = length(i), Exposure = years, Claims = sum(d$Claims[i]),
                    ReferenceClaims = counts[[b]], ChallengerClaims = counts[[a]],
                    RecordedLoss = actual, ReferenceLoss = expected[[b]],
                    ChallengerLoss = expected[[a]], ObservedAnnualCost = actual / years,
                    CostLower = obs_ci[1], CostUpper = obs_ci[2],
                    ReferenceAE = ae[[b]], ReferenceLower = b_ci[1], ReferenceUpper = b_ci[2],
                    ChallengerAE = ae[[a]], ChallengerLower = a_ci[1], ChallengerUpper = a_ci[2],
                    rule)
            }
        }
    }
    tab <- do.call(rbind, rows)
    blocks <- split(tab, interaction(tab$Challenger, tab$Factor, drop = TRUE))
    stopifnot(length(blocks) == 12L)
    for (g in blocks) {
        stopifnot(sum(g$Policies) == nrow(d), sum(g$Claims) == sum(d$Claims))
        m2_check_close(c(sum(g$Exposure), sum(g$RecordedLoss), sum(g$ChallengerLoss)),
                       c(sum(e), sum(y), sum(losses[, g$Challenger[1]])))
    }
    tab
}

validation_lift <- function(scored, setup) {
    d <- scored$data
    e <- d$Exposure
    a <- scored$cost[, "M1"]
    b <- scored$cost[, "M3"]
    ratio <- b / a
    band <- validation_bands(ratio, e, setup$settings$risk_groups)
    tab <- do.call(rbind, lapply(sort(unique(band)), function(k) {
        j <- which(band == k)
        years <- sum(e[j])
        observed <- sum(d$Loss[j])
        m1 <- sum(a[j] * e[j])
        m3 <- sum(b[j] * e[j])
        data.frame(Band = k, Policies = length(j), Exposure = years, Claims = sum(d$Claims[j]),
                   MinRatio = min(ratio[j]), MaxRatio = max(ratio[j]), RelativeCost = m3 / m1,
                   ObservedCost = observed / years, M1Cost = m1 / years, M3Cost = m3 / years,
                   LargestClaimInPortfolioEUR = sum(d$Largest[j]),
                   CostWithoutPortfolioMaximum = (observed - sum(d$Largest[j])) / years)
    }))
    stopifnot(sum(tab$Policies) == nrow(d), sum(tab$Claims) == sum(d$Claims),
              all(diff(tab$RelativeCost) >= -1e-10))
    m2_check_close(c(sum(tab$ObservedCost * tab$Exposure), sum(tab$M1Cost * tab$Exposure),
                     sum(tab$M3Cost * tab$Exposure), sum(tab$LargestClaimInPortfolioEUR)),
                   c(sum(d$Loss), sum(e * a), sum(e * b), sum(d$Largest)))
    tab
}

# Report the numerical criteria separately from any actuarial recommendation.
validation_gates <- function(met, comparisons, calibration, v) {
    pairs <- comparisons[c(1, 4, 5), , drop = FALSE]
    stopifnot(identical(pairs$Reference, c("M0", "M1", "M1")),
              identical(pairs$Challenger, c("M1", "M2", "M3")))
    ae <- met$LossAE[match(pairs$Challenger, met$Model)]
    stopifnot(all(is.finite(ae)))
    flagged <- vapply(pairs$Challenger, function(a) {
        j <- calibration$Challenger == a
        stopifnot(any(j))
        sum(calibration$Review[j])
    }, numeric(1))
    # Apply the alternative thresholds consistently at both stages.
    do.call(rbind, lapply(c(v$minimum_deviance_improvement, v$improvement_sensitivity), function(t) {
        gain <- pairs$GainPct >= 100 * t
        interval <- pairs$LowerPct > 0
        calibrated <- ae >= v$calibration_lower & ae <= v$calibration_upper
        numeric_pass <- gain & interval & calibrated
        clear <- numeric_pass & flagged == 0L
        qualifying <- clear & clear[1]
        pref <- if (!clear[1]) {
            if (numeric_pass[1]) "Review M1 calibration" else "M0 provisional"
        } else if (qualifying[2] && qualifying[3]) {
            if (pairs$ChallengerDeviance[3] / pairs$ChallengerDeviance[2] <=
                (1 + v$glm_preference_tolerance)) "M3" else "M2"
        } else if (qualifying[2]) "M2" else if (qualifying[3]) "M3" else "M1"
        data.frame(ThresholdPct = 100 * t, Reference = pairs$Reference,
                   Challenger = pairs$Challenger, GainPass = gain, IntervalPass = interval,
                   LossAE = ae, PortfolioPass = calibrated, AggregatePass = numeric_pass,
                   SupportedFlags = unname(flagged), M1ReferenceClear = unname(clear[1]),
                   ProvisionalPreference = pref, row.names = NULL)
    }))
}

validation_export <- function(scored, comparisons, calibration, gates, lift, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    tables <- list(population = scored$population, metrics = scored$metrics,
                   fallback = scored$fallback, comparisons = comparisons, calibration = calibration,
                   criteria = gates, double_lift = lift)
    paths <- file.path(folder, paste0("validation_", names(tables), ".csv"))
    for (i in seq_along(tables)) {
        z <- tables[[i]]
        stopifnot(nrow(z) > 0L, !anyNA(z), !"IDpol" %in% names(z))
        utils::write.csv(z, paths[i], row.names = FALSE)
        back <- utils::read.csv(paths[i], check.names = FALSE,
                                colClasses = ifelse(vapply(z, is.character, logical(1)),
                                                    "character", NA_character_))
        stopifnot(identical(names(back), names(z)), identical(dim(back), dim(z)),
                  isTRUE(all.equal(z, back, tolerance = 1e-9, check.attributes = FALSE)))
    }
    paths
}
