# Training diagnostics for the primary M2 comparison against M1.
# Assign each tied M1 score to the band containing its exposure midpoint.
m2_reference_bands <- function(score, exposure, groups) {
    stopifnot(length(score) > 0L, length(score) == length(exposure),
              all(is.finite(score)), all(score > 0),
              all(is.finite(exposure)), all(exposure > 0),
              length(groups) == 1L, is.finite(groups), groups >= 2L, groups == floor(groups))
    levels <- sort(unique(score))
    index <- match(score, levels)
    weights <- as.numeric(rowsum(exposure, index, reorder = TRUE))
    midpoint <- (cumsum(weights) - weights / 2) / sum(weights)
    as.integer(pmin(groups, 1L + floor(groups * midpoint)))[index]
}

m2_review_rule <- function(years, claims1, ae1, ae2) {
    stopifnot(all(is.finite(c(years, claims1, ae1, ae2))),
              all(years > 0), all(claims1 > 0), all(ae1 >= 0), all(ae2 >= 0))
    supported <- years >= 1000 & claims1 >= 100
    change <- abs(ae2 - 1) - abs(ae1 - 1)
    worse <- (ae2 < 0.90 | ae2 > 1.10) & change > 0.05 + 1e-12
    data.frame(Supported = supported, ChangeInAbsoluteError = change,
               Deterioration = worse, Review = supported & worse)
}

# Resample policies within a segment. Both tariffs use the same policy draws.
m2_segment_intervals <- function(loss, years, expected1, expected2, iterations, level) {
    n <- length(loss)
    stopifnot(n > 0L, all(lengths(list(years, expected1, expected2)) == n),
              all(is.finite(c(loss, years, expected1, expected2))),
              all(loss >= 0), all(years > 0), all(expected1 > 0), all(expected2 > 0),
              iterations >= 2L, iterations == floor(iterations), level > 0, level < 1)
    draws <- replicate(iterations, {
        i <- sample.int(n, n, replace = TRUE)
        y <- sum(loss[i])
        a <- y / sum(expected1[i])
        b <- y / sum(expected2[i])
        c(a, b, y / sum(years[i]), abs(b - 1) - abs(a - 1))
    })
    limits <- function(x) stats::quantile(x, c((1 - level) / 2, (1 + level) / 2),
                                           names = FALSE, type = 7)
    bounds <- as.vector(apply(draws, 1L, limits))
    names(bounds) <- c("M1Lower", "M1Upper", "M2Lower", "M2Upper",
                       "LossCostLower", "LossCostUpper", "ChangeLower", "ChangeUpper")
    as.data.frame(as.list(bounds))
}

m2_training_diagnostics <- function(training, actuarial, boosted, config, groups, expected1) {
    p <- training$eligible
    s <- training$severity
    owner <- m2_split_indices(training, 1L)$owner
    e <- p$Exposure
    y <- p$ModelLoss
    n <- nrow(p)
    stopifnot(length(y) == n, all(is.finite(y)), all(y >= 0),
              length(expected1) == n, all(is.finite(expected1)), all(expected1 > 0),
              all(c("DriverAge", "VehiclePower") %in% names(groups)))
    align <- function(x) {
        pos <- match(p$IDpol, x$IDpol)
        stopifnot(nrow(x) == n, !anyDuplicated(x$IDpol), !anyNA(pos))
        if ("Fold" %in% names(x)) stopifnot(all(x$Fold[pos] == p$Fold))
        if ("Exposure" %in% names(x)) m2_check_close(e, x$Exposure[pos])
        x[pos, , drop = FALSE]
    }
    m1 <- align(actuarial$selected_cv$predictions)$AnnualRiskCost
    m2 <- align(boosted$predictions)
    count <- m2$ExpectedClaims
    mu <- m2$MeanSeverity
    load <- m2$AnnualExcessLoading
    cost <- m2$AnnualRiskCost
    for (x in list(m1, count, mu, cost)) stopifnot(length(x) == n, all(is.finite(x)), all(x > 0))
    stopifnot(length(load) == n, all(is.finite(load)), all(load >= 0))
    a <- e * m1
    b <- e * cost
    m2_check_close(b, count * mu + e * load)
    m2_check_close(sum(b), boosted$overall$ExpectedLoss)
    m2_check_close(sum(y) / sum(b), boosted$overall$M2LossAE)
    # Recover the individual capped outcomes using the four fitting folds.
    capped <- numeric(nrow(s))
    for (k in 1:5) {
        fit <- s$Fold != k
        cap <- as.numeric(stats::quantile(s$ClaimAmount[fit],
                          config$large_losses$primary_quantile, type = 7))
        capped[!fit] <- pmin(s$ClaimAmount[!fit], cap)
        allowance <- sum(pmax(s$ClaimAmount[fit] - cap, 0)) / sum(e[p$Fold != k])
        m2_check_close(load[p$Fold == k], rep(allowance, sum(p$Fold == k)))
    }
    totals <- rowsum(cbind(s$ClaimAmount, capped), owner, reorder = FALSE)
    by_policy <- matrix(0, n, 2L)
    by_policy[as.integer(rownames(totals)), ] <- totals
    stopifnot(max(abs(by_policy[, 1L] - y)) < 1e-5)
    observed_cap <- by_policy[, 2L]
    observed_tail <- y - observed_cap
    # Three parts of the annual loss gap, in euros per policy-year.
    freq_gap <- (p$ModelCount - count) * mu
    sev_gap <- observed_cap - p$ModelCount * mu
    tail_gap <- observed_tail - load * e
    stopifnot(max(abs(freq_gap + sev_gap + tail_gap - (y - b))) < 1e-5)
    band <- m2_reference_bands(m1, e, config$evaluation$risk_groups)
    factors <- list(DriverAge = groups$DriverAge, VehiclePower = groups$VehiclePower,
                    VehicleBrand = p$VehBrand, M1RiskBand = sprintf("%02d", band))
    stopifnot(all(lengths(factors) == n), !anyNA(unlist(lapply(factors, as.character))))
    # Restore the random state after calculating the intervals.
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had) old <- get(".Random.seed", envir = globalenv())
    on.exit({
        if (had) assign(".Random.seed", old, envir = globalenv())
        else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    }, add = TRUE)
    set.seed(config$project$seed)
    summaries <- folds <- intervals <- list()
    for (v in names(factors)) {
        values <- as.character(factors[[v]])
        for (g in unique(values[order(factors[[v]])])) {
            i <- which(values == g)
            years <- sum(e[i])
            claims1 <- sum(expected1[i])
            obs <- sum(y[i])
            ae1 <- obs / sum(a[i])
            ae2 <- obs / sum(b[i])
            rule <- m2_review_rule(years, claims1, ae1, ae2)
            key <- data.frame(Factor = v, Level = g)
            detail <- do.call(rbind, lapply(sort(unique(p$Fold[i])), function(k) {
                j <- i[p$Fold[i] == k]
                data.frame(key, Fold = k, Exposure = sum(e[j]), Claims = sum(p$ModelCount[j]),
                           M1AE = sum(y[j]) / sum(a[j]), M2AE = sum(y[j]) / sum(b[j]))
            }))
            folds[[length(folds) + 1L]] <- detail
            summaries[[length(summaries) + 1L]] <- data.frame(
                key, Policies = length(i), Exposure = years, Claims = sum(p$ModelCount[i]),
                ExpectedClaimsM1 = claims1, ExpectedClaimsM2 = sum(count[i]),
                ObservedLoss = obs, ExpectedM1 = sum(a[i]), ExpectedM2 = sum(b[i]),
                ObservedAnnualCost = obs / years, M1AE = ae1, M2AE = ae2, rule,
                FrequencyGap = sum(freq_gap[i]) / years, SeverityGap = sum(sev_gap[i]) / years,
                ExcessGap = sum(tail_gap[i]) / years, TotalGap = (obs - sum(b[i])) / years,
                FoldsFurtherFromOne = sum(abs(detail$M2AE - 1) > abs(detail$M1AE - 1)),
                FoldsObserved = nrow(detail))
            # Target the exploratory intervals at segments meeting the deterioration rule.
            if (rule$Deterioration) {
                intervals[[length(intervals) + 1L]] <- data.frame(
                    key, Iterations = config$evaluation$bootstrap_iterations,
                    ConfidenceLevel = config$evaluation$confidence_level,
                    m2_segment_intervals(y[i], e[i], a[i], b[i],
                                         config$evaluation$bootstrap_iterations,
                                         config$evaluation$confidence_level))
            }
        }
    }
    tab <- do.call(rbind, summaries)
    for (v in names(factors)) {
        block <- tab[tab$Factor == v, ]
        stopifnot(sum(block$Policies) == n, sum(block$Claims) == nrow(s))
        m2_check_close(c(sum(block$Exposure), sum(block$ObservedLoss), sum(block$ExpectedM2)),
                       c(sum(e), sum(y), sum(b)))
    }
    m2_check_close(tab$FrequencyGap + tab$SeverityGap + tab$ExcessGap, tab$TotalGap)
    # Use raw Pearson residuals for the count and capped Gamma components.
    residual_summary <- function(label, r) {
        stopifnot(length(r) > 0L, all(is.finite(r)))
        sq <- r^2
        q <- stats::quantile(r, c(0.01, 0.5, 0.99), names = FALSE)
        data.frame(Component = label, Rows = length(r), Mean = mean(r), MeanSquared = mean(sq),
                   Min = min(r), P01 = q[1], Median = q[2], P99 = q[3], Max = max(r),
                   TopPointOnePctShare = if (sum(sq) > 0)
                       100 * sum(head(sort(sq, decreasing = TRUE), ceiling(length(r) / 1000))) /
                       sum(sq) else 0)
    }
    residuals <- rbind(residual_summary("Frequency", (p$ModelCount - count) / sqrt(count)),
                       residual_summary("CappedSeverity", capped / mu[owner] - 1))
    ci <- if (length(intervals)) do.call(rbind, intervals) else
        data.frame(Factor = character(), Level = character())
    list(calibration = tab, folds = do.call(rbind, folds), residuals = residuals, intervals = ci)
}

export_m2_diagnostics <- function(x, directory) {
    if (!dir.exists(directory)) dir.create(directory, recursive = TRUE)
    paths <- file.path(directory, paste0("m2_diagnostic_", names(x), ".csv"))
    for (i in seq_along(x)) {
        z <- x[[i]]
        stopifnot(is.data.frame(z), !"IDpol" %in% names(z))
        utils::write.csv(z, paths[i], row.names = FALSE)
        back <- utils::read.csv(paths[i], check.names = FALSE,
                                colClasses = vapply(z, function(v) class(v)[1L], character(1)))
        stopifnot(identical(names(z), names(back)), identical(dim(z), dim(back)))
        for (v in names(z)) stopifnot(isTRUE(all.equal(
            z[[v]], back[[v]], tolerance = 1e-8, check.attributes = FALSE)))
    }
    paths
}
