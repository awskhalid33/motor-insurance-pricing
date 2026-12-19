# The frequency interaction is the only change to the grouped M1 tariff.
m3_component <- function(fit, frequency) {
    variables <- c("DriverAge", "VehiclePower", "VehicleAge", "BonusMalus",
                   "Area", "VehicleBrand", "VehicleFuel", "Region")
    terms <- attr(stats::terms(fit), "term.labels")
    required <- if (frequency) c(variables, "DriverAge:BonusMalus") else variables
    family <- if (frequency) "poisson" else "Gamma"
    if (!inherits(fit, "glm") || !isTRUE(fit$converged) ||
        !identical(fit$family$family, family) || fit$family$link != "log" ||
        !setequal(names(fit$xlevels), variables) || !setequal(terms, required) ||
        fit$rank != length(coef(fit)) || any(!is.finite(coef(fit)))) {
        stop("Unexpected specification in the M3 component.")
    }
    # Keep only the scoring information. Frequency is predicted at one year.
    list(terms = terms, levels = fit$xlevels, contrasts = fit$contrasts,
         coefficients = stats::coef(fit))
}

m3_component_prediction <- function(part, groups) {
    vars <- names(part$levels)
    stopifnot(is.data.frame(groups), nrow(groups) > 0L, all(vars %in% names(groups)))
    x <- groups[, vars, drop = FALSE]
    for (v in vars) {
        x[[v]] <- factor(as.character(x[[v]]), levels = part$levels[[v]])
        if (anyNA(x[[v]])) stop("Missing or unseen M3 level in ", v)
    }
    form <- stats::reformulate(part$terms, env = baseenv())
    value <- numeric(nrow(x))
    for (start in seq.int(1L, nrow(x), by = 25000L)) {
        i <- start:min(nrow(x), start + 24999L)
        mat <- stats::model.matrix(form, x[i, , drop = FALSE], contrasts.arg = part$contrasts)
        stopifnot(identical(colnames(mat), names(part$coefficients)), nrow(mat) == length(i))
        value[i] <- exp(drop(mat %*% part$coefficients))
    }
    stopifnot(all(is.finite(value)), all(value > 0))
    value
}

predict_m3_tariff <- function(model, policies) {
    cols <- c("IDpol", "Exposure", pricing_predictors())
    stopifnot(is.data.frame(policies), nrow(policies) > 0L,
              !anyDuplicated(names(policies)), all(cols %in% names(policies)),
              !anyNA(policies$IDpol), !anyDuplicated(policies$IDpol),
              is.numeric(policies$Exposure), all(is.finite(policies$Exposure)),
              all(policies$Exposure > 0), length(model$annual_loading) == 1L,
              is.finite(model$annual_loading), model$annual_loading >= 0)
    p <- policies[, cols, drop = FALSE]
    if (anyNA(p)) stop("Missing M3 scoring values.")
    x <- m3_screen_groups(p)
    rate <- m3_component_prediction(model$frequency, x)
    sev <- m3_component_prediction(model$severity, x)
    cost <- rate * sev + model$annual_loading
    e <- p$Exposure
    stopifnot(all(is.finite(cost)), all(is.finite(cost * e)), all(cost > 0))
    data.frame(IDpol = p$IDpol, Exposure = e, ExpectedClaims = rate * e,
               AnnualFrequency = rate, MeanSeverity = sev,
               AnnualExcessLoading = model$annual_loading,
               AnnualRiskCost = cost, ExpectedLoss = cost * e)
}

fit_m3_tariff <- function(training, benchmark, config) {
    owner <- m2_split_indices(training, 1L)$owner
    p <- training$eligible
    s <- training$severity
    if ("ModelEligible" %in% names(p)) stopifnot(all(p$ModelEligible))
    q <- config$large_losses$primary_quantile
    stopifnot(isTRUE(q == .995), nrow(s) > 0L)
    cap <- as.numeric(stats::quantile(s$ClaimAmount, q, type = 7))
    amount <- pmin(s$ClaimAmount, cap)
    loading <- sum(s$ClaimAmount - amount) / sum(p$Exposure)
    sums <- rowsum(s$ClaimAmount, owner, reorder = FALSE)
    check <- numeric(nrow(p))
    check[as.integer(rownames(sums))] <- sums[, 1L]
    m2_check_close(check, p$ModelLoss, 1e-9)
    gamma <- Filter(function(z) inherits(z, "glm") && z$family$family == "Gamma", benchmark)
    if (length(gamma) != 1L) stop("Could not identify the M1 severity model.")
    g <- gamma[[1L]]
    stopifnot(is.null(g$offset) || all(g$offset == 0), all(g$prior.weights == 1))
    actual <- if (is.null(g$y)) fitted(g) * (1 + g$residuals) else g$y
    m2_check_close(sort(as.numeric(actual)), sort(amount), 1e-7)
    severity <- m3_component(g, FALSE)

    groups <- m3_screen_groups(p)
    f <- m3_screen_fit(groups, p$ModelCount, p$Exposure, "frequency")
    frequency <- m3_component(f$fit, TRUE)
    annual <- m3_component_prediction(frequency, groups)
    m2_check_close(annual * p$Exposure, as.numeric(fitted(f$fit)), 1e-7)
    m2_check_close(sum(annual * p$Exposure), nrow(s), 1e-7)
    list(specification = "F", frequency = frequency, severity = severity,
         probability = q, threshold = cap, annual_loading = loading)
}

m3_training_report <- function(training, model, benchmark, screen, diagnostics) {
    p <- training$eligible
    s <- training$severity
    owner <- m2_split_indices(training, 1L)$owner
    z <- predict_m3_tariff(model, p)
    original <- predict_actuarial_tariff(benchmark, p, "constant")
    stopifnot(identical(z$IDpol, p$IDpol), identical(original$IDpol, p$IDpol),
              all(original$ExpectedClaims > 0))
    e <- p$Exposure
    # Rebuild M1 costs using the retained Gamma component and original frequency.
    m2_check_close(original$ExpectedClaims / e * z$MeanSeverity + model$annual_loading,
                   original$AnnualRiskCost, 1e-7)
    m2_check_close(z$ExpectedClaims * z$MeanSeverity + e * model$annual_loading,
                   z$ExpectedLoss, 1e-7)
    y <- pmin(s$ClaimAmount, model$threshold)
    m2_check_close(sum(s$ClaimAmount - y), sum(z$AnnualExcessLoading * e))
    fitted_row <- data.frame(
        Evaluation = "Fitted", Policies = nrow(p), Exposure = sum(e), Claims = nrow(s),
        ExpectedClaims = sum(z$ExpectedClaims), RecordedLoss = sum(p$ModelLoss),
        ExpectedLoss = sum(z$ExpectedLoss),
        FrequencyDeviance = frequency_deviance(p$ModelCount, z$AnnualFrequency, e),
        SeverityDeviance = severity_deviance(y, z$MeanSeverity[owner]),
        TweedieDeviance = loss_cost_deviance(p$ModelLoss, z$AnnualRiskCost, e),
        LossAE = sum(p$ModelLoss) / sum(z$ExpectedLoss)
    )
    out <- screen$overall[screen$overall$Model == "F", , drop = FALSE]
    stopifnot(nrow(out) == 1L, out$Policies == nrow(p), out$Claims == nrow(s))
    cv_row <- data.frame(Evaluation = "Out of fold", out[, names(fitted_row)[-1], drop = FALSE])
    metrics <- rbind(fitted_row, cv_row)
    stopifnot(all(is.finite(as.matrix(metrics[, -1]))))
    params <- data.frame(Probability = model$probability, Cap = model$threshold,
                         AnnualLoading = model$annual_loading,
                         FrequencyParameters = length(model$frequency$coefficients),
                         SeverityParameters = length(model$severity$coefficients))
    coefficients <- do.call(rbind, lapply(c("frequency", "severity"), function(v) {
        b <- model[[v]]$coefficients
        data.frame(Component = v, Term = names(b), Estimate = unname(b),
                   ExpEstimate = exp(unname(b)))
    }))
    groups <- m3_screen_groups(p)
    order_groups <- function(x, raw) names(sort(tapply(raw, x, min)))
    age <- order_groups(groups$DriverAge, p$DrivAge)
    bonus <- order_groups(groups$BonusMalus, p$BonusMalus)
    cells <- diagnostics$cells
    i <- match(cells$DriverAge, age)
    j <- match(cells$BonusMalus, bonus)
    stopifnot(!anyNA(i), !anyNA(j), nrow(cells) == length(age) * length(bonus),
              !anyDuplicated(cells[c("DriverAge", "BonusMalus")]))
    # Check the Poisson score equations in every fitted age by bonus-malus cell.
    key <- match(groups$DriverAge, age) + length(age) * (match(groups$BonusMalus, bonus) - 1L)
    totals <- rowsum(cbind(p$ModelCount, z$ExpectedClaims), key, reorder = TRUE)
    m2_check_close(totals[, 1L], totals[, 2L], 1e-6)
    m2_check_close(cells$Claims, totals[i + length(age) * (j - 1L), 1L])
    chart <- cells[order(j, i), c("DriverAge", "BonusMalus", "Claims", "MinFittingClaims",
                                  "ChangeInExpectedCountPct", "ContainsLargest")]
    list(metrics = metrics, parameters = params, coefficients = coefficients, cells = chart)
}

export_m3_training <- function(report, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    tables <- report[c("metrics", "parameters", "coefficients")]
    paths <- file.path(folder, paste0("m3_training_", names(tables), ".csv"))
    for (i in seq_along(tables)) {
        z <- tables[[i]]
        stopifnot(!"IDpol" %in% names(z))
        utils::write.csv(z, paths[i], row.names = FALSE)
        back <- utils::read.csv(paths[i], check.names = FALSE)
        stopifnot(identical(names(back), names(z)), identical(dim(back), dim(z)),
                  isTRUE(all.equal(back, z, tolerance = 1e-9, check.attributes = FALSE)))
    }
    paths
}

# Compare aggregate out-of-fold claim counts on the same exposures.
plot_m3_cells <- function(report, folder) {
    cells <- report$cells
    age <- unique(cells$DriverAge)
    bm <- unique(cells$BonusMalus)
    change <- cells$ChangeInExpectedCountPct
    stopifnot(length(age) == 5L, length(bm) == 5L, nrow(cells) == 25L,
              all(is.finite(change)), all(cells$Claims >= 0))
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    path <- file.path(folder, "m3_frequency_cells.png")
    grDevices::png(path, width = 2300, height = 1540, res = 185, bg = "white")
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device), add = TRUE)
    par(mar = rep(.1, 4), family = "sans", xaxs = "i", yaxs = "i")
    plot.new()
    plot.window(c(0, 12), c(0, 8))
    ink <- "#17334A"
    muted <- "#40586A"
    text(.42, 7.59, "Change in expected claim counts from M1 to M3", adj = 0,
         font = 2, cex = 1.48, col = ink)
    text(.42, 7.13, "Out-of-fold training predictions on the same policies and exposures",
         adj = 0, col = muted, cex = .97)
    x <- 3.04 + 1.88 * (0:4)
    y <- 5.42 - .96 * (0:4)
    text(.42, 6.26, "Driver age", adj = 0, font = 2, cex = .93, col = muted)
    text(mean(x), 6.66, "Bonus-malus", font = 2, cex = 1, col = ink)
    text(x, 6.26, bm, font = 2, cex = .93, col = muted)
    text(.42, y, base::sub("65 and above", "65+", age, fixed = TRUE),
         adj = 0, font = 2, cex = .94, col = muted)
    # The same absolute percentage change has the same colour intensity in each direction.
    scale <- max(1, max(abs(change)))
    for (i in seq_len(nrow(cells))) {
        a <- x[match(cells$BonusMalus[i], bm)]
        b <- y[match(cells$DriverAge[i], age)]
        tint <- abs(change[i]) / scale
        rgb <- grDevices::col2rgb(if (change[i] < 0) "#E4AD5B" else "#559CC8")
        shade <- (1 - tint) * c(243, 246, 248) + tint * as.numeric(rgb)
        fill <- grDevices::rgb(shade[1], shade[2], shade[3], maxColorValue = 255)
        rect(a - .91, b - .45, a + .91, b + .45, col = fill, border = NA)
        label <- if (abs(change[i]) < .05) "0.0%" else sprintf("%+.1f%%", change[i])
        text(a, b + .105, label, font = 2, cex = 1.11, col = "#102F45")
        text(a, b - .185, paste(format(cells$Claims[i], big.mark = ","), "claims"),
             cex = .77, col = "#1C3B4C")
    }
    text(.42, .76, "Blue indicates higher expected counts and gold indicates lower expected counts.",
         adj = 0, col = muted, cex = .84)
    text(.42, .38, "Counts beneath the percentages are observed claims. Small counts limit the precision of the comparison.",
         adj = 0, col = muted, cex = .84)
    path
}
