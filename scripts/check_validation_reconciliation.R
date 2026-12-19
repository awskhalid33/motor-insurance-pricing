# Section 2. Refit fixed specifications using training records only.
# Run from the project root. This diagnostic writes no data or model files.
for (path in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(path)

# Reconstruct the recorded outcomes from matched individual claims. Keep
# the original eligibility indicator and reported counts separate throughout.
reconcile_partition <- function(part, label) {
    p <- part$policies
    s <- part$severity
    validation_owners(part$eligible, s, label)
    stopifnot(label %in% c("train", "validation"), all(p$Partition == label),
              !anyNA(p$IDpol), !anyDuplicated(p$IDpol), !anyNA(p$ModelEligible),
              all(is.finite(p$Exposure)), all(p$Exposure > 0),
              length(p$ClaimNb) == nrow(p), all(is.finite(p$ClaimNb)),
              all(p$ClaimNb >= 0), all(p$ClaimNb == floor(p$ClaimNb)),
              setequal(p$IDpol[p$ModelEligible], part$eligible$IDpol),
              setequal(p$IDpol[!p$ModelEligible], part$quarantined$IDpol))
    if (label == "train") stopifnot(all(p$Fold %in% 1:5))
    else stopifnot(all(is.na(p$Fold)))
    i <- match(s$IDpol, p$IDpol)
    stopifnot(!anyNA(i), all(p$ModelEligible[i]))
    if (label == "train") stopifnot(all(p$Fold[i] == s$Fold))
    n <- tabulate(i, nbins = nrow(p))
    loss <- numeric(nrow(p))
    sums <- rowsum(s$ClaimAmount, i, reorder = FALSE)
    loss[as.integer(rownames(sums))] <- sums[, 1L]
    stopifnot(all(n <= p$ClaimNb), all(p$ModelEligible == (p$ClaimNb == 0 | n > 0)))
    j <- match(part$eligible$IDpol, p$IDpol)
    stopifnot(all(n[j] == part$eligible$ModelCount))
    m2_check_close(loss[j], part$eligible$ModelLoss)
    m2_check_close(p$Exposure[j], part$eligible$Exposure)
    # Keep the original eligible ordering for the reproduction check.
    o <- c(j, which(!p$ModelEligible))
    list(p = p[o, , drop = FALSE], claims = s, count = n[o], loss = loss[o])
}

reconciliation_case <- function(x, scenario) {
    p <- x$p
    keep <- switch(scenario, Primary = p$ModelEligible,
                   Strict = p$ClaimNb == x$count, CapYear = p$ModelEligible,
                   AllRecorded = rep(TRUE, nrow(p)), Reported = rep(TRUE, nrow(p)),
                   stop("Unknown scenario."))
    if (scenario == "CapYear") p$Exposure <- pmin(p$Exposure, 1)
    p <- p[keep, , drop = FALSE]
    p$ModelCount <- if (scenario == "Reported") p$ClaimNb else x$count[keep]
    if (scenario == "Reported") {
        p$ModelLoss <- NULL
        return(list(p = p, claims = NULL))
    }
    p$ModelLoss <- x$loss[keep]
    s <- x$claims[x$claims$IDpol %in% p$IDpol, , drop = FALSE]
    stopifnot(nrow(s) == sum(p$ModelCount))
    m2_check_close(sum(s$ClaimAmount), sum(p$ModelLoss))
    list(p = p, claims = s)
}

# Re-estimate a grouped GLM using the specified terms and unit observation weights.
reconciliation_glm <- function(groups, scoring, terms, response, exposure = NULL) {
    stopifnot(length(response) == nrow(groups), all(is.finite(response)))
    groups$Response <- response
    if (is.null(exposure)) {
        stopifnot(all(response > 0))
        fit <- stats::glm(stats::reformulate(terms, "Response"), data = groups,
            family = stats::Gamma(link = "log"), method = fit_m1_gamma,
            control = stats::glm.control(maxit = 100L), singular.ok = FALSE,
            model = FALSE, y = FALSE, na.action = stats::na.fail)
    } else {
        stopifnot(length(exposure) == nrow(groups), all(exposure > 0), all(response >= 0))
        groups$Exposure <- exposure
        scoring$Exposure <- 1
        fit <- stats::glm(stats::reformulate(c(terms, "offset(log(Exposure))"), "Response"),
            data = groups, family = stats::poisson(link = "log"),
            control = stats::glm.control(maxit = 100L), singular.ok = FALSE,
            model = FALSE, y = FALSE, na.action = stats::na.fail)
    }
    stopifnot(fit$converged, all(is.finite(stats::coef(fit))))
    value <- as.numeric(stats::predict(fit, newdata = scoring, type = "response"))
    stopifnot(length(value) == nrow(scoring), all(is.finite(value)), all(value > 0))
    value
}

reconciliation_predictions <- function(fitting, features, m2, m3, seed) {
    p <- fitting$p
    stopifnot(all(p$Partition == "train"), !length(intersect(p$IDpol, features$IDpol)))
    g <- m3_screen_groups(validation_features(p))
    h <- m3_screen_groups(features)
    g[] <- lapply(g, function(v) {
        f <- factor(v)
        stats::relevel(f, ref = which.max(tabulate(as.integer(f))))
    })
    main <- m3$severity$terms
    stopifnot(setequal(main, names(g)), setequal(m3$frequency$terms,
              c(main, "DriverAge:BonusMalus")), identical(m3$specification, "F"))
    poisson <- function(terms) reconciliation_glm(g, h, terms, p$ModelCount, p$Exposure)
    f0 <- poisson(c("DriverAge", "VehiclePower"))
    f1 <- poisson(main)
    f3 <- poisson(m3$frequency$terms)
    fp <- m2$frequency$params
    enc <- fit_m2_encoder(p)
    dm <- m2_frequency_matrix(p, enc, fp$nthread, labelled = TRUE)
    fit <- m2_fit_component(dm$matrix, enc, fp, m2$frequency$rounds, seed)
    x <- m2_predictors(features)
    f2 <- m2_score_component(fit, x, features$Exposure)
    stopifnot(all(f2$fallback == 0))
    rate <- cbind(M0 = f0, M1 = f1, M2 = f2$value / features$Exposure, M3 = f3)
    rm(dm, fit)
    if (is.null(fitting$claims)) return(list(rate = rate))

    s <- fitting$claims
    owner <- match(s$IDpol, p$IDpol)
    stopifnot(all(s$Partition == "train"), !anyNA(owner),
              all(tabulate(owner, nbins = nrow(p)) == p$ModelCount))
    cap <- as.numeric(stats::quantile(s$ClaimAmount, .995, type = 7))
    y <- pmin(s$ClaimAmount, cap)
    flat <- sum(s$ClaimAmount - y) / sum(p$Exposure)
    shared <- reconciliation_glm(g[owner, , drop = FALSE], h, main, y)
    z <- p[owner, pricing_predictors(), drop = FALSE]
    enc <- fit_m2_encoder(z)
    gp <- m2$severity$params
    gp$base_score <- mean(y)
    dm <- xgboost::xgb.DMatrix(encode_m2(z, enc)$x, label = y, nthread = gp$nthread)
    fit <- m2_fit_component(dm, enc, gp, m2$severity$rounds, seed)
    boosted <- m2_score_component(fit, x)
    stopifnot(all(boosted$fallback == 0))
    sev <- cbind(M0 = rep(mean(y), nrow(h)), M1 = shared, M2 = boosted$value, M3 = shared)
    list(rate = rate, cost = rate * sev + flat, cap = cap, flat = flat)
}

check_reconciliation <- function(training, validation, saved, setup, m2, m3) {
    tr <- reconcile_partition(training, "train")
    va <- reconcile_partition(validation, "validation")
    stopifnot(isTRUE(setup$verified), setup$settings$tweedie_power == 1.5,
              !length(intersect(tr$p$IDpol, va$p$IDpol)), m2$probability == .995,
              m2$frequency$rounds == 588, m2$severity$rounds == 25,
              all(m2$parameters$XGBoost == as.character(utils::packageVersion("xgboost"))))
    models <- paste0("M", 0:3)
    ref <- validation$eligible
    stopifnot(identical(colnames(saved$cost), models), identical(colnames(saved$expected), models),
              nrow(ref) == nrow(saved$data), all(ref$Exposure == saved$data$Exposure),
              all(ref$ModelLoss == saved$data$Loss), all(ref$ModelCount == saved$data$Claims))
    # Use identical policies, original exposures and original recorded losses here.
    common <- ref$ClaimNb == ref$ModelCount
    cpop <- ref[common, , drop = FALSE]
    scenarios <- c("Primary", "Strict", "CapYear", "AllRecorded", "Reported")
    pop <- summary <- comparisons <- list()
    for (key in scenarios) {
        cat("Checking", key, "\n")
        train <- reconciliation_case(tr, key)
        valid <- reconciliation_case(va, key)
        p <- train$p
        h <- valid$p
        e <- h$Exposure
        pred <- reconciliation_predictions(train, validation_features(h), m2, m3, setup$seed)
        counts <- pred$rate * e
        if (key == "Primary") {
            stopifnot(identical(h$IDpol, ref$IDpol))
            m2_check_close(c(pred$cap, pred$flat), c(setup$cap, setup$allowance))
            for (m in models) {
                m2_check_close(pred$rate[, m], saved$expected[, m] / e, 1e-5)
                m2_check_close(pred$cost[, m], saved$cost[, m], 1e-5)
            }
            cat("Primary scores reproduced for all four models.\n")
        }
        reported <- key == "Reported"
        pop[[key]] <- data.frame(Scenario = key, TrainN = nrow(p), TrainYears = sum(p$Exposure),
            TrainClaims = sum(p$ModelCount), ValidN = nrow(h), ValidYears = sum(e),
            ValidClaims = sum(h$ModelCount), RecordedEUR = if (reported) NA_real_ else sum(h$ModelLoss),
            Cap = if (reported) NA_real_ else pred$cap, Loading = if (reported) NA_real_ else pred$flat)
        tab <- data.frame(Scenario = key, Model = models,
            CountAE = sum(h$ModelCount) / colSums(counts),
            Poisson = vapply(models, function(m) frequency_deviance(h$ModelCount, pred$rate[, m], e),
                             numeric(1)), LossAE = NA_real_, Tweedie = NA_real_, CommonDev = NA_real_)
        if (!reported) {
            j <- match(cpop$IDpol, h$IDpol)
            stopifnot(!anyNA(j), all(cpop$ModelLoss == h$ModelLoss[j]))
            tab$LossAE <- sum(h$ModelLoss) / colSums(pred$cost * e)
            for (k in seq_along(models)) {
                tab$Tweedie[k] <- loss_cost_deviance(h$ModelLoss, pred$cost[, k], e)
                tab$CommonDev[k] <- loss_cost_deviance(cpop$ModelLoss, pred$cost[j, k], cpop$Exposure)
            }
            idx <- which.max(valid$claims$ClaimAmount)
            largest <- numeric(nrow(h))
            largest[match(valid$claims$IDpol[idx], h$IDpol)] <- valid$claims$ClaimAmount[idx]
            result <- list(data = data.frame(Exposure = e, Loss = h$ModelLoss, Largest = largest),
                           cost = pred$cost, metrics = data.frame(TweedieDeviance = tab$Tweedie))
            pairs <- validation_comparisons(result, setup)
            k <- pairs$Reference == "M1" | pairs$Challenger == "M1"
            comparisons[[key]] <- data.frame(Scenario = key, pairs[k, c("Reference","Challenger",
                "GainPct","LowerPct","UpperPct","GainWithoutLargestPct")])
        }
        summary[[key]] <- tab
        invisible(gc())
    }
    out <- lapply(list(population = pop, results = summary, pairs = comparisons), function(x) {
        z <- do.call(rbind, x)
        rownames(z) <- NULL
        z
    })
    cat("\n1. Scenario populations and training assumptions\n\n")
    print(out$population, row.names = FALSE, digits = 9)
    cat("\n2. Scenario metrics. CommonDev uses", nrow(cpop), "common validation policies.\n\n")
    print(out$results, row.names = FALSE, digits = 8)
    cat("\n3. Paired percentage gains within each recorded-loss scenario\n\n")
    print(out$pairs, row.names = FALSE, digits = 6)
    cat("\nAllRecorded counts only matched claims. Missing amounts remain unresolved.\n",
        "Reported uses claim counts alone. No severity or cost is inferred.\n",
        "No saved model, decision or assignment has changed.\n", sep = "")
    invisible(out)
}

check_reconciliation(
    targets::tar_read(training_data), targets::tar_read(validation_data),
    targets::tar_read(validation_scored), targets::tar_read(validation_setup),
    targets::tar_read(m2_tariff), targets::tar_read(m3_tariff)
)
