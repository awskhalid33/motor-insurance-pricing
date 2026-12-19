# Section 6. Compare claim caps on the same validation policies.
# Run from the project root after the primary validation targets are complete.
# All temporary fits use training claims. No target or output file is written.

for (path in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(path)

# Estimate only the severity components. M1 and M3 share the same Gamma model.
cap_severities <- function(p, owner, amounts, cap, m2, m3, seed) {
    y <- pmin(amounts, cap)
    stopifnot(length(y) == length(owner), all(is.finite(y)), all(y > 0))
    g <- m3_screen_groups(validation_features(p))[owner, , drop = FALSE]
    part <- m3$severity
    for (v in names(part$levels)) {
        g[[v]] <- factor(g[[v]], levels = part$levels[[v]])
    }
    stopifnot(!anyNA(g))
    g$Amount <- y
    fit <- stats::glm(
        stats::reformulate(part$terms, response = "Amount"), data = g,
        family = stats::Gamma(link = "log"), contrasts = part$contrasts,
        control = stats::glm.control(maxit = 100L), method = fit_m1_gamma,
        singular.ok = FALSE, model = FALSE, y = FALSE, na.action = stats::na.fail
    )
    grouped <- m3_component(fit, FALSE)
    stopifnot(identical(names(grouped$coefficients), names(part$coefficients)))

    # The claim rows and predictor levels do not change with the cap.
    enc <- m2$severity$encoder
    z <- encode_m2(p[owner, pricing_predictors(), drop = FALSE], enc)
    params <- m2$severity$params
    stopifnot(all(z$fallback == 0), params$objective == "reg:gamma",
              params$max_depth == 3, params$min_child_weight == 100,
              m2$severity$rounds == 25, identical(colnames(z$x), enc$map$Column))
    params$base_score <- mean(y)
    dm <- xgboost::xgb.DMatrix(z$x, label = y, nthread = params$nthread)
    boosted <- m2_fit_component(dm, enc, params, m2$severity$rounds, seed)
    list(constant = mean(y), grouped = grouped, boosted = boosted)
}

check_validation_caps <- function(training, validation, setup, saved, pairs,
                                  m0, m1, m2, m3, config) {
    v <- validation_settings(config)
    models <- paste0("M", 0:3)
    tr <- setup$metrics
    p <- training$eligible
    a <- training$severity$ClaimAmount
    owner <- validation_owners(p, training$severity, "train")
    h <- validation$eligible
    hi <- validation_owners(h, validation$severity, "validation")
    e <- h$Exposure
    y <- h$ModelLoss
    n <- nrow(h)
    stopifnot(isTRUE(setup$verified), identical(v, setup$settings), setup$seed == 42,
              setequal(unlist(config$large_losses$sensitivity_quantiles), c(.99, 1)),
              !length(intersect(p$IDpol, h$IDpol)), identical(tr$Model, models),
              all(tr$Policies == nrow(p)), all(tr$Claims == length(a)),
              all(tr$ExpectedClaims > 0), identical(saved$metrics$Model, models),
              identical(colnames(saved$expected), models), identical(colnames(saved$cost), models),
              n == nrow(saved$data), all(e == saved$data$Exposure), all(y == saved$data$Loss),
              all(h$ModelCount == saved$data$Claims),
              all(m2$parameters$XGBoost == as.character(utils::packageVersion("xgboost"))))
    m2_check_close(tr$Exposure, rep(sum(p$Exposure), 4))
    largest <- numeric(n)
    imax <- which.max(validation$severity$ClaimAmount)
    largest[hi[imax]] <- validation$severity$ClaimAmount[imax]
    m2_check_close(largest, saved$data$Largest)

    # Check the saved scores by policy identifier before reusing the frequencies.
    scores <- validation_predict(h, m0, m1, m2, m3, setup$allowance)$scores
    for (m in models) {
        m2_check_close(scores[[m]]$ExpectedClaims, saved$expected[, m], 1e-8)
        m2_check_close(scores[[m]]$AnnualRiskCost, saved$cost[, m], 1e-8)
    }
    freq <- saved$expected / e
    x <- validation_features(h)
    groups <- m3_screen_groups(x)
    costs <- list()
    assumptions <- list()
    for (q in c(.995, .99, 1)) {
        cap <- if (q == 1) Inf else as.numeric(stats::quantile(a, q, type = 7))
        excess <- sum(pmax(a - cap, 0))
        flat <- excess / sum(p$Exposure)
        linked <- excess / tr$ExpectedClaims
        m2_check_close(linked * tr$ExpectedClaims, rep(excess, 4))
        m2_check_close(sum(pmin(a, cap)) + excess, sum(a))
        if (q == 1) stopifnot(excess == 0, flat == 0, all(linked == 0))
        if (q == .995) {
            m2_check_close(c(cap, flat), c(setup$cap, setup$allowance))
            base <- saved$cost - flat
        } else {
            tmp <- cap_severities(p, owner, a, cap, m2, m3, setup$seed)
            glm_mean <- m3_component_prediction(tmp$grouped, groups)
            boost <- m2_score_component(tmp$boosted, m2_predictors(x))
            original <- m2_score_component(m2$severity, m2_predictors(x))
            stopifnot(identical(boost$fallback, original$fallback))
            sev <- cbind(M0 = rep(tmp$constant, n), M1 = glm_mean,
                         M2 = boost$value, M3 = glm_mean)
            base <- freq * sev
        }
        label <- if (q == .995) "99.5" else if (q == .99) "99" else "Uncapped"
        assumptions[[label]] <- data.frame(Treatment = label, CapEUR = cap,
            TrainingAbove = sum(a > cap), TrainingExcess = excess, FlatPerYear = flat,
            ValidationAbove = sum(validation$severity$ClaimAmount > cap))
        if (q == 1) {
            costs[[label]] <- base
        } else {
            costs[[paste(label, "flat")]] <- if (q == .995) saved$cost else base + flat
            costs[[paste(label, "linked")]] <- base + sweep(freq, 2, linked, "*")
        }
    }
    # All treatments use original losses. Each draw resamples whole policies once.
    cost <- do.call(cbind, unname(costs))
    stopifnot(ncol(cost) == 20L, nrow(cost) == n, all(is.finite(cost)), all(cost > 0))
    colnames(cost) <- NULL
    contributions <- function(loss) vapply(seq_len(ncol(cost)), function(j) {
        validation_contributions(loss, e, cost[, j])
    }, numeric(n))
    values <- contributions(y)
    dev <- colSums(values) / sum(e)
    stress <- colSums(contributions(pmax(0, y - largest))) / sum(e)
    ae <- sum(y) / colSums(cost * e)
    m2_check_close(dev[1:4], saved$metrics$TweedieDeviance, 1e-8)
    m2_check_close(ae[1:4], saved$metrics$LossAE, 1e-8)
    for (j in seq_along(dev)) m2_check_close(dev[j], loss_cost_deviance(y, cost[, j], e))
    draws <- validation_draws(values, v$bootstrap_iterations, setup$seed)
    stopifnot(all(draws > 0), all(stress > 0))
    compare <- function(b, j) {
        ci <- validation_ci(1 - draws[, j] / draws[, b], v$confidence_level)
        100 * c(GainPct = 1 - dev[j] / dev[b], LowerPct = ci[1], UpperPct = ci[2],
                WithoutMaxPct = 1 - stress[j] / stress[b])
    }
    # Check the primary comparisons and both confidence limits against the pipeline.
    for (k in seq_len(nrow(pairs))) {
        r <- pairs[k, ]
        m2_check_close(compare(match(r$Reference, models), match(r$Challenger, models)),
                       c(r$GainPct, r$LowerPct, r$UpperPct, r$GainWithoutLargestPct))
    }
    table <- data.frame(Treatment = rep(names(costs), each = 4), Model = rep(models, 5),
                        Deviance = dev, LossAE = ae,
                        PortfolioPass = ae >= v$calibration_lower & ae <= v$calibration_upper)
    rows <- function(index, base) {
        stats <- t(vapply(seq_along(index), function(i) compare(base[i], index[i]),
                          compare(1, 2)))
        data.frame(table[index, 1:2], Reference = table$Model[base], stats, row.names = NULL)
    }
    within <- rows(5:20, rep(1:4, 4))[, -3]
    across <- rows(which(table$Model != "M0"), rep(c(1, 2, 2), 5) + rep(0:4 * 4, each = 3))
    cat("\n1. Training caps and allowances in EUR\n\n")
    print(do.call(rbind, assumptions), row.names = FALSE, digits = 9)
    cat("\n2. Validation results on original losses\n\n")
    print(table, row.names = FALSE, digits = 8)
    cat("\n3. Change against the SAME model at 99.5% with flat loading\n\n")
    print(within, row.names = FALSE, digits = 6)
    cat("\n4. Model comparisons under the SAME treatment\n\n")
    print(across, row.names = FALSE, digits = 6)
    cat("\nPositive gains indicate lower deviance. Intervals use 2,000 paired policy draws.\n",
        "WithoutMaxPct sets only the largest validation claim to zero with predictions fixed.\n",
        "These sensitivity checks leave the primary decisions unchanged.\n", sep = "")
    invisible(list(portfolio = table, within = within, across = across))
}

check_validation_caps(
    targets::tar_read(training_data), targets::tar_read(validation_data),
    targets::tar_read(validation_setup), targets::tar_read(validation_scored),
    targets::tar_read(validation_pairs), targets::tar_read(reference_tariff),
    targets::tar_read(actuarial_tariff), targets::tar_read(m2_tariff),
    targets::tar_read(m3_tariff), targets::tar_read(config)
)
