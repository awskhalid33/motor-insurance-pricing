# Illustrative annual premiums before tax. The base case has no reinsurance.
commercial_terms <- function(pricing) {
    fields <- c("fixed_expense", "reinsurance_premium", "commission_rate",
                "variable_expense_rate", "profit_margin")
    a <- vapply(fields, function(key) {
        value <- pricing[[key]]
        if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value < 0)
            stop("Invalid pricing input for ", key)
        as.numeric(value)
    }, numeric(1))
    if (!identical(pricing$currency, "EUR") || a[2] != 0)
        stop("Expected EUR and no reinsurance. Check retained losses before adding cover.")
    d <- 1 - sum(a[3:5])
    if (d <= 0) stop("The premium denominator must be positive.")
    cuts <- unlist(pricing$rate_change_thresholds, use.names = FALSE)
    shocks <- unlist(pricing$claims_inflation_stresses, use.names = FALSE)
    if (!is.numeric(cuts) || !is.numeric(shocks) ||
        !identical(as.numeric(cuts), c(.10, .25)) ||
        !identical(as.numeric(shocks), c(.10, .20)))
        stop("Check the movement thresholds and inflation stresses.")
    list(fixed = a[[1]], commission = a[[3]], variable = a[[4]], margin = a[[5]],
         denominator = d, cuts = cuts, shocks = c(0, shocks))
}

commercial_quote <- function(cost, terms) {
    if (!is.numeric(cost) || !length(cost) || any(!is.finite(cost)) || any(cost < 0) ||
        !isTRUE(is.finite(terms$denominator) && terms$denominator > 0))
        stop("Invalid cost or premium denominator.")
    price <- (cost + terms$fixed) / terms$denominator
    if (any(!is.finite(price)) || any(price <= 0)) stop("Invalid annual premium.")
    price
}

# Only quoted prices and exposures enter the validation multipliers.
commercial_multipliers <- function(price, exposure) {
    stopifnot(is.matrix(price), is.numeric(price), nrow(price) > 0L,
              identical(colnames(price), paste0("M", 0:3)),
              all(is.finite(price)), all(price > 0), is.numeric(exposure),
              length(exposure) == nrow(price), all(is.finite(exposure)), all(exposure > 0))
    total <- colSums(price * exposure)
    ref <- c("M0", "M0", "M0", "M1", "M1")
    alt <- c("M1", "M2", "M3", "M2", "M3")
    data.frame(Reference = ref, Challenger = alt, ReferenceEUR = unname(total[ref]),
               ChallengerEUR = unname(total[alt]), Multiplier = unname(total[ref] / total[alt]))
}

# Counts refer to policies. Aggregate premiums and loss ratios allow for exposure.
commercial_movement <- function(base, alt, e, loss, groups, cuts) {
    n <- length(e)
    stopifnot(n > 0, length(base) == n, length(alt) == n, length(loss) == n,
              all(is.finite(c(base, alt, e, loss))), all(base > 0), all(alt > 0),
              all(e > 0), all(loss >= 0), !anyNA(groups), all(lengths(groups) == n))
    # Remove rounding noise at the exact 10% and 25% boundaries.
    change <- round(alt / base - 1, 12)
    block <- function(i, factor, level) {
        b <- sum(e[i] * base[i])
        a <- sum(e[i] * alt[i])
        z <- change[i]
        data.frame(Factor = factor, Level = as.character(level), Policies = length(i),
            Exposure = sum(e[i]), ReferenceEUR = b, ChallengerEUR = a,
            BookChangePct = 100 * (a/b - 1), RecordedLossEUR = sum(loss[i]),
            ReferenceLossRatioPct = 100 * sum(loss[i])/b,
            ChallengerLossRatioPct = 100 * sum(loss[i])/a,
            DownOver25Pct = 100 * mean(z < -cuts[2]), DownOver10Pct = 100 * mean(z < -cuts[1]),
            Within10Pct = 100 * mean(abs(z) <= cuts[1]), UpOver10Pct = 100 * mean(z > cuts[1]),
            UpOver25Pct = 100 * mean(z > cuts[2]))
    }
    out <- list(block(seq_len(n), "Portfolio", "All"))
    for (f in names(groups)) {
        by_level <- split(seq_len(n), groups[[f]], drop = TRUE)
        for (l in names(by_level)) out[[length(out) + 1L]] <- block(by_level[[l]], f, l)
    }
    do.call(rbind, out)
}

commercial_stress <- function(premium, years, actual, terms) {
    stopifnot(all(is.finite(c(premium, years, actual))), premium > 0, years > 0, actual > 0)
    claims <- actual * (1 + terms$shocks)
    costs <- terms$fixed * years + (terms$commission + terms$variable) * premium
    result <- premium - claims - costs
    restore <- claims / (actual / premium)
    target <- (claims + terms$fixed * years) / terms$denominator
    data.frame(InflationPct = 100 * terms$shocks, PremiumEUR = premium, ClaimsEUR = claims,
               LossRatioPct = 100 * claims / premium, ResultEUR = result,
               MarginPct = 100 * result / premium,
               RestoreOriginalLRPct = 100 * (restore / premium - 1),
               ReachTargetMarginPct = 100 * (target / premium - 1))
}

commercial_review <- function(scored, terms, factors) {
    d <- scored$data
    e <- d$Exposure
    y <- d$Loss
    price <- commercial_quote(scored$cost, terms)
    stopifnot(identical(factors, commercial_multipliers(price, e)),
              nrow(d) == nrow(price), all(is.finite(y)), all(y >= 0), sum(y) > 0,
              identical(scored$metrics$Model, colnames(price)),
              all(scored$metrics$Policies == nrow(d)))
    m2_check_close(colSums(scored$cost * e), scored$metrics$ExpectedLoss)
    m2_check_close(rep(sum(y), 4), scored$metrics$RecordedLoss)
    groups <- d[c("DriverAge", "VehiclePower")]
    total <- colSums(price * e)
    fixed <- terms$fixed * sum(e)
    expected <- colSums(scored$cost * e)
    m2_check_close(total * terms$denominator, expected + fixed)
    portfolio <- data.frame(Model = names(total), Policies = nrow(d), Exposure = sum(e),
        ExpectedLossEUR = unname(expected), EarnedEUR = unname(total),
        AnnualEUR = unname(total / sum(e)), FixedExpenseEUR = fixed,
        CommissionEUR = unname(total * terms$commission),
        VariableExpenseEUR = unname(total * terms$variable),
        TargetProfitEUR = unname(total * terms$margin),
        ExpectedLRPct = unname(100 * expected / total),
        ObservedLRPct = unname(100 * sum(y) / total),
        ObservedMarginPct = unname(100 * (terms$margin + (expected - sum(y)) / total)))
    moves <- list()
    shocks <- list()
    for (m in names(total)) {
        shocks[[m]] <- data.frame(Basis = "Unscaled", Model = m,
            commercial_stress(total[[m]], sum(e), sum(y), terms))
    }
    for (k in seq_len(nrow(factors))) {
        f <- factors[k, ]
        b <- price[, f$Reference]
        for (basis in c("Unscaled", "Neutral")) {
            mult <- if (basis == "Neutral") f$Multiplier else 1
            a <- price[, f$Challenger] * mult
            if (basis == "Neutral") m2_check_close(sum(e*a), sum(e*b), 1e-10)
            z <- commercial_movement(b, a, e, y, groups, terms$cuts)
            for (g in names(groups)) {
                part <- z[z$Factor == g, ]
                stopifnot(sum(part$Policies) == nrow(d))
                m2_check_close(c(sum(part$ReferenceEUR), sum(part$ChallengerEUR),
                                 sum(part$RecordedLossEUR)), c(sum(b*e), sum(a*e), sum(y)))
            }
            moves[[length(moves)+1L]] <- data.frame(Reference = f$Reference,
                Challenger = f$Challenger, Basis = basis, z)
        }
    }
    # Neutral portfolios share their reference's earned premium and aggregate stress.
    list(portfolio = portfolio, factors = factors, movements = do.call(rbind, moves),
         stress = do.call(rbind, shocks))
}

commercial_export <- function(review, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    paths <- file.path(folder, paste0("commercial_validation_", names(review), ".csv"))
    for (k in seq_along(review)) {
        x <- review[[k]]
        stopifnot(is.data.frame(x), nrow(x) > 0L, !anyNA(x), !"IDpol" %in% names(x))
        utils::write.csv(x, paths[k], row.names = FALSE)
        back <- utils::read.csv(paths[k], check.names = FALSE)
        stopifnot(identical(names(back), names(x)), identical(dim(back), dim(x)),
                  isTRUE(all.equal(back, x, tolerance = 1e-9, check.attributes = FALSE)))
    }
    paths
}
