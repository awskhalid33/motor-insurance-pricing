# Assess the two fitted M1 components on the eligible training observations.
# These are in-sample diagnostics. No observations are removed or adjusted.

m1_component_checks <- function(fit, expected_y, component) {
    mu <- as.numeric(fitted(fit))
    n <- length(mu)
    df <- fit$df.residual
    k <- fit$rank
    stopifnot(
        fit$converged, k == length(coef(fit)), all(is.finite(coef(fit))),
        fit$family$link == "log", df == n - k, df > 0L,
        length(expected_y) == n, all(is.finite(mu)), all(mu > 0),
        all(fit$prior.weights == 1)
    )

    # Recover the response from the final working residual when y was omitted.
    y <- if (is.null(fit$y)) mu * (1 + as.numeric(fit$residuals)) else as.numeric(fit$y)
    same <- function(x, z) isTRUE(all.equal(as.numeric(x), as.numeric(z),
                                            tolerance = 1e-8))
    if (!same(y, expected_y)) {
        if (component == "Frequency" || !same(sort(y), sort(expected_y))) {
            stop("The fitted response does not match the training data for ", component)
        }
    }

    pearson <- (y - mu) / sqrt(fit$family$variance(mu))
    dev <- as.numeric(residuals(fit, type = "deviance"))
    stopifnot(same(sum(dev^2), fit$deviance), all(is.finite(pearson)))
    phi <- sum(pearson^2) / df
    stopifnot(is.finite(phi), phi > 0)
    if (is.null(fit$qr)) stop("The fitted model does not contain its QR decomposition.")
    h <- as.numeric(stats::hatvalues(fit))
    stopifnot(length(h) == n, all(is.finite(h)), all(h >= 0), all(h < 1),
              same(sum(h), k))

    # Scale both components by their estimated Pearson dispersions.
    # The influence measure is the one-step GLM Cook approximation.
    standard <- pearson / sqrt(phi * (1 - h))
    cook <- standard^2 * h / (k * (1 - h))
    largest <- max(1L, ceiling(n / 1000))
    concentration <- sum(sort(pearson^2, decreasing = TRUE)[seq_len(largest)]) /
        sum(pearson^2)
    overview <- data.frame(
        Component = component, Rows = n, Parameters = k,
        PearsonDispersion = phi, DeviancePerDF = sum(dev^2) / df,
        TopPointOnePctShare = 100 * concentration,
        MaxLeverage = max(h), MaxScaledCook = max(cook)
    )
    distribution <- data.frame(
        Component = component,
        Residual = c("Pearson", "Scaled Pearson", "Deviance"),
        t(vapply(list(pearson, standard, dev), function(x) {
            setNames(as.numeric(quantile(x, c(0, .01, .5, .99, 1))),
                     c("Minimum", "P01", "Median", "P99", "Maximum"))
        }, numeric(5)))
    )

    # Form bands using fitted annual frequency or fitted capped severity.
    # Identical fitted values remain in the same band.
    scale <- if (component == "Frequency") exp(fit$offset) else rep(1, n)
    rate <- mu / scale
    cuts <- unique(as.numeric(quantile(rate, seq(0, 1, by = 0.1))))
    band <- if (length(cuts) == 1L) rep(1L, n) else
        cut(rate, cuts, include.lowest = TRUE, labels = FALSE)
    experience <- do.call(rbind, lapply(sort(unique(band)), function(b) {
        i <- band == b
        data.frame(
            Band = b, Rows = sum(i), ObservedRate = sum(y[i]) / sum(scale[i]),
            FittedRate = sum(mu[i]) / sum(scale[i]), AE = sum(y[i]) / sum(mu[i]),
            MeanPearsonSquared = mean(pearson[i]^2)
        )
    }))
    stopifnot(sum(experience$Rows) == n)
    list(overview = overview, distribution = distribution, experience = experience,
         pearson = pearson, mu = mu)
}

diagnose_m1_glms <- function(training, tariff, config, groups) {
    p <- training$eligible
    claims <- training$severity
    stopifnot("Partition" %in% names(p), "Partition" %in% names(claims),
              all(p$Partition == "train"), all(claims$Partition == "train"),
              !anyDuplicated(p$IDpol), all(is.finite(p$Exposure)), all(p$Exposure > 0),
              all(is.finite(claims$ClaimAmount)), all(claims$ClaimAmount > 0))
    ids <- match(claims$IDpol, p$IDpol)
    stopifnot(!anyNA(ids), all(claims$Fold == p$Fold[ids]),
              all(tabulate(ids, nbins = nrow(p)) == p$ModelCount))

    models <- Filter(function(x) inherits(x, "glm"), tariff)
    find_model <- function(family) {
        matches <- Filter(function(x) x$family$family == family, models)
        if (length(matches) != 1L) stop("Could not identify a unique ", family, " GLM.")
        matches[[1]]
    }
    frequency <- find_model("poisson")
    severity <- find_model("Gamma")
    stopifnot(isTRUE(all.equal(as.numeric(frequency$offset), log(as.numeric(p$Exposure)),
                               tolerance = 1e-8)),
              is.null(severity$offset) || all(severity$offset == 0))
    cap <- as.numeric(quantile(claims$ClaimAmount, config$large_losses$primary_quantile,
                               type = 7))
    f <- m1_component_checks(frequency, p$ModelCount, "Frequency")
    s <- m1_component_checks(severity, pmin(claims$ClaimAmount, cap), "Severity")

    # Separate the contribution of short exposures to the Pearson statistic.
    # The cut points are descriptive and do not change the model specification.
    periods <- cut(p$Exposure, breaks = c(0, 1 / 12, .25, .5, 1, Inf),
                   labels = c("Up to 1 month", "1-3 months", "3-6 months",
                              "6-12 months", "Over 1 year"))
    exposure_table <- do.call(rbind, lapply(levels(droplevels(periods)), function(g) {
        i <- periods == g
        data.frame(
            Period = g, Policies = sum(i), Exposure = sum(p$Exposure[i]),
            Claims = sum(p$ModelCount[i]), Expected = sum(f$mu[i]),
            AE = sum(p$ModelCount[i]) / sum(f$mu[i]),
            MeanPearsonSquared = mean(f$pearson[i]^2),
            PearsonSharePct = 100 * sum(f$pearson[i]^2) / sum(f$pearson^2)
        )
    }))
    stopifnot(sum(exposure_table$Policies) == nrow(p),
              abs(sum(exposure_table$PearsonSharePct) - 100) < 1e-7)

    # Count claims and distinct claiming policies for every fitted factor level.
    variables <- names(frequency$xlevels)
    if (!length(variables) || !all(variables %in% names(groups))) {
        stop("Check the fitted group names. Model has ", paste(variables, collapse = ", "),
             ". Training groups have ", paste(names(groups), collapse = ", "))
    }
    support <- do.call(rbind, lapply(variables, function(v) {
        z <- as.character(groups[[v]])
        stopifnot(length(z) == nrow(p), !anyNA(z),
                  setequal(unique(z), frequency$xlevels[[v]]))
        do.call(rbind, lapply(frequency$xlevels[[v]], function(level) {
            i <- z == level
            data.frame(Factor = v, Level = level, Policies = sum(i),
                       Exposure = sum(p$Exposure[i]), Claims = sum(p$ModelCount[i]),
                       ClaimingPolicies = sum(p$ModelCount[i] > 0))
        }))
    }))
    stopifnot(all(tapply(support$Claims, support$Factor, sum) == nrow(claims)),
              all(tapply(support$Policies, support$Factor, sum) == nrow(p)))
    support <- support[order(support$Claims, support$Exposure), ]
    list(components = rbind(f$overview, s$overview),
         residuals = rbind(f$distribution, s$distribution),
         exposure = exposure_table, frequency_bands = f$experience,
         severity_bands = s$experience, level_support = support)
}
