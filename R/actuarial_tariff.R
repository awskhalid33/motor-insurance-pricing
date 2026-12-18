# Establish factor levels using the fitting population
fit_grouped_rating_scheme <- function(
    policies,
    geography = c("area", "density")
) {

    geography <- match.arg(geography)

    groups <- initial_rating_groups(policies)

    # Investigate alternative measures of geographical risk
    if (geography == "area") {

        groups$Density <- NULL

    } else {

        groups$Area <- NULL
    }

    scheme <- lapply(groups, function(group) {

        values <- as.character(group)

        stopifnot(!anyNA(values))

        exposure <- tapply(
            policies$Exposure,
            values,
            sum
        )

        # Use the group with the greatest exposure as reference
        reference <- names(exposure)[
            which.max(exposure)
        ]

        c(
            reference,
            setdiff(
                sort(names(exposure)),
                reference
            )
        )
    })

    scheme
}


# Apply the factor levels established during fitting
apply_grouped_rating_scheme <- function(
    policies,
    scheme
) {

    groups <- initial_rating_groups(policies)

    results <- lapply(names(scheme), function(name) {

        values <- as.character(groups[[name]])

        stopifnot(!anyNA(values))

        if (!all(values %in% scheme[[name]])) {

            stop(
                "Unobserved factor level in ",
                name,
                call. = FALSE
            )
        }

        factor(
            values,
            levels = scheme[[name]]
        )
    })

    names(results) <- names(scheme)

    results <- as.data.frame(results)

    results$Exposure <- policies$Exposure

    results
}


# Fit the grouped Poisson and Gamma models
fit_actuarial_tariff <- function(
    policies,
    severity,
    threshold,
    geography = c("area", "density"),
    transformation = c("grouped", "spline")
) {

    geography <- match.arg(geography)

    transformation <- match.arg(transformation)

    stopifnot(
        nrow(policies) > 0,
        nrow(severity) > 0,
        !anyNA(policies$IDpol),
        !anyDuplicated(policies$IDpol),
        all(is.finite(policies$ModelCount)),
        all(policies$ModelCount >= 0),
        all(policies$ModelCount ==
            floor(policies$ModelCount)),
        all(is.finite(severity$ClaimAmount)),
        all(severity$ClaimAmount > 0),
        is.numeric(threshold),
        length(threshold) == 1L,
        !is.na(threshold),
        threshold > 0
    )

    # Verify the correspondence between policies and claims
    claim_index <- match(
        severity$IDpol,
        policies$IDpol
    )

    stopifnot(
        !anyNA(claim_index),
        all(
            tabulate(
                claim_index,
                nbins = nrow(policies)
            ) == policies$ModelCount
        )
    )

    scheme <- fit_grouped_rating_scheme(
        policies,
        geography
    )

    spline_specification <- list()

    if (transformation == "spline") {

        spline_specification <- fit_actuarial_splines(
            policies,
            geography
        )

        replaced <- c(
            "DriverAge",
            "VehicleAge",
            "BonusMalus"
        )

        if (geography == "density") {

            replaced <- c(replaced, "Density")
        }

        scheme[replaced] <- NULL
    }

    rating <- apply_grouped_rating_scheme(
        policies,
        scheme
    )

    rating <- append_actuarial_splines(
        rating,
        policies,
        spline_specification
    )

    variables <- setdiff(
        names(rating),
        "Exposure"
    )

    frequency_data <- rating

    frequency_data$ModelCount <- policies$ModelCount

    frequency_formula <- reformulate(
        c(
            variables,
            "offset(log(Exposure))"
        ),
        response = "ModelCount"
    )

    # Fit the frequency component
    frequency_model <- glm(
        frequency_formula,
        family = poisson(link = "log"),
        data = frequency_data,
        model = FALSE
    )

    # Retain the policy characteristics for each recorded claim
    severity_data <- rating[
        claim_index,
        variables,
        drop = FALSE
    ]

    severity_data$CappedClaimAmount <- pmin(
        severity$ClaimAmount,
        threshold
    )

    # Verify that each fitted group has severity experience
    for (name in names(scheme)) {

        stopifnot(
            all(
                scheme[[name]] %in%
                    as.character(severity_data[[name]])
            )
        )
    }

    severity_formula <- reformulate(
        variables,
        response = "CappedClaimAmount"
    )

    # Fit the severity component
    severity_model <- glm(
        method = fit_m1_gamma,
        severity_formula,
        family = Gamma(link = "log"),
        data = severity_data,
        control = glm.control(maxit = 100),
        model = FALSE
    )

    if (isTRUE(severity_model$severity_retry)) {
        message(
            "M1 severity retry succeeded. Threshold = ", threshold,
            ", fitting folds = ",
            paste(sort(unique(policies$Fold)), collapse = ", ")
        )
    }

    # Reject non-convergence and redundant parameters
    stopifnot(
        frequency_model$converged,
        severity_model$converged,
        all(is.finite(coef(frequency_model))),
        all(is.finite(coef(severity_model))),
        frequency_model$rank ==
            length(coef(frequency_model)),
        severity_model$rank ==
            length(coef(severity_model))
    )

    annual_frequency <-
        fitted(frequency_model) / policies$Exposure

    excess_loss <- sum(
        severity$ClaimAmount -
            severity_data$CappedClaimAmount
    )

    loading <- fit_excess_loading(
        annual_frequency,
        policies$Exposure,
        excess_loss
    )

    list(
        frequency_model = frequency_model,
        severity_model = severity_model,
        scheme = scheme,
        spline_specification = spline_specification,
        transformation = transformation,
        geography = geography,
        threshold = threshold,
        loading = loading
    )
}


# Calculate the predicted annual risk costs
predict_actuarial_tariff <- function(
    model,
    policies,
    method = c("constant", "frequency_linked")
) {

    method <- match.arg(method)

    stopifnot(
        "IDpol" %in% names(policies),
        !anyNA(policies$IDpol),
        !anyDuplicated(policies$IDpol)
    )

    rating <- apply_grouped_rating_scheme(
        policies,
        model$scheme
    )

    rating <- append_actuarial_splines(
        rating,
        policies,
        model$spline_specification
    )

    expected_claims <- predict(
        model$frequency_model,
        newdata = rating,
        type = "response"
    )

    annual_frequency <-
        expected_claims / rating$Exposure

    mean_severity <- predict(
        model$severity_model,
        newdata = rating,
        type = "response"
    )

    risk_cost <- combine_annual_loss_cost(
        annual_frequency,
        mean_severity,
        model$loading,
        method
    )

    data.frame(
        IDpol = policies$IDpol,
        Exposure = rating$Exposure,
        ExpectedClaims = expected_claims,
        AnnualFrequency = annual_frequency,
        MeanSeverity = mean_severity,
        AnnualRiskCost = risk_cost,
        ExpectedLoss = risk_cost * rating$Exposure
    )
}

# Fit the log-link Gamma model using the original controls.
fit_m1_gamma <- function(
    x, y, family, control, start = NULL, weights = NULL,
    offset = NULL, etastart = NULL, mustart = NULL, ...
) {
    if (family$family != "Gamma" || family$link != "log" ||
        any(!is.finite(y)) || any(y <= 0) ||
        any(weights != 1) || any(offset != 0) ||
        !is.null(etastart) || !is.null(mustart) || !all(x[, 1] == 1)) {
        stop("Expected positive severity, unit weights, an intercept and no offset.")
    }

    fit <- withCallingHandlers(
        stats::glm.fit(
            x, y, family = family, control = control,
            start = start, weights = weights, offset = offset, ...
        ),
        warning = function(w) {
            if (identical(conditionMessage(w), "glm.fit: algorithm did not converge")) {
                invokeRestart("muffleWarning")
            }
        }
    )
    fit$initial_iterations <- fit$iter
    fit$severity_retry <- FALSE
    if (isTRUE(fit$converged)) return(fit)

    message("Initial Gamma fit failed to converge after ", fit$iter,
            " iterations. Recalculating starting values.")

    # The auxiliary Poisson mean is y * exp(-X beta) with response 1.
    # Its score equals the Gamma log-link score up to dispersion.
    # Only the coefficients are used to initialise the Gamma fit.
    initial <- numeric(ncol(x))
    initial[1] <- log(mean(y))
    auxiliary <- stats::glm.fit(
        x = -x, y = rep(1, length(y)), offset = log(y),
        family = stats::poisson(link = "log"), start = initial,
        control = stats::glm.control(epsilon = 1e-12, maxit = 100L),
        singular.ok = FALSE
    )
    if (!isTRUE(auxiliary$converged) || any(!is.finite(coef(auxiliary)))) {
        stop("Unable to obtain starting values for the Gamma fit.")
    }

    retry <- stats::glm.fit(
        x, y, family = family, control = control,
        start = unname(coef(auxiliary)), weights = weights, offset = offset, ...
    )
    mu <- retry$fitted.values
    if (!isTRUE(retry$converged) || retry$rank != ncol(x) ||
        any(!is.finite(coef(retry))) || any(!is.finite(mu)) || any(mu <= 0)) {
        stop("Gamma severity retry failed convergence or parameter checks.")
    }

    score <- drop(crossprod(x, y / mu - 1))
    error <- max(abs(score) / pmax(1, colSums(abs(x))))
    if (!is.finite(error) || error > 1e-5) {
        stop("Gamma severity retry failed the scaled score check.")
    }
    retry$initial_iterations <- fit$iter
    retry$severity_retry <- TRUE
    retry$scaled_score_error <- error
    message("Gamma retry converged. Maximum scaled score = ", signif(error, 4))
    retry
}
