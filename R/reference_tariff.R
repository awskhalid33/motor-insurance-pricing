# Establish the predefined rating groups
reference_rating_data <- function(policies) {

    required <- c(
        "DrivAge",
        "VehPower",
        "Exposure"
    )

    stopifnot(
        all(required %in% names(policies)),
        nrow(policies) > 0,
        all(is.finite(policies$DrivAge)),
        all(is.finite(policies$VehPower)),
        all(is.finite(policies$Exposure)),
        all(policies$DrivAge > 0),
        all(policies$VehPower > 0),
        all(policies$Exposure > 0)
    )

    data.frame(
        DriverAgeBand = cut(
            policies$DrivAge,
            breaks = c(-Inf, 25, 35, 50, 65, Inf),
            labels = c(
                "Under 25",
                "25-34",
                "35-49",
                "50-64",
                "65 and above"
            ),
            right = FALSE
        ),

        VehiclePowerBand = cut(
            policies$VehPower,
            breaks = c(-Inf, 6, 8, 10, Inf),
            labels = c(
                "Up to 5",
                "6-7",
                "8-9",
                "10 and above"
            ),
            right = FALSE
        ),

        Exposure = policies$Exposure
    )
}


# Fit the constructed reference tariff
fit_reference_tariff <- function(
    policies,
    severity,
    threshold
) {

    stopifnot(
        all(c("IDpol", "ModelCount") %in% names(policies)),
        all(c("IDpol", "ClaimAmount") %in% names(severity)),
        !anyNA(policies$IDpol),
        !anyDuplicated(policies$IDpol),
        all(is.finite(policies$ModelCount)),
        all(policies$ModelCount >= 0),
        all(policies$ModelCount == floor(policies$ModelCount)),
        nrow(severity) > 0,
        all(is.finite(severity$ClaimAmount)),
        all(severity$ClaimAmount > 0),
        is.numeric(threshold),
        length(threshold) == 1L,
        !is.na(threshold),
        threshold > 0
    )

    # Verify the correspondence between counts and amounts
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

    rating_data <- reference_rating_data(policies)

    rating_data$ModelCount <- policies$ModelCount

    # Fit the Poisson frequency model
    frequency_model <- glm(
        ModelCount ~ DriverAgeBand +
            VehiclePowerBand +
            offset(log(Exposure)),
        family = poisson(link = "log"),
        data = rating_data
    )

    stopifnot(
        frequency_model$converged,
        all(is.finite(coef(frequency_model)))
    )

    frequency <- predict(
        frequency_model,
        type = "response"
    ) / rating_data$Exposure

    # Estimate constant capped mean severity
    capped_amounts <- pmin(
        severity$ClaimAmount,
        threshold
    )

    mean_severity <- mean(capped_amounts)

    excess_loss <- sum(
        severity$ClaimAmount - capped_amounts
    )

    # Estimate the alternative large-loss allocations
    loading <- fit_excess_loading(
        frequency,
        rating_data$Exposure,
        excess_loss
    )

    list(
        frequency_model = frequency_model,
        mean_severity = mean_severity,
        threshold = threshold,
        loading = loading
    )
}


# Calculate predictions without using observed claim outcomes
predict_reference_tariff <- function(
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

    rating_data <- reference_rating_data(policies)

    expected_claims <- predict(
        model$frequency_model,
        newdata = rating_data,
        type = "response"
    )

    annual_frequency <-
        expected_claims / rating_data$Exposure

    mean_severity <- rep(
        model$mean_severity,
        nrow(rating_data)
    )

    risk_cost <- combine_annual_loss_cost(
        annual_frequency,
        mean_severity,
        model$loading,
        method
    )

    data.frame(
        IDpol = policies$IDpol,
        Exposure = rating_data$Exposure,
        ExpectedClaims = expected_claims,
        AnnualFrequency = annual_frequency,
        MeanSeverity = mean_severity,
        AnnualRiskCost = risk_cost,
        ExpectedLoss = risk_cost * rating_data$Exposure
    )
}
