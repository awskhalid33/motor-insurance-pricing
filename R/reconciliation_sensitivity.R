# Calculate the actuarial quantities for a specified population
calculate_portfolio_metrics <- function(
    scenario,
    policies,
    exposure,
    counts,
    losses
) {

    stopifnot(
        length(exposure) == policies,
        length(counts) == policies,
        length(losses) == policies,
        all(is.finite(exposure)),
        all(is.finite(counts)),
        all(is.finite(losses)),
        all(exposure > 0),
        all(counts >= 0),
        all(losses >= 0),
        sum(exposure) > 0
    )

    total_exposure <- sum(exposure)
    total_claims <- sum(counts)
    total_losses <- sum(losses)

    frequency <- total_claims / total_exposure

    severity <- if (total_claims > 0) {
        total_losses / total_claims
    } else {
        NA_real_
    }

    loss_cost <- total_losses / total_exposure

    # Verify the frequency-severity relationship
    if (total_claims > 0) {
        stopifnot(
            isTRUE(all.equal(
                frequency * severity,
                loss_cost
            ))
        )
    }

    data.frame(
        Scenario = scenario,
        Policies = policies,
        Exposure = total_exposure,
        RecordedClaims = total_claims,
        RecordedLoss = total_losses,
        Frequency = frequency,
        Severity = severity,
        AnnualLossCost = loss_cost
    )
}


# Investigate alternative reconciliation assumptions
analyse_reconciliation_sensitivity <- function(reconciliation) {

    policies <- reconciliation$policies
    eligible <- reconciliation$eligible

    # Scenario A: Primary reconciled portfolio
    scenario_a <- calculate_portfolio_metrics(
        scenario = "A: Primary reconciliation",
        policies = nrow(eligible),
        exposure = eligible$Exposure,
        counts = eligible$ModelCount,
        losses = eligible$ModelLoss
    )

    # Scenario B: All-policy recorded-loss alternative
    scenario_b <- calculate_portfolio_metrics(
        scenario = "B: All-policy recorded losses",
        policies = nrow(policies),
        exposure = policies$Exposure,
        counts = policies$RecordedCount,
        losses = policies$RecordedAmount
    )

    # Scenario C: Retain only policies with equal counts
    strict <- policies[
        policies$ClaimNb == policies$RecordedCount,
        ,
        drop = FALSE
    ]

    scenario_c <- calculate_portfolio_metrics(
        scenario = "C: Strict reconciliation",
        policies = nrow(strict),
        exposure = strict$Exposure,
        counts = strict$RecordedCount,
        losses = strict$RecordedAmount
    )

    # Scenario E: Cap eligible exposures at one year
    scenario_e <- calculate_portfolio_metrics(
        scenario = "E: Exposure capped at one year",
        policies = nrow(eligible),
        exposure = pmin(eligible$Exposure, 1),
        counts = eligible$ModelCount,
        losses = eligible$ModelLoss
    )

    portfolio <- rbind(
        scenario_a,
        scenario_b,
        scenario_c,
        scenario_e
    )

    # Compare each scenario with the primary reconciliation
    portfolio$AbsoluteLossCostChange <-
        portfolio$AnnualLossCost -
        scenario_a$AnnualLossCost

    portfolio$RelativeLossCostChange <-
        portfolio$AnnualLossCost /
        scenario_a$AnnualLossCost - 1

    # Scenario D: Hypothetical additional losses
    # Positive differences do not establish missing paid claims
    unresolved_counts <- sum(
        pmax(
            policies$ClaimNb - policies$RecordedCount,
            0
        )
    )

    assumptions <- expand.grid(
        AssumedProportion = c(0.5, 1),
        AssumedMeanAmount = c(500, 1000, 2500)
    )

    # Include the all-policy recorded-loss benchmark
    assumptions <- rbind(
        data.frame(
            AssumedProportion = 0,
            AssumedMeanAmount = 0
        ),
        assumptions
    )

    assumptions$UnresolvedReportedCounts <-
        unresolved_counts

    assumptions$ObservedRecordedLoss <-
        sum(policies$RecordedAmount)

    assumptions$HypotheticalAdditionalLoss <-
        unresolved_counts *
        assumptions$AssumedProportion *
        assumptions$AssumedMeanAmount

    assumptions$HypotheticalTotalLoss <-
        assumptions$ObservedRecordedLoss +
        assumptions$HypotheticalAdditionalLoss

    assumptions$Exposure <- sum(policies$Exposure)

    assumptions$HypotheticalAnnualLossCost <-
        assumptions$HypotheticalTotalLoss /
        assumptions$Exposure

    assumptions$RelativeChangeFromRecordedLossCost <-
        assumptions$HypotheticalAnnualLossCost /
        scenario_b$AnnualLossCost - 1

    list(
        portfolio = portfolio,
        missing_losses = assumptions
    )
}
