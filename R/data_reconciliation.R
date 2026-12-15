# Check the original datasets before reconciliation
validate_reconciliation_inputs <- function(frequency, severity) {

    required_frequency <- c(
        "IDpol", "ClaimNb", "Exposure"
    )

    required_severity <- c(
        "IDpol", "ClaimAmount"
    )

    if (!all(required_frequency %in% names(frequency)) ||
        !all(required_severity %in% names(severity))) {
        stop("Required reconciliation variables are missing.",
             call. = FALSE)
    }

    if (!all(vapply(
        frequency[required_frequency],
        is.numeric,
        logical(1)
    )) ||
        !all(vapply(
            severity[required_severity],
            is.numeric,
            logical(1)
        ))) {
        stop("Invalid reconciliation variable types.",
             call. = FALSE)
    }

    if (!all(valid_policy_id(frequency$IDpol)) ||
        !all(valid_policy_id(severity$IDpol))) {
        stop("Invalid policy identifiers.", call. = FALSE)
    }

    if (anyDuplicated(frequency$IDpol) > 0L) {
        stop("Duplicate frequency identifiers.",
             call. = FALSE)
    }

    if (any(!is.finite(frequency$Exposure)) ||
        any(frequency$Exposure <= 0)) {
        stop("Invalid policy exposures.", call. = FALSE)
    }

    if (any(!is.finite(frequency$ClaimNb)) ||
        any(frequency$ClaimNb < 0) ||
        any(frequency$ClaimNb != floor(frequency$ClaimNb))) {
        stop("Invalid reported claim counts.",
             call. = FALSE)
    }

    if (any(!is.finite(severity$ClaimAmount)) ||
        any(severity$ClaimAmount <= 0)) {
        stop("Invalid recorded claim amounts.",
             call. = FALSE)
    }

    invisible(TRUE)
}


# Aggregate the recorded claims by policy identifier
aggregate_claim_records <- function(severity) {

    if (nrow(severity) == 0L) {

        return(data.frame(
            IDpol = numeric(0),
            RecordedCount = integer(0),
            RecordedAmount = numeric(0)
        ))
    }

    aggregate(
        list(
            RecordedCount = rep(1L, nrow(severity)),
            RecordedAmount = severity$ClaimAmount
        ),
        by = list(IDpol = severity$IDpol),
        FUN = sum
    )
}


# Classify policies according to the reported and recorded counts
classify_claim_records <- function(reported, recorded) {

    group <- rep(NA_character_, length(reported))

    group[reported == 0 & recorded == 0] <-
        "Zero reported and recorded counts"

    group[reported > 0 & recorded == 0] <-
        "Positive reported count without severity"

    group[reported > 0 & reported == recorded] <-
        "Equal positive counts"

    group[reported > recorded & recorded > 0] <-
        "Reported count exceeds recorded count"

    group[recorded > reported & reported > 0] <-
        "Recorded count exceeds reported count"

    group[reported == 0 & recorded > 0] <-
        "Zero reported count with severity"

    if (anyNA(group)) {
        stop("Unclassified policy records.", call. = FALSE)
    }

    group
}


# Reconcile the original frequency and severity datasets
reconcile_motor_data <- function(frequency, severity) {

    validate_reconciliation_inputs(frequency, severity)

    recorded <- aggregate_claim_records(severity)

    # Match the aggregated severity data to the original policies
    index <- match(
        frequency$IDpol,
        recorded$IDpol
    )

    matched <- !is.na(index)

    policies <- frequency

    policies$RecordedCount <- integer(nrow(policies))
    policies$RecordedAmount <- numeric(nrow(policies))

    policies$RecordedCount[matched] <-
        recorded$RecordedCount[index[matched]]

    policies$RecordedAmount[matched] <-
        recorded$RecordedAmount[index[matched]]

    # Retain the difference between the two claim counts
    policies$CountDifference <-
        policies$ClaimNb - policies$RecordedCount

    policies$ReconciliationGroup <- classify_claim_records(
        policies$ClaimNb,
        policies$RecordedCount
    )

    # Include confirmed zero-count policies and matched positive counts
    policies$ModelEligible <-
        (policies$ClaimNb == 0 &
         policies$RecordedCount == 0) |
        (policies$ClaimNb > 0 &
         policies$RecordedCount > 0)

    # Retain unknown modelling outcomes as missing values
    policies$ModelCount <- ifelse(
        policies$ModelEligible,
        policies$RecordedCount,
        NA_real_
    )

    policies$ModelLoss <- ifelse(
        policies$ModelEligible,
        policies$RecordedAmount,
        NA_real_
    )

    # Separate eligible and unresolved policies
    eligible <- policies[
        policies$ModelEligible,
        ,
        drop = FALSE
    ]

    quarantined <- policies[
        !policies$ModelEligible,
        ,
        drop = FALSE
    ]

    # Retain the original severity records without matching policies
    unmatched <- severity[
        !(severity$IDpol %in% frequency$IDpol),
        ,
        drop = FALSE
    ]

    # Retain claim-level observations for severity modelling
    eligible_severity <- severity[
        severity$IDpol %in% eligible$IDpol,
        ,
        drop = FALSE
    ]

    quarantined_severity <- severity[
        severity$IDpol %in% quarantined$IDpol,
        ,
        drop = FALSE
    ]

    # Verify that no policy or exposure has been duplicated
    stopifnot(
        nrow(policies) == nrow(frequency),

        identical(policies$IDpol, frequency$IDpol),

        identical(policies$Exposure, frequency$Exposure),

        identical(policies$ClaimNb, frequency$ClaimNb),

        nrow(eligible) + nrow(quarantined) ==
            nrow(frequency),

        !anyDuplicated(policies$IDpol)
    )

    # Verify that all severity observations are accounted for
    stopifnot(
        sum(policies$RecordedCount) +
            nrow(unmatched) == nrow(severity),

        nrow(eligible_severity) +
            nrow(quarantined_severity) +
            nrow(unmatched) == nrow(severity),

        sum(eligible$ModelCount) ==
            nrow(eligible_severity),

        isTRUE(all.equal(
            sum(policies$RecordedAmount) +
                sum(unmatched$ClaimAmount),
            sum(severity$ClaimAmount)
        )),

        isTRUE(all.equal(
            sum(eligible$ModelLoss),
            sum(eligible_severity$ClaimAmount)
        ))
    )

    # Return all components without modifying the original data
    list(
        policies = policies,
        eligible = eligible,
        quarantined = quarantined,
        eligible_severity = eligible_severity,
        quarantined_severity = quarantined_severity,
        unmatched_severity = unmatched
    )
}


# Summarise the reconciled policy data
summarise_reconciliation <- function(reconciliation) {

    policies <- reconciliation$policies
    eligible <- reconciliation$eligible
    quarantined <- reconciliation$quarantined
    unmatched <- reconciliation$unmatched_severity

    # Summarise policies by reconciliation group
    groups <- aggregate(
        list(
            Policies = rep(1L, nrow(policies)),
            Exposure = policies$Exposure,
            ReportedClaims = policies$ClaimNb,
            RecordedClaims = policies$RecordedCount,
            RecordedLoss = policies$RecordedAmount
        ),
        by = list(
            Group = policies$ReconciliationGroup
        ),
        FUN = sum
    )

    # Summarise each component of the original portfolio
    portfolio <- data.frame(

        Component = c(
            "All original policies",
            "Eligible policies",
            "Quarantined policies",
            "Unmatched severity"
        ),

        Policies = c(
            nrow(policies),
            nrow(eligible),
            nrow(quarantined),
            NA_integer_
        ),

        Exposure = c(
            sum(policies$Exposure),
            sum(eligible$Exposure),
            sum(quarantined$Exposure),
            NA_real_
        ),

        ReportedClaims = c(
            sum(policies$ClaimNb),
            sum(eligible$ClaimNb),
            sum(quarantined$ClaimNb),
            NA_real_
        ),

        RecordedClaims = c(
            sum(policies$RecordedCount),
            sum(eligible$RecordedCount),
            sum(quarantined$RecordedCount),
            nrow(unmatched)
        ),

        RecordedLoss = c(
            sum(policies$RecordedAmount),
            sum(eligible$RecordedAmount),
            sum(quarantined$RecordedAmount),
            sum(unmatched$ClaimAmount)
        )
    )

    # Calculate the observed actuarial quantities
    exposure <- sum(eligible$Exposure)
    claims <- sum(eligible$ModelCount)
    losses <- sum(eligible$ModelLoss)

    if (exposure <= 0 || claims <= 0) {
        stop("Insufficient eligible claims or exposure.",
             call. = FALSE)
    }

    frequency <- claims / exposure
    severity <- losses / claims
    loss_cost <- losses / exposure

    # Verify the frequency-severity identity
    stopifnot(
        isTRUE(all.equal(
            frequency * severity,
            loss_cost
        ))
    )

    actuarial_summary <- data.frame(
        Metric = c(
            "Eligible policies",
            "Eligible exposure",
            "Recorded claims",
            "Recorded losses",
            "Annual claim frequency",
            "Mean claim severity",
            "Annual recorded loss cost"
        ),
        Value = c(
            nrow(eligible),
            exposure,
            claims,
            losses,
            frequency,
            severity,
            loss_cost
        )
    )

    list(
        groups = groups,
        portfolio = portfolio,
        actuarial = actuarial_summary
    )
}
