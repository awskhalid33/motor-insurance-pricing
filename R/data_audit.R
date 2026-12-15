# Check whether policy identifiers are valid
valid_policy_id <- function(x) {

    is.finite(x) & x > 0 & x == floor(x)
}

# Examine the original frequency and severity datasets
audit_motor_data <- function(frequency, severity) {

    freq_id <- frequency$IDpol
    sev_id <- severity$IDpol

    valid_freq_id <- valid_policy_id(freq_id)
    valid_sev_id <- valid_policy_id(sev_id)

    # Examine policy identifiers
    identifier_summary <- data.frame(
        metric = c(
            "Frequency records",
            "Unique valid frequency identifiers",
            "Repeated valid frequency identifiers",
            "Invalid frequency identifiers",
            "Duplicate frequency rows",
            "Severity records",
            "Unique valid severity identifiers",
            "Repeated valid severity identifiers",
            "Invalid severity identifiers"
        ),
        value = c(
            nrow(frequency),
            length(unique(freq_id[valid_freq_id])),
            sum(duplicated(freq_id[valid_freq_id])),
            sum(!valid_freq_id),
            sum(duplicated(frequency)),
            nrow(severity),
            length(unique(sev_id[valid_sev_id])),
            sum(duplicated(sev_id[valid_sev_id])),
            sum(!valid_sev_id)
        )
    )

    # Count missing observations for each variable
    missing_frequency <- data.frame(
        variable = names(frequency),
        missing = colSums(is.na(frequency)),
        row.names = NULL
    )

    missing_severity <- data.frame(
        variable = names(severity),
        missing = colSums(is.na(severity)),
        row.names = NULL
    )

    exposure <- frequency$Exposure
    claims <- frequency$ClaimNb
    amounts <- severity$ClaimAmount

    # Examine unusual exposure and claim values
    quality_summary <- data.frame(
        metric = c(
            "Missing or non-finite exposures",
            "Non-positive exposures",
            "Exposures greater than one year",
            "Missing or non-finite claim counts",
            "Negative claim counts",
            "Non-integer claim counts",
            "Claim counts greater than four",
            "Missing or non-finite claim amounts",
            "Zero claim amounts",
            "Negative claim amounts"
        ),
        value = c(
            sum(!is.finite(exposure)),
            sum(is.finite(exposure) & exposure <= 0),
            sum(is.finite(exposure) & exposure > 1),
            sum(!is.finite(claims)),
            sum(is.finite(claims) & claims < 0),
            sum(is.finite(claims) &
                claims != floor(claims)),
            sum(is.finite(claims) & claims > 4),
            sum(!is.finite(amounts)),
            sum(is.finite(amounts) & amounts == 0),
            sum(is.finite(amounts) & amounts < 0)
        )
    )

    # Record the totals before any data cleaning
    raw_totals <- data.frame(
        metric = c(
            "Total finite exposure",
            "Total finite reported claim counts",
            "Number of severity records",
            "Total finite recorded claim amounts"
        ),
        value = c(
            sum(exposure[is.finite(exposure)]),
            sum(claims[is.finite(claims)]),
            nrow(severity),
            sum(amounts[is.finite(amounts)])
        )
    )

    # Identify severity records without a valid policy match
    unmatched_severity <- valid_sev_id &
        !(sev_id %in% freq_id[valid_freq_id])

    # Identify positive reported counts without severity records
    unmatched_frequency <- valid_freq_id &
        is.finite(claims) &
        claims > 0 &
        !(freq_id %in% sev_id[valid_sev_id])

    # Identify zero reported counts with severity records
    unexpected_severity <- valid_freq_id &
        is.finite(claims) &
        claims == 0 &
        freq_id %in% sev_id[valid_sev_id]

    matching_summary <- data.frame(
        metric = c(
            "Unmatched severity records",
            "Unique unmatched severity identifiers",
            "Positive-count frequency records without severity",
            "Zero-count frequency records with severity"
        ),
        value = c(
            sum(unmatched_severity),
            length(unique(sev_id[unmatched_severity])),
            sum(unmatched_frequency),
            sum(unexpected_severity)
        )
    )

    # Return the results without modifying either dataset
    list(
        identifiers = identifier_summary,
        missing_frequency = missing_frequency,
        missing_severity = missing_severity,
        quality = quality_summary,
        totals = raw_totals,
        matching = matching_summary
    )
}
