options(scipen = 999, digits = 12)

# Read the original datasets from the pipeline
frequency <- targets::tar_read(frequency)
severity <- targets::tar_read(severity)

# Check that the policy identifiers are unique
stopifnot(
    !anyDuplicated(frequency$IDpol),
    !anyNA(frequency$IDpol),
    !anyNA(severity$IDpol)
)

# Aggregate recorded claim counts and amounts by policy
recorded <- aggregate(
    list(
        RecordedCount = rep(1L, nrow(severity)),
        RecordedAmount = severity$ClaimAmount
    ),
    by = list(IDpol = severity$IDpol),
    FUN = sum
)

# Match the aggregated records to the frequency dataset
index <- match(frequency$IDpol, recorded$IDpol)

recorded_count <- numeric(nrow(frequency))
recorded_amount <- numeric(nrow(frequency))

matched <- !is.na(index)

recorded_count[matched] <-
    recorded$RecordedCount[index[matched]]

recorded_amount[matched] <-
    recorded$RecordedAmount[index[matched]]

reported_count <- frequency$ClaimNb

# Classify policies according to the recorded and reported counts
group <- ifelse(
    reported_count == 0 & recorded_count == 0,
    "Zero reported and recorded counts",
    ifelse(
        reported_count > 0 & recorded_count == 0,
        "Positive reported count without severity",
        ifelse(
            reported_count == recorded_count,
            "Equal positive counts",
            ifelse(
                reported_count > recorded_count,
                "Reported count exceeds recorded count",
                "Recorded count exceeds reported count"
            )
        )
    )
)

# Calculate the exposure, claim counts and amounts for each group
summary_table <- aggregate(
    list(
        Policies = rep(1L, nrow(frequency)),
        Exposure = frequency$Exposure,
        ReportedClaims = reported_count,
        SeverityRecords = recorded_count,
        RecordedAmount = recorded_amount
    ),
    by = list(Group = group),
    FUN = sum
)

cat("\n1. Comparison of reported and recorded claim counts\n\n")

print(summary_table, row.names = FALSE)

# Investigate severity records without matching policy identifiers
unmatched <- !(severity$IDpol %in% frequency$IDpol)

cat("\n2. Unmatched severity records\n\n")

print(
    data.frame(
        Records = sum(unmatched),
        Policies = length(unique(severity$IDpol[unmatched])),
        ClaimAmount = sum(severity$ClaimAmount[unmatched])
    ),
    row.names = FALSE
)

# Check that all policies, exposures and amounts are accounted for
stopifnot(
    sum(summary_table$Policies) == nrow(frequency),

    isTRUE(all.equal(
        sum(summary_table$Exposure),
        sum(frequency$Exposure)
    )),

    sum(summary_table$ReportedClaims) ==
        sum(frequency$ClaimNb),

    sum(summary_table$SeverityRecords) +
        sum(unmatched) == nrow(severity),

    isTRUE(all.equal(
        sum(summary_table$RecordedAmount) +
            sum(severity$ClaimAmount[unmatched]),
        sum(severity$ClaimAmount)
    ))
)

cat("\nAll reconciliation checks passed.\n")

# Investigate the effect of capping exposures at one year
cat("\n3. Exposure investigation\n\n")

print(
    summary(frequency$Exposure)
)

cat(
    "\nOriginal total exposure:",
    sum(frequency$Exposure),
    "\nTotal exposure if capped at one year:",
    sum(pmin(frequency$Exposure, 1)),
    "\nDifference in exposure:",
    sum(pmax(frequency$Exposure - 1, 0)),
    "\n"
)

# Investigate unusually high reported claim counts
cat("\n4. Reported claim count distribution\n\n")

print(table(frequency$ClaimNb))

cat("\nMaximum reported claim count:",
    max(frequency$ClaimNb), "\n")

# Examine the change in counts under an illustrative cap
cat(
    "\nOriginal reported claim count:",
    sum(frequency$ClaimNb),
    "\nReported claim count if capped at four:",
    sum(pmin(frequency$ClaimNb, 4)),
    "\n"
)

cat("\nInvestigation completed without modifying the original data.\n")
