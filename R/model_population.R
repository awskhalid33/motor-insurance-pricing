# Select a policy partition and its corresponding claim records
select_model_partition <- function(
    reconciliation,
    assignments,
    partition
) {

    if (length(partition) != 1L ||
        !(partition %in% c("train", "validation", "test"))) {
        stop("Invalid model partition.", call. = FALSE)
    }

    policies <- reconciliation$policies

    # Check the partition and fold assignments
    if (anyNA(assignments$Partition) ||
        !all(assignments$Partition %in%
             c("train", "validation", "test"))) {
        stop("Invalid partition assignments.", call. = FALSE)
    }

    training <- assignments$Partition == "train"

    training_folds <- assignments$Fold[training]

    if (anyNA(training_folds) ||
        any(!is.finite(training_folds)) ||
        any(training_folds < 1) ||
        any(training_folds != floor(training_folds)) ||
        any(!is.na(assignments$Fold[!training]))) {
        stop("Invalid cross-validation assignments.", call. = FALSE)
    }

    # Verify that every original policy has one assignment
    if (anyDuplicated(assignments$IDpol) > 0L ||
        nrow(assignments) != nrow(policies) ||
        !setequal(assignments$IDpol, policies$IDpol)) {
        stop("Policy assignments are inconsistent.",
             call. = FALSE)
    }

    index <- match(
        policies$IDpol,
        assignments$IDpol
    )

    selected <- which(
        assignments$Partition[index] == partition
    )

    # Retain the original policies in the selected partition
    population <- policies[selected, , drop = FALSE]

    population$Partition <-
        assignments$Partition[index[selected]]

    population$Fold <-
        assignments$Fold[index[selected]]

    # Separate eligible and unresolved observations
    eligible <- population[
        population$ModelEligible,
        ,
        drop = FALSE
    ]

    quarantined <- population[
        !population$ModelEligible,
        ,
        drop = FALSE
    ]

    # Retain the claim-level severity observations
    severity <- reconciliation$eligible_severity

    severity <- severity[
        severity$IDpol %in% eligible$IDpol,
        ,
        drop = FALSE
    ]

    claim_index <- match(
        severity$IDpol,
        eligible$IDpol
    )

    # Assign each claim to its corresponding policy fold
    severity$Partition <-
        eligible$Partition[claim_index]

    severity$Fold <-
        eligible$Fold[claim_index]

    # Verify the consistency of the selected population
    stopifnot(
        !anyNA(claim_index),

        nrow(population) ==
            nrow(eligible) + nrow(quarantined),

        all(population$Partition == partition),

        all(severity$Partition == partition),

        sum(eligible$ModelCount) == nrow(severity),

        isTRUE(all.equal(
            sum(eligible$ModelLoss),
            sum(severity$ClaimAmount)
        ))
    )

    if (partition == "train") {

        stopifnot(
            !anyNA(population$Fold),
            !anyNA(severity$Fold)
        )

    } else {

        stopifnot(
            all(is.na(population$Fold)),
            all(is.na(severity$Fold))
        )
    }

    list(
        policies = population,
        eligible = eligible,
        quarantined = quarantined,
        severity = severity
    )
}
