# Establish the initial descriptive rating groups
initial_rating_groups <- function(policies) {

    rating <- reference_rating_data(policies)

    groups <- list(

        DriverAge = rating$DriverAgeBand,

        VehiclePower = rating$VehiclePowerBand,

        VehicleAge = cut(
            policies$VehAge,
            breaks = c(-Inf, 1, 3, 6, 11, Inf),
            labels = c(
                "0",
                "1-2",
                "3-5",
                "6-10",
                "11 and above"
            ),
            right = FALSE
        ),

        BonusMalus = cut(
            policies$BonusMalus,
            breaks = c(-Inf, 60, 80, 100, 101, Inf),
            labels = c(
                "Under 60",
                "60-79",
                "80-99",
                "100",
                "Above 100"
            ),
            right = FALSE
        ),

        Density = cut(
            policies$Density,
            breaks = c(-Inf, 100, 500, 2000, 10000, Inf),
            labels = c(
                "Under 100",
                "100-499",
                "500-1999",
                "2000-9999",
                "10000 and above"
            ),
            right = FALSE
        ),

        Area = policies$Area,

        VehicleBrand = policies$VehBrand,

        VehicleFuel = policies$VehGas,

        Region = policies$Region
    )

    groups
}

# Investigate the training experience by risk characteristic
analyse_training_rating_factors <- function(
    training,
    config,
    large_losses
) {

    policies <- training$eligible
    claims <- training$severity

    # Select the primary large-loss treatment
    primary <- large_losses$full_training[
        large_losses$full_training$Probability ==
            config$large_losses$primary_quantile,
        ,
        drop = FALSE
    ]

    stopifnot(nrow(primary) == 1L)

    threshold <- primary$Threshold

    # Aggregate capped claim amounts without duplicating exposure
    claim_index <- match(
        claims$IDpol,
        policies$IDpol
    )

    stopifnot(!anyNA(claim_index))

    capped_amounts <- rowsum(
        pmin(claims$ClaimAmount, threshold),
        group = claim_index,
        reorder = FALSE
    )

    policies$CappedLoss <- 0

    policies$CappedLoss[
        as.integer(rownames(capped_amounts))
    ] <- capped_amounts[, 1]

    stopifnot(
        isTRUE(all.equal(
            sum(policies$CappedLoss),
            primary$CappedLoss
        )),
        sum(policies$ModelCount) == nrow(claims),
        all(policies$CappedLoss <= policies$ModelLoss + 0.000001),
        all(policies$Exposure > 0)
    )

    # Establish descriptive risk groups
    groups <- initial_rating_groups(policies)

    # Calculate the actuarial quantities within each group
    summarise_factor <- function(group, name) {

        stopifnot(
            length(group) == nrow(policies),
            !anyNA(group)
        )

        indices <- split(
            seq_len(nrow(policies)),
            group,
            drop = TRUE
        )

        results <- lapply(names(indices), function(level) {

            index <- indices[[level]]

            exposure <- sum(policies$Exposure[index])

            counts <- sum(policies$ModelCount[index])

            loss <- sum(policies$ModelLoss[index])

            capped <- sum(policies$CappedLoss[index])

            data.frame(
                Factor = name,
                Level = level,
                Policies = length(index),
                Exposure = exposure,
                Claims = counts,
                RecordedLoss = loss,
                CappedLoss = capped,
                AnnualFrequency = counts / exposure,
                MeanSeverity = if (counts > 0) {
                    loss / counts
                } else {
                    NA_real_
                },
                AnnualLossCost = loss / exposure,
                CappedAnnualLossCost = capped / exposure,
                ExcessLossProportion = if (loss > 0) {
                    (loss - capped) / loss
                } else {
                    NA_real_
                }
            )
        })

        table <- do.call(rbind, results)

        # Verify reconciliation for every explanatory variable
        stopifnot(
            sum(table$Policies) == nrow(policies),
            sum(table$Claims) == sum(policies$ModelCount),
            isTRUE(all.equal(
                sum(table$Exposure),
                sum(policies$Exposure)
            )),
            isTRUE(all.equal(
                sum(table$RecordedLoss),
                sum(policies$ModelLoss)
            )),
            isTRUE(all.equal(
                sum(table$CappedLoss),
                sum(policies$CappedLoss)
            ))
        )

        table
    }

    tables <- lapply(names(groups), function(name) {

        summarise_factor(groups[[name]], name)
    })

    results <- do.call(rbind, tables)

    rownames(results) <- NULL

    results
}
