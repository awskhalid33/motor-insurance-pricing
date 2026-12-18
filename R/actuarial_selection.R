# Compare the predefined actuarial specifications
compare_actuarial_candidates <- function(
    training,
    config,
    large_losses,
    reference_cv
) {

    candidates <- expand.grid(
        Geography = c("area", "density"),
        Transformation = c("grouped", "spline"),
        stringsAsFactors = FALSE
    )

    results <- vector("list", nrow(candidates))

    names(results) <- paste(
        candidates$Geography,
        candidates$Transformation,
        sep = "_"
    )

    for (i in seq_len(nrow(candidates))) {

        results[[i]] <- cross_validate_actuarial_tariff(
            training,
            config,
            large_losses,
            reference_cv,
            candidates$Geography[i],
            candidates$Transformation[i]
        )
    }

    comparison <- do.call(
        rbind,
        lapply(results, function(result) {

            result$overall
        })
    )

    rownames(comparison) <- NULL

    comparison <- comparison[
        order(comparison$TweedieDeviance),
        ,
        drop = FALSE
    ]

    best <- min(comparison$TweedieDeviance)

    comparison$DifferenceFromBest <-
        comparison$TweedieDeviance / best - 1

    comparison$WithinTolerance <-
        comparison$DifferenceFromBest <= 0.005

    shortlist <- comparison[
        comparison$WithinTolerance,
        ,
        drop = FALSE
    ]

    grouped <- shortlist[
        shortlist$Transformation == "grouped",
        ,
        drop = FALSE
    ]

    # Retain interpretability where performance is comparable
    preferred <- if (nrow(grouped) > 0) {

        grouped[
            which.min(grouped$TweedieDeviance),
            ,
            drop = FALSE
        ]

    } else {

        shortlist[
            which.min(shortlist$TweedieDeviance),
            ,
            drop = FALSE
        ]
    }

    name <- paste(
        preferred$Geography,
        preferred$Transformation,
        sep = "_"
    )

    fold_tables <- lapply(
        names(results),
        function(candidate) {

            table <- results[[candidate]]$folds

            table$Candidate <- candidate

            table
        }
    )

    list(
        comparison = comparison,
        folds = do.call(rbind, fold_tables),
        preferred = preferred,
        selected_cv = results[[name]]
    )
}
