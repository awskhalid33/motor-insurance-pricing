# Run from the project root. No models are refitted and no files are written.
check_m1_influence <- function(training, selection, sensitivity) {
    p <- training$eligible
    claims <- training$severity
    pred <- selection$selected_cv$predictions
    if (!all(c("IDpol", "AnnualRiskCost", "ReferenceCost") %in% names(pred))) {
        stop("The selected out-of-fold predictions are unavailable.")
    }
    idx <- match(p$IDpol, pred$IDpol)
    claim_row <- match(claims$IDpol, p$IDpol)
    stopifnot(
        all(p$Partition == "train"), all(claims$Partition == "train"),
        !anyDuplicated(p$IDpol), !anyDuplicated(pred$IDpol),
        nrow(p) == nrow(pred), !anyNA(idx), !anyNA(claim_row),
        all(p$Fold[claim_row] == claims$Fold),
        all(is.finite(claims$ClaimAmount)), all(claims$ClaimAmount > 0),
        all(is.finite(p$Exposure)), all(p$Exposure > 0)
    )

    # Reconcile the individual claims with the loss recorded on each policy.
    claim_totals <- rowsum(claims$ClaimAmount, claim_row, reorder = FALSE)
    policy_loss <- numeric(nrow(p))
    policy_loss[as.integer(rownames(claim_totals))] <- claim_totals[, 1]
    stopifnot(max(abs(policy_loss - p$ModelLoss)) < 1e-5)

    expected0 <- pred$ReferenceCost[idx] * p$Exposure
    expected1 <- pred$AnnualRiskCost[idx] * p$Exposure
    stopifnot(all(is.finite(expected0)), all(expected0 > 0),
              all(is.finite(expected1)), all(expected1 > 0))

    groups <- data.frame(
        Under25 = p$DrivAge < 25, Power8to9 = p$VehPower %in% c(8, 9),
        BrandB11 = p$VehBrand == "B11", BrandB12 = p$VehBrand == "B12"
    )
    stopifnot(!anyNA(groups))
    overall <- sensitivity$overall
    folds <- sensitivity$folds
    segments <- sensitivity$segments
    same <- function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-8,
                                            check.attributes = FALSE))
    stopifnot(
        nrow(overall) == 5L, nrow(folds) == 25L, nrow(segments) == 20L,
        !anyDuplicated(overall[c("Probability", "Method")])
    )

    # Check the published metrics for all five treatments.
    for (i in seq_len(nrow(overall))) {
        row <- overall[i, ]
        f <- folds[folds$Probability == row$Probability & folds$Method == row$Method, ]
        s <- segments[segments$Probability == row$Probability & segments$Method == row$Method, ]
        stopifnot(
            nrow(f) == 5L, setequal(f$Fold, 1:5),
            nrow(s) == 4L, setequal(s$Segment, names(groups)),
            row$Policies == nrow(p), same(row$Exposure, sum(p$Exposure)),
            same(row$M0Deviance, weighted.mean(f$M0Deviance, f$Exposure)),
            same(row$M1Deviance, weighted.mean(f$M1Deviance, f$Exposure)),
            same(row$ImprovementOverM0, 1 - row$M1Deviance / row$M0Deviance)
        )
        observed <- vapply(f$Fold, function(k) {
            take <- p$Fold == k
            stopifnot(f$Policies[f$Fold == k] == sum(take),
                      same(f$Exposure[f$Fold == k], sum(p$Exposure[take])))
            sum(policy_loss[take])
        }, numeric(1))
        stopifnot(all(observed > 0), all(f$M0AE > 0), all(f$M1AE > 0),
                  same(row$M0AE, sum(observed) / sum(observed / f$M0AE)),
                  same(row$M1AE, sum(observed) / sum(observed / f$M1AE)))
        for (name in names(groups)) {
            take <- groups[[name]]
            stopifnot(s$Policies[s$Segment == name] == sum(take),
                      same(s$Exposure[s$Segment == name], sum(p$Exposure[take])))
        }
    }
    cat("All five treatments reconcile to their fold results.\n")

    # Identify overlapping segments without displaying policy identifiers.
    biggest <- which.max(claims$ClaimAmount)
    memberships <- groups[claim_row[biggest], , drop = FALSE]
    cat("\nLargest training claim in EUR:", sprintf("%.2f", claims$ClaimAmount[biggest]),
        "\nAssessment fold:", claims$Fold[biggest],
        "\nSegments:", paste(names(groups)[unlist(memberships)], collapse = ", "), "\n")
    cat("\nNumber of common policies in each pair of segments\n")
    print(crossprod(as.matrix(groups) * 1))

    # Hold the exposure, model predictions and all other claim amounts fixed.
    # This measures the contribution to observed losses only.
    measures <- lapply(c("Portfolio", names(groups)), function(name) {
        portfolio <- name == "Portfolio"
        take <- if (portfolio) rep(TRUE, nrow(p)) else groups[[name]]
        tab <- if (portfolio) overall else segments[segments$Segment == name, ]
        primary <- tab[tab$Probability == 0.995 & tab$Method == "constant", ]
        selected <- which(take[claim_row])
        stopifnot(length(selected) > 0L, nrow(primary) == 1L)
        largest <- selected[which.max(claims$ClaimAmount[selected])]
        amount <- claims$ClaimAmount[largest]
        loss <- sum(policy_loss[take])
        expected <- sum(expected1[take])
        stopifnot(same(loss / expected, primary$M1AE),
                  same(loss / sum(expected0[take]), primary$M0AE))
        data.frame(
            Segment = name, Claims = length(selected), LargestEUR = round(amount, 2),
            LargestFold = claims$Fold[largest],
            PortfolioMaxIncluded = biggest %in% selected,
            LargestSharePct = round(100 * amount / loss, 2),
            M1AE = round(loss / expected, 4),
            AEWithoutLargestAmount = round((loss - amount) / expected, 4)
        )
    })
    cat("\nPrimary M1 with each segment's largest individual amount set to zero\n")
    print(do.call(rbind, measures), row.names = FALSE)
    cat("\nThe original observations, fitted models and predictions remain unchanged.\n")
}

check_m1_influence(
    targets::tar_read(training_data),
    targets::tar_read(actuarial_candidates),
    targets::tar_read(actuarial_sensitivity)
)
