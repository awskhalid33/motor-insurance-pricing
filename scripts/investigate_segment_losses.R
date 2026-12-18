training <- targets::tar_read(training_data)
selection <- targets::tar_read(actuarial_candidates)
large_losses <- targets::tar_read(large_loss_analysis)
config <- targets::tar_read(config)

policies <- training$eligible
claims <- training$severity
pred <- selection$selected_cv$predictions

stopifnot(
    identical(pred$IDpol, policies$IDpol),
    !anyDuplicated(pred$IDpol),
    all(pred$Fold == policies$Fold)
)

# Attach the fitting threshold to each assessment claim
primary <- large_losses$fold_training[
    large_losses$fold_training$Probability ==
        config$large_losses$primary_quantile,
    ,
    drop = FALSE
]

stopifnot(
    !anyDuplicated(primary$AssessmentFold),
    setequal(primary$AssessmentFold, unique(pred$Fold))
)

claim_policy <- match(claims$IDpol, pred$IDpol)
claim_fold <- match(claims$Fold, primary$AssessmentFold)

stopifnot(
    !anyNA(claim_policy),
    !anyNA(claim_fold),
    all(claims$Fold == pred$Fold[claim_policy]),
    all(tabulate(claim_policy, nbins = nrow(pred)) == pred$ObservedCount)
)

excess <- pmax(claims$ClaimAmount - primary$Threshold[claim_fold], 0)
by_policy <- rowsum(excess, claim_policy, reorder = FALSE)

observed_excess <- numeric(nrow(pred))
observed_excess[as.integer(rownames(by_policy))] <- by_policy[, 1]
observed_capped <- pred$ObservedLoss - observed_excess

# Recover the expected capped and excess period losses
expected_capped <- pred$ExpectedClaims * pred$MeanSeverity
policy_fold <- match(pred$Fold, primary$AssessmentFold)
flat_excess <- pred$Exposure * primary$AnnualLargeLossLoading[policy_fold]

stopifnot(
    all(observed_capped >= -1e-6),
    isTRUE(all.equal(sum(observed_capped),
                     sum(pmin(claims$ClaimAmount, primary$Threshold[claim_fold])))),
    isTRUE(all.equal(expected_capped + flat_excess,
                     pred$ExpectedLoss, check.attributes = FALSE))
)

# With a Poisson intercept and exposure offset, fitted training
# counts sum to the observed fitting counts. This identifies the
# fitted denominator for the frequency-linked loading in each fold.
linked_rate <- numeric(nrow(primary))

for (i in seq_len(nrow(primary))) {
    fitting <- policies$Fold != primary$AssessmentFold[i]
    fitting_claims <- claims$Fold != primary$AssessmentFold[i]

    fitting_count <- sum(policies$ModelCount[fitting])
    fitting_excess <- sum(pmax(
        claims$ClaimAmount[fitting_claims] - primary$Threshold[i], 0
    ))

    stopifnot(fitting_count > 0)
    linked_rate[i] <- fitting_excess / fitting_count
}

linked_excess <- pred$ExpectedClaims * linked_rate[policy_fold]

groups <- list(
    Portfolio = rep(TRUE, nrow(pred)),
    Under25 = policies$DrivAge < 25,
    Power8to9 = policies$VehPower %in% c(8, 9),
    BrandB11 = as.character(policies$VehBrand) == "B11",
    BrandB12 = as.character(policies$VehBrand) == "B12"
)

results <- do.call(rbind, lapply(names(groups), function(name) {
    i <- groups[[name]]
    exposure <- sum(pred$Exposure[i])
    actual <- sum(pred$ObservedLoss[i])
    capped <- sum(expected_capped[i])
    flat <- sum(flat_excess[i])
    linked <- sum(linked_excess[i])

    data.frame(
        Segment = name,
        Exposure = exposure,
        CappedGapPerYear =
            (sum(observed_capped[i]) - capped) / exposure,
        FlatExcessGapPerYear =
            (sum(observed_excess[i]) - flat) / exposure,
        LinkedExcessGapPerYear =
            (sum(observed_excess[i]) - linked) / exposure,
        FlatAE = actual / (capped + flat),
        LinkedAE = actual / (capped + linked)
    )
}))

stopifnot(isTRUE(all.equal(
    results$FlatAE[results$Segment == "Portfolio"],
    selection$selected_cv$overall$ActualExpectedRatio
)))

print(results, row.names = FALSE, digits = 6)
