# Pool the five assessment folds for each frequency specification.
summarise_m2_frequency <- function(results, training, config) {
    plan <- m2_design(config)
    p <- training$eligible
    # Check the policy and claim assignments against the training population.
    invisible(m2_split_indices(training, 1L))
    rotation <- plan$rotation
    grid <- plan$frequency
    keys <- unlist(lapply(grid$Candidate, function(id) {
        paste(id, rotation$Assessment)
    }), use.names = FALSE)
    observed <- vapply(results, function(x) {
        stopifnot(is.data.frame(x$metrics), nrow(x$metrics) == 1L)
        paste(x$metrics$Candidate, x$metrics$AssessmentFold)
    }, character(1))
    if (anyDuplicated(observed) || !setequal(keys, observed)) {
        stop("Each frequency candidate and assessment fold must occur exactly once.")
    }
    results <- unname(results[match(keys, observed)])
    folds <- do.call(rbind, lapply(results, function(x) x$metrics))
    folds$ReachedLimit <- folds$RoundsEvaluated == plan$rounds
    folds$BestAtLimit <- folds$BestRound == plan$rounds
    rownames(folds) <- NULL

    same <- function(a, b) {
        isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-9))
    }
    indices <- lapply(rotation$Assessment, function(k) which(p$Fold == k))
    sizes <- lengths(indices)
    fallback <- vector("list", length(results))
    summaries <- vector("list", nrow(grid))
    best <- Inf
    for (i in seq_len(nrow(grid))) {
        rows <- which(folds$Candidate == grid$Candidate[i])
        predicted <- rep(NA_real_, nrow(p))
        for (j in rows) {
            m <- folds[j, ]
            k <- m$AssessmentFold
            x <- results[[j]]
            z <- x$predictions
            use <- indices[[k]]
            h <- x$history
            stopifnot(m$StoppingFold == rotation$Stopping[k],
                      m$StoppingPolicies == sizes[m$StoppingFold],
                      m$InitialPolicies == nrow(p) - sizes[k] - m$StoppingPolicies,
                      m$RefitPolicies == nrow(p) - sizes[k],
                      m$AssessmentPolicies == sizes[k],
                      nrow(h) == m$RoundsEvaluated, nrow(h) > 0L,
                      all(h$Round == seq_len(nrow(h))),
                      all(is.finite(h$PoissonDeviance)),
                      which.min(h$PoissonDeviance) == m$BestRound,
                      same(min(h$PoissonDeviance), m$StoppingDeviance),
                      nrow(h) == min(plan$rounds, m$BestRound + plan$patience))
            stopifnot(all(c("IDpol", "Fold", "Exposure", "AnnualFrequency",
                            "ExpectedClaims") %in% names(z)))
            pos <- match(p$IDpol[use], z$IDpol)
            if (nrow(z) != length(use) || anyNA(pos) || anyDuplicated(z$IDpol) ||
                !all(z$Fold %in% k)) {
                stop("Assessment policy coverage differs from the frozen split.")
            }
            e <- p$Exposure[use]
            y <- p$ModelCount[use]
            count <- z$ExpectedClaims[pos]
            rate <- z$AnnualFrequency[pos]
            stopifnot(all(z$Exposure[pos] == e), all(is.finite(count)), all(count > 0),
                      all(is.finite(rate)), all(rate > 0), same(count / e, rate),
                      same(sum(e), m$Exposure), sum(y) == m$Claims,
                      same(sum(count), m$ExpectedClaims),
                      same(sum(y) / sum(count), m$ActualExpectedRatio),
                      same(frequency_deviance(y, rate, e), m$FrequencyDeviance))
            predicted[use] <- count
            f <- x$fallback
            stopifnot(identical(rownames(f), c("Stopping", "Assessment")),
                      identical(colnames(f), c("Area", "VehBrand", "VehGas", "Region")),
                      all(is.finite(f)), all(f >= 0), all(f == floor(f)))
            fallback[[j]] <- data.frame(Candidate = m$Candidate, AssessmentFold = k,
                                         Stage = rownames(f), f, row.names = NULL)
        }
        # The pooled deviance must agree with the exposure-weighted fold result.
        rate <- predicted / p$Exposure
        score <- frequency_deviance(p$ModelCount, rate, p$Exposure)
        stopifnot(!anyNA(predicted), is.finite(score),
                  same(score, stats::weighted.mean(folds$FrequencyDeviance[rows],
                                                   folds$Exposure[rows])))
        summaries[[i]] <- data.frame(
            grid[i, ], Policies = nrow(p), Exposure = sum(p$Exposure),
            Claims = sum(p$ModelCount), ExpectedClaims = sum(predicted),
            ActualExpectedRatio = sum(p$ModelCount) / sum(predicted),
            FrequencyDeviance = score,
            MedianRounds = as.integer(stats::median(folds$BestRound[rows])),
            ReachedLimit = sum(folds$ReachedLimit[rows]),
            BestAtLimit = sum(folds$BestAtLimit[rows])
        )
        # Strict improvement retains the first candidate in the event of a tie.
        if (score < best) {
            best <- score
            winner <- i
            predictions <- data.frame(IDpol = p$IDpol, Fold = p$Fold,
                                      Exposure = p$Exposure, ExpectedClaims = predicted,
                                      AnnualFrequency = rate)
        }
    }
    comparison <- do.call(rbind, summaries)
    rownames(comparison) <- NULL
    stopifnot(winner == which.min(comparison$FrequencyDeviance))
    selected <- comparison[winner, , drop = FALSE]
    by_period <- m1_exposure_tables(p, predictions$ExpectedClaims)
    list(comparison = comparison, selected = selected, folds = folds,
         fallback = do.call(rbind, fallback), predictions = predictions,
         exposure_cv = by_period$exposure_cv, exposure_cv_folds = by_period$exposure_cv_folds)
}

# Retain individual predictions in the local pipeline only.
export_m2_frequency <- function(search, directory) {
    tables <- search[c("comparison", "selected", "folds", "fallback",
                       "exposure_cv", "exposure_cv_folds")]
    if (!dir.exists(directory)) dir.create(directory, recursive = TRUE)
    paths <- file.path(directory, paste0("m2_frequency_", names(tables), ".csv"))
    for (i in seq_along(tables)) {
        x <- tables[[i]]
        stopifnot(is.data.frame(x), nrow(x) > 0L, !"IDpol" %in% names(x))
        utils::write.csv(x, paths[i], row.names = FALSE)
        back <- utils::read.csv(paths[i], check.names = FALSE)
        stopifnot(identical(names(x), names(back)), identical(dim(x), dim(back)))
        for (v in names(x)) {
            stopifnot(isTRUE(all.equal(x[[v]], back[[v]], tolerance = 1e-9,
                                       check.attributes = FALSE)))
        }
    }
    paths
}
