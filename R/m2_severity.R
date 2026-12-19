# The unit of observation for the Gamma model is one recorded claim.
m2_gamma_fit <- function(x, amounts, scoring, plan, candidate, probability,
                         stopping_amounts = NULL, rounds = NULL) {
    row <- plan$severity[plan$severity$Candidate == candidate, , drop = FALSE]
    stopifnot(length(candidate) == 1L, candidate %in% plan$severity$Candidate,
              nrow(x) == length(amounts), nrow(x) > 0L, nrow(scoring) > 0L,
              all(is.finite(amounts)), all(amounts > 0),
              length(probability) == 1L, probability > 0, probability <= 1,
              xor(is.null(stopping_amounts), is.null(rounds)))
    cap <- if (probability == 1) Inf else
        as.numeric(stats::quantile(amounts, probability, type = 7))
    y <- pmin(amounts, cap)
    enc <- fit_m2_encoder(x)
    a <- encode_m2(x, enc)
    b <- encode_m2(scoring, enc)
    stopifnot(all(a$fallback == 0))
    params <- c(plan$common, list(
        objective = "reg:gamma", base_score = mean(y),
        max_depth = as.integer(row$max_depth), min_child_weight = row$min_child_weight,
        disable_default_eval_metric = TRUE
    ))
    fit_data <- xgboost::xgb.DMatrix(a$x, label = y, nthread = params$nthread)
    score_data <- xgboost::xgb.DMatrix(b$x, nthread = params$nthread)
    set.seed(plan$seed)
    history <- NULL
    if (is.null(rounds)) {
        stopifnot(length(stopping_amounts) == nrow(scoring),
                  all(is.finite(stopping_amounts)), all(stopping_amounts > 0))
        observed <- pmin(stopping_amounts, cap)
        metric <- function(margin, dmat) {
            mu <- exp(as.numeric(margin))
            value <- severity_deviance(observed, mu)
            stopifnot(length(value) == 1L, is.finite(value))
            list(metric = "gamma", value = unname(value))
        }
        fit <- xgboost::xgb.train(
            params = params, data = fit_data, nrounds = plan$rounds,
            evals = list(stopping = score_data), custom_metric = metric,
            early_stopping_rounds = plan$patience, maximize = FALSE, verbose = 0
        )
        logbook <- as.data.frame(attr(fit, "evaluation_log"))
        scores <- logbook[["stopping_gamma"]]
        stopifnot(length(scores) > 0L, all(is.finite(scores)))
        rounds <- which.min(scores)
        stopifnot(all(logbook$iter == seq_along(scores)),
                  length(scores) == min(plan$rounds, rounds + plan$patience),
                  as.integer(xgboost::xgb.attr(fit, "best_iteration")) + 1L == rounds)
        history <- data.frame(Round = seq_along(scores), GammaDeviance = scores)
        mu <- as.numeric(predict(fit, score_data, iterationrange = c(1L, rounds)))
        check <- severity_deviance(observed, mu)
        stopifnot(abs(check - scores[rounds]) < 1e-6 * max(1, abs(check)))
    } else {
        stopifnot(length(rounds) == 1L, rounds == floor(rounds),
                  rounds >= 1L, rounds <= plan$rounds)
        fit <- xgboost::xgb.train(params = params, data = fit_data,
                                  nrounds = as.integer(rounds), verbose = 0)
        stopifnot(xgboost::xgb.get.num.boosted.rounds(fit) == rounds)
        mu <- as.numeric(predict(fit, score_data))
    }
    stopifnot(length(mu) == nrow(scoring), all(is.finite(mu)), all(mu > 0))
    list(mean = mu, threshold = cap, initial = mean(y), rounds = rounds,
         history = history, fallback = b$fallback, columns = ncol(a$x))
}

m2_severity_fold <- function(training, config, candidate, assessment) {
    plan <- m2_design(config)
    ix <- m2_split_indices(training, assessment)
    p <- training$eligible
    s <- training$severity
    j <- ix$claim
    a <- ix$policy$assess
    q <- config$large_losses$primary_quantile
    stopifnot(all(lengths(j) > 0L), all(p$Fold[a] == assessment))
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
    on.exit({
        if (had_seed) {
            assign(".Random.seed", old_seed, envir = globalenv())
        } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    }, add = TRUE)
    # Repeated policy indices retain separate claims from the same policy.
    predictors <- function(i) p[ix$owner[i], pricing_predictors(), drop = FALSE]
    first <- m2_gamma_fit(
        predictors(j$fit), s$ClaimAmount[j$fit], predictors(j$stop),
        plan, candidate, q, stopping_amounts = s$ClaimAmount[j$stop]
    )
    # Score every assessment policy, including those without a recorded claim.
    final <- m2_gamma_fit(
        predictors(j$refit), s$ClaimAmount[j$refit], p[a, pricing_predictors(), drop = FALSE],
        plan, candidate, q, rounds = first$rounds
    )
    position <- match(ix$owner[j$assess], a)
    stopifnot(!anyNA(position))
    observed <- pmin(s$ClaimAmount[j$assess], final$threshold)
    mu <- final$mean[position]
    score <- severity_deviance(observed, mu)
    ratio <- observed / mu
    stopifnot(abs(score - 2 * mean(ratio - 1 - log(ratio))) < 1e-8)
    excess <- sum(pmax(s$ClaimAmount[j$refit] - final$threshold, 0))
    loading <- excess / sum(p$Exposure[ix$policy$refit])
    metrics <- data.frame(
        Candidate = candidate, AssessmentFold = assessment,
        StoppingFold = plan$rotation$Stopping[assessment],
        InitialClaims = length(j$fit), StoppingClaims = length(j$stop),
        RefitClaims = length(j$refit), AssessmentClaims = length(j$assess),
        AssessmentPolicies = length(a), Columns = final$columns,
        InitialThreshold = first$threshold, Threshold = final$threshold,
        InitialMean = first$initial, RefitMean = final$initial,
        RoundsEvaluated = nrow(first$history), BestRound = first$rounds,
        StoppingDeviance = min(first$history$GammaDeviance),
        SeverityDeviance = score, ObservedCapped = sum(observed),
        ExpectedCapped = sum(mu), CappedSeverityAE = sum(observed) / sum(mu),
        AnnualExcessLoading = loading
    )
    predictions <- data.frame(IDpol = p$IDpol[a], Fold = assessment,
                              MeanSeverity = final$mean)
    list(metrics = metrics, predictions = predictions, history = first$history,
         fallback = rbind(StoppingClaims = first$fallback, AssessmentPolicies = final$fallback))
}

# Pool the assessment claims in their original order. Each recorded amount
# is capped using the threshold obtained without its assessment fold.
summarise_m2_severity <- function(results, training, config) {
    p <- training$eligible
    s <- training$severity
    owner <- m2_split_indices(training, 1L)$owner
    plan <- m2_design(config)
    grid <- plan$severity
    ks <- plan$rotation$Assessment
    keys <- paste(rep(grid$Candidate, each = length(ks)), rep(ks, nrow(grid)))
    seen <- vapply(results, function(x) {
        stopifnot(nrow(x$metrics) == 1L)
        paste(x$metrics$Candidate, x$metrics$AssessmentFold)
    }, character(1))
    if (anyDuplicated(seen) || !setequal(keys, seen)) {
        stop("Each severity candidate and fold must occur exactly once.")
    }
    results <- unname(results[match(keys, seen)])
    folds <- do.call(rbind, lapply(results, function(x) x$metrics))
    rownames(folds) <- NULL
    same <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-8))
    capped <- numeric(nrow(s))
    limits <- loading <- numeric(length(ks))
    policies <- claims <- list()
    cap <- function(y) as.numeric(stats::quantile(y, config$large_losses$primary_quantile,
                                                type = 7))
    for (k in ks) {
        policies[[k]] <- which(p$Fold == k)
        claims[[k]] <- which(s$Fold == k)
        fit <- s$ClaimAmount[s$Fold != k]
        stop_fold <- plan$rotation$Stopping[k]
        initial <- s$ClaimAmount[!s$Fold %in% c(k, stop_fold)]
        limits[k] <- cap(fit)
        loading[k] <- sum(pmax(fit - limits[k], 0)) / sum(p$Exposure[p$Fold != k])
        capped[claims[[k]]] <- pmin(s$ClaimAmount[claims[[k]]], limits[k])
        m <- folds[folds$AssessmentFold == k, ]
        stopifnot(all(m$StoppingFold == stop_fold), all(m$InitialClaims == length(initial)),
                  all(m$StoppingClaims == sum(s$Fold == stop_fold)),
                  all(m$RefitClaims == length(fit)), all(m$AssessmentClaims == length(claims[[k]])),
                  all(m$AssessmentPolicies == length(policies[[k]])),
                  all(m$Threshold == limits[k]), all(m$InitialThreshold == cap(initial)),
                  all(abs(m$InitialMean - mean(pmin(initial, cap(initial)))) < 1e-7),
                  all(abs(m$RefitMean - mean(pmin(fit, limits[k]))) < 1e-7),
                  all(abs(m$AnnualExcessLoading - loading[k]) < 1e-8))
    }
    summaries <- substitutions <- list()
    best <- Inf
    for (i in seq_len(nrow(grid))) {
        rows <- which(folds$Candidate == grid$Candidate[i])
        mu <- rep(NA_real_, nrow(p))
        for (j in rows) {
            x <- results[[j]]
            m <- folds[j, ]
            k <- m$AssessmentFold
            a <- policies[[k]]
            b <- claims[[k]]
            z <- x$predictions
            h <- x$history
            pos <- match(p$IDpol[a], z$IDpol)
            if (!all(c("IDpol", "Fold", "MeanSeverity") %in% names(z)) ||
                nrow(z) != length(a) || anyNA(pos) || anyDuplicated(z$IDpol) ||
                !all(z$Fold %in% k)) stop("Incorrect severity policy coverage.")
            stopifnot(all(is.finite(z$MeanSeverity)), all(z$MeanSeverity > 0),
                      nrow(h) == m$RoundsEvaluated, nrow(h) > 0L,
                      all(h$Round == seq_len(nrow(h))), all(is.finite(h$GammaDeviance)),
                      which.min(h$GammaDeviance) == m$BestRound,
                      same(min(h$GammaDeviance), m$StoppingDeviance),
                      nrow(h) == min(plan$rounds, m$BestRound + plan$patience))
            mu[a] <- z$MeanSeverity[pos]
            predicted <- mu[owner[b]]
            stopifnot(same(severity_deviance(capped[b], predicted), m$SeverityDeviance),
                      same(sum(capped[b]), m$ObservedCapped),
                      same(sum(predicted), m$ExpectedCapped),
                      same(sum(capped[b]) / sum(predicted), m$CappedSeverityAE))
            f <- x$fallback
            stopifnot(identical(rownames(f), c("StoppingClaims", "AssessmentPolicies")),
                      identical(colnames(f), c("Area", "VehBrand", "VehGas", "Region")),
                      all(is.finite(f)), all(f >= 0), all(f == floor(f)))
            substitutions[[j]] <- data.frame(Candidate = m$Candidate, AssessmentFold = k,
                                             Stage = rownames(f), f, row.names = NULL)
        }
        # Weight the assessment results by the number of individual claims.
        score <- severity_deviance(capped, mu[owner])
        stopifnot(!anyNA(mu), is.finite(score),
                  same(score, stats::weighted.mean(folds$SeverityDeviance[rows],
                                                   folds$AssessmentClaims[rows])))
        summaries[[i]] <- data.frame(
            grid[i, ], Policies = nrow(p), Claims = nrow(s),
            SeverityDeviance = score, CappedSeverityAE = sum(capped) / sum(mu[owner]),
            MedianRounds = as.integer(stats::median(folds$BestRound[rows])),
            ReachedLimit = sum(folds$RoundsEvaluated[rows] == plan$rounds),
            BestAtLimit = sum(folds$BestRound[rows] == plan$rounds)
        )
        if (score < best) {
            best <- score
            winner <- i
            predictions <- data.frame(IDpol = p$IDpol, Fold = p$Fold,
                                      MeanSeverity = mu, AnnualExcessLoading = loading[p$Fold])
        }
    }
    comparison <- do.call(rbind, summaries)
    stopifnot(winner == which.min(comparison$SeverityDeviance))
    list(comparison = comparison, selected = comparison[winner, , drop = FALSE],
         folds = folds, fallback = do.call(rbind, substitutions), predictions = predictions)
}

# Compare the selected components using the original recorded losses.
m2_training_costs <- function(training, frequency, severity, actuarial, config) {
    p <- training$eligible
    s <- training$severity
    owner <- m2_split_indices(training, 1L)$owner
    stopifnot(config$evaluation$tweedie_power == 1.5,
              all(c("ModelLoss", "Exposure") %in% names(p)))
    align <- function(z) {
        i <- match(p$IDpol, z$IDpol)
        stopifnot(nrow(z) == nrow(p), !anyDuplicated(z$IDpol), !anyNA(i))
        if ("Fold" %in% names(z)) stopifnot(all(z$Fold[i] == p$Fold))
        if ("Exposure" %in% names(z)) stopifnot(all(z$Exposure[i] == p$Exposure))
        z[i, , drop = FALSE]
    }
    freq <- align(frequency$predictions)
    sev <- align(severity$predictions)
    ref <- align(actuarial$selected_cv$predictions)
    e <- p$Exposure
    loss <- p$ModelLoss
    sums <- rowsum(s$ClaimAmount, owner, reorder = FALSE)
    observed <- numeric(nrow(p))
    observed[as.integer(rownames(sums))] <- sums[, 1L]
    stopifnot(all(is.finite(loss)), all(loss >= 0), max(abs(observed - loss)) < 1e-5,
              all(freq$AnnualFrequency > 0), all(sev$MeanSeverity > 0),
              all(sev$AnnualExcessLoading >= 0),
              isTRUE(all.equal(freq$AnnualFrequency * e, freq$ExpectedClaims)))
    risk <- freq$AnnualFrequency * sev$MeanSeverity + sev$AnnualExcessLoading
    stopifnot(length(risk) == nrow(p), length(ref$ReferenceCost) == nrow(p),
              length(ref$AnnualRiskCost) == nrow(p), all(is.finite(risk)), all(risk > 0))
    compare <- function(use) {
        dev <- function(rate) {
            d <- loss_cost_deviance(loss[use], rate[use], e[use])
            check <- 4 * sum((sqrt(loss[use]) - sqrt(e[use] * rate[use]))^2 /
                             sqrt(rate[use])) / sum(e[use])
            stopifnot(is.finite(d), abs(d - check) < 1e-7 * max(1, abs(check)))
            d
        }
        d0 <- dev(ref$ReferenceCost)
        d1 <- dev(ref$AnnualRiskCost)
        d2 <- dev(risk)
        stopifnot(d0 > 0, d1 > 0)
        data.frame(Policies = sum(use), Exposure = sum(e[use]),
                   ObservedLoss = sum(loss[use]), ExpectedLoss = sum(e[use] * risk[use]),
                   M0Deviance = d0, M1Deviance = d1, M2Deviance = d2,
                   ImprovementOverM0 = 1 - d2 / d0, ImprovementOverM1 = 1 - d2 / d1,
                   M2LossAE = sum(loss[use]) / sum(e[use] * risk[use]))
    }
    overall <- compare(rep(TRUE, nrow(p)))
    folds <- do.call(rbind, lapply(1:5, function(k) data.frame(Fold = k, compare(p$Fold == k))))
    stopifnot(isTRUE(all.equal(overall$M2Deviance,
                               stats::weighted.mean(folds$M2Deviance, folds$Exposure))),
              isTRUE(all.equal(overall$M1Deviance,
                               actuarial$selected_cv$overall$TweedieDeviance,
                               tolerance = 1e-7, check.attributes = FALSE)))
    predictions <- data.frame(freq, MeanSeverity = sev$MeanSeverity,
                              AnnualExcessLoading = sev$AnnualExcessLoading,
                              AnnualRiskCost = risk, ExpectedLoss = e * risk)
    list(overall = overall, folds = folds, predictions = predictions)
}

export_m2_severity <- function(search, costs, directory) {
    tables <- list(severity_comparison = search$comparison, severity_selected = search$selected,
                   severity_folds = search$folds, severity_fallback = search$fallback,
                   cv_overall = costs$overall, cv_folds = costs$folds)
    if (!dir.exists(directory)) dir.create(directory, recursive = TRUE)
    paths <- file.path(directory, paste0("m2_", names(tables), ".csv"))
    for (i in seq_along(tables)) {
        x <- tables[[i]]
        stopifnot(is.data.frame(x), nrow(x) > 0L, !"IDpol" %in% names(x))
        utils::write.csv(x, paths[i], row.names = FALSE)
        y <- utils::read.csv(paths[i], check.names = FALSE)
        stopifnot(identical(names(x), names(y)), identical(dim(x), dim(y)))
        for (v in names(x)) stopifnot(isTRUE(all.equal(
            x[[v]], y[[v]], check.attributes = FALSE, tolerance = 1e-9)))
    }
    paths
}
