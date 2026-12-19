# Compare alternative treatments of large claims on the original training folds.
# Keep the specifications and the primary number of rounds for each rotation.
m2_check_close <- function(a, b, tolerance = 1e-7) {
    if (!length(a) || length(a) != length(b) || any(!is.finite(a)) ||
        any(!is.finite(b)) || any(abs(a - b) > tolerance * pmax(1, abs(b)))) {
        stop("The sensitivity calculations do not reconcile.", call. = FALSE)
    }
    invisible(TRUE)
}

m2_tail_allowances <- function(amounts, cap, exposure, fitted_claims) {
    stopifnot(length(amounts) > 0L, all(is.finite(amounts)), all(amounts > 0),
              length(cap) == 1L, cap > 0, length(exposure) == 1L,
              is.finite(exposure), exposure > 0, length(fitted_claims) == 1L,
              is.finite(fitted_claims), fitted_claims > 0)
    excess <- sum(pmax(amounts - cap, 0))
    list(excess = excess, flat = excess / exposure, linked = excess / fitted_claims)
}

# Recover the predicted number of fitting claims for the linked allowance.
m2_refit_claim_total <- function(fitting, scoring, plan, id, rounds, saved) {
    stopifnot(!length(intersect(fitting$IDpol, scoring$IDpol)),
              rounds == floor(rounds), rounds >= 1L, rounds <= plan$rounds)
    params <- m2_frequency_params(plan, id)
    encoder <- fit_m2_encoder(fitting)
    a <- m2_frequency_matrix(fitting, encoder, params$nthread, labelled = TRUE)
    set.seed(plan$seed)
    fit <- xgboost::xgb.train(params = params, data = a$matrix,
                              nrounds = as.integer(rounds), verbose = 0)
    b <- m2_frequency_matrix(scoring, encoder, params$nthread)
    m2_check_close(as.numeric(predict(fit, b$matrix)), saved, 1e-6)
    predicted <- as.numeric(predict(fit, a$matrix))
    stopifnot(length(predicted) == nrow(fitting), all(is.finite(predicted)), all(predicted > 0))
    sum(predicted)
}

m2_sensitivity_fold <- function(training, config, frequency, severity, primary, k) {
    plan <- m2_design(config)
    ix <- m2_split_indices(training, k)
    p <- training$eligible
    s <- training$severity
    a <- ix$policy$assess
    b <- ix$policy$refit
    j <- ix$claim$refit
    q <- config$large_losses$primary_quantile
    stopifnot(setequal(config$large_losses$sensitivity_quantiles, c(0.99, 1)),
              config$evaluation$tweedie_power == 1.5)
    get_fold <- function(search) {
        m <- search$folds
        row <- m[m$Candidate == search$selected$Candidate & m$AssessmentFold == k, ]
        stopifnot(nrow(row) == 1L, row$BestRound >= 1L, row$BestRound <= plan$rounds)
        row
    }
    f <- get_fold(frequency)
    g <- get_fold(severity)
    pred <- primary$predictions
    stopifnot(nrow(pred) == nrow(p), !anyDuplicated(pred$IDpol))
    pos <- match(p$IDpol[a], pred$IDpol)
    stopifnot(!anyNA(pos))
    z <- pred[pos, , drop = FALSE]
    stopifnot(all(z$Fold == k), all(z$Exposure == p$Exposure[a]))
    m2_check_close(z$AnnualFrequency * z$Exposure, z$ExpectedClaims)
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old <- get(".Random.seed", envir = globalenv())
    on.exit({
        if (had_seed) assign(".Random.seed", old, envir = globalenv())
        else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    }, add = TRUE)

    scoring <- p[a, c("IDpol", "Partition", "Exposure", pricing_predictors()), drop = FALSE]
    total <- m2_refit_claim_total(p[b, ], scoring, plan, f$Candidate, f$BestRound,
                                 z$ExpectedClaims)
    years <- sum(p$Exposure[b])
    amounts <- s$ClaimAmount[j]
    x <- p[ix$owner[j], pricing_predictors(), drop = FALSE]
    u <- scoring[, pricing_predictors(), drop = FALSE]
    rows <- list()
    for (prob in c(q, 0.99, 1)) {
        cap <- if (prob == 1) Inf else as.numeric(stats::quantile(amounts, prob, type = 7))
        load <- m2_tail_allowances(amounts, cap, years, total)
        m2_check_close(load$flat * years, load$excess)
        m2_check_close(load$linked * total, load$excess)
        if (prob == q) {
            m2_check_close(g$Threshold, cap)
            m2_check_close(z$AnnualExcessLoading, rep(load$flat, length(a)))
            mu <- z$MeanSeverity
        } else {
            fit <- m2_gamma_fit(x, amounts, u, plan, g$Candidate, prob, rounds = g$BestRound)
            stopifnot(fit$threshold == cap)
            mu <- fit$mean
        }
        methods <- if (prob == 1) "uncapped" else c("constant", "frequency_linked")
        for (method in methods) {
            risk <- if (method == "frequency_linked") {
                z$AnnualFrequency * (mu + load$linked)
            } else {
                z$AnnualFrequency * mu + load$flat
            }
            stopifnot(length(risk) == length(a), all(is.finite(risk)), all(risk > 0))
            if (prob == q && method == "constant") m2_check_close(risk, z$AnnualRiskCost)
            if (prob == 1) stopifnot(load$excess == 0)
            key <- data.frame(Probability = prob, Method = method, Fold = k)
            rows[[length(rows) + 1L]] <- list(
                key = key, risk = risk,
                audit = data.frame(key, FrequencyCandidate = f$Candidate,
                                   SeverityCandidate = g$Candidate, FrequencyRounds = f$BestRound,
                                   SeverityRounds = g$BestRound, Threshold = cap,
                                   FittingExposure = years, FittedClaims = total,
                                   ExcessLoss = load$excess,
                                   AnnualLoading = if (method == "constant") load$flat else 0,
                                   PerClaimLoading = if (method == "frequency_linked") load$linked else 0)
            )
        }
    }
    list(fold = k, ids = p$IDpol[a], results = rows)
}

summarise_m2_sensitivity <- function(runs, training, reference, primary, config) {
    p <- training$eligible
    invisible(m2_split_indices(training, 1L))
    stopifnot(config$evaluation$tweedie_power == 1.5)
    keys <- vapply(runs, function(r) as.integer(r$fold), integer(1))
    if (anyDuplicated(keys) || !setequal(keys, 1:5)) stop("Check the five assessment folds.")
    runs <- runs[match(1:5, keys)]
    e <- p$Exposure
    loss <- p$ModelLoss
    stopifnot(length(loss) == nrow(p), all(is.finite(loss)), all(loss >= 0))
    segments <- list(Under25 = p$DrivAge < 25, Power8to9 = p$VehPower %in% c(8, 9),
                     BrandB11 = p$VehBrand == "B11", BrandB12 = p$VehBrand == "B12")
    stopifnot(!anyNA(unlist(segments)), all(lengths(segments) == nrow(p)))
    ref <- reference$overall
    stopifnot(nrow(ref) == 5L, !anyDuplicated(ref[c("Probability", "Method")]))
    pooled <- detail <- groups <- audit <- list()
    for (i in seq_len(nrow(ref))) {
        row <- ref[i, ]
        pick <- function(tab) tab[tab$Probability == row$Probability & tab$Method == row$Method, ]
        r <- rep(NA_real_, nrow(p))
        for (k in 1:5) {
            a <- which(p$Fold == k)
            run <- runs[[k]]
            stopifnot(identical(run$ids, p$IDpol[a]), length(run$results) == 5L)
            take <- vapply(run$results, function(x) nrow(pick(x$key)) == 1L, logical(1))
            if (sum(take) != 1L) stop("Missing or duplicated large-loss treatment.")
            out <- run$results[[which(take)]]
            stopifnot(out$key$Fold == k, length(out$risk) == length(a))
            r[a] <- out$risk
            audit[[length(audit) + 1L]] <- out$audit
        }
        stopifnot(all(is.finite(r)), all(r > 0))
        score <- function(use, base) {
            stopifnot(nrow(base) == 1L, sum(use) == base$Policies)
            m2_check_close(sum(e[use]), base$Exposure)
            d <- loss_cost_deviance(loss[use], r[use], e[use])
            stopifnot(is.finite(d), base$M1Deviance > 0, base$M0Deviance > 0)
            expected <- sum(r[use] * e[use])
            data.frame(Probability = row$Probability, Method = row$Method, Policies = sum(use),
                       Exposure = sum(e[use]), ObservedLoss = sum(loss[use]), ExpectedLoss = expected,
                       M0Deviance = base$M0Deviance, M1Deviance = base$M1Deviance, M2Deviance = d,
                       ImprovementOverM0 = 1 - d / base$M0Deviance,
                       ImprovementOverM1 = 1 - d / base$M1Deviance,
                       M1AE = base$M1AE, M2AE = sum(loss[use]) / expected)
        }
        f <- pick(reference$folds)
        stopifnot(nrow(f) == 5L, setequal(f$Fold, 1:5))
        tab <- do.call(rbind, lapply(1:5, function(k) {
            data.frame(Fold = k, score(p$Fold == k, f[f$Fold == k, ]))
        }))
        overall <- score(rep(TRUE, nrow(p)), row)
        for (v in c("M0Deviance", "M1Deviance", "M2Deviance")) {
            m2_check_close(overall[[v]], stats::weighted.mean(tab[[v]], tab$Exposure))
        }
        m2_check_close(sum(tab$ExpectedLoss), overall$ExpectedLoss)
        if (row$Probability == config$large_losses$primary_quantile && row$Method == "constant") {
            for (v in c("M0Deviance", "M1Deviance", "M2Deviance", "ExpectedLoss")) {
                m2_check_close(overall[[v]], primary$overall[[v]])
            }
            m2_check_close(overall$M2AE, primary$overall$M2LossAE)
        }
        overall$FoldsImproved <- sum(tab$ImprovementOverM1 > 0)
        pooled[[i]] <- overall
        detail[[i]] <- tab
        seg <- pick(reference$segments)
        for (name in names(segments)) {
            use <- segments[[name]]
            if (!any(use)) next
            b <- seg[seg$Segment == name, ]
            stopifnot(nrow(b) == 1L, b$Policies == sum(use))
            m2_check_close(b$Exposure, sum(e[use]))
            groups[[length(groups) + 1L]] <- data.frame(
                Probability = row$Probability, Method = row$Method, Segment = name,
                Policies = sum(use), Exposure = sum(e[use]), Claims = sum(p$ModelCount[use]),
                M1AE = b$M1AE, M2AE = sum(loss[use]) / sum(e[use] * r[use]))
        }
    }
    bind <- function(x) {
        out <- do.call(rbind, x)
        rownames(out) <- NULL
        out
    }
    list(overall = bind(pooled), folds = bind(detail), segments = bind(groups), loadings = bind(audit))
}

export_m2_sensitivity <- function(result, directory) {
    if (!dir.exists(directory)) dir.create(directory, recursive = TRUE)
    paths <- file.path(directory, paste0("m2_sensitivity_", names(result), ".csv"))
    for (i in seq_along(result)) {
        x <- result[[i]]
        stopifnot(is.data.frame(x), nrow(x) > 0L, !"IDpol" %in% names(x))
        utils::write.csv(x, paths[i], row.names = FALSE)
        y <- utils::read.csv(paths[i], check.names = FALSE)
        stopifnot(identical(names(x), names(y)), identical(dim(x), dim(y)))
        for (v in names(x)) stopifnot(isTRUE(all.equal(
            x[[v]], y[[v]], check.attributes = FALSE, tolerance = 1e-8)))
    }
    paths
}
