# Fit one frequency candidate in one rotation of the M2 training design.
# Each result retains predictions and diagnostics, without external pointers.

m2_frequency_matrix <- function(policies, encoder, threads, labelled = FALSE) {
    stopifnot(nrow(policies) > 0L, "Partition" %in% names(policies),
              all(policies$Partition == "train"),
              length(policies$Exposure) == nrow(policies),
              all(is.finite(policies$Exposure)), all(policies$Exposure > 0))
    if (labelled) {
        y <- policies$ModelCount
        stopifnot(length(y) == nrow(policies), all(is.finite(y)),
                  all(y >= 0), all(y == floor(y)))
    }
    z <- encode_m2(policies, encoder)
    if (labelled) stopifnot(all(z$fallback == 0))
    list(
        matrix = xgboost::xgb.DMatrix(
            data = z$x, label = if (labelled) y else NULL,
            base_margin = log(policies$Exposure), nthread = threads
        ),
        fallback = z$fallback
    )
}

m2_frequency_params <- function(plan, candidate) {
    row <- plan$frequency[plan$frequency$Candidate == candidate, , drop = FALSE]
    if (length(candidate) != 1L || is.na(candidate) || nrow(row) != 1L) {
        stop("Unknown frequency candidate.")
    }
    c(plan$common, list(objective = "count:poisson",
                        max_depth = as.integer(row$max_depth),
                        min_child_weight = row$min_child_weight,
                        disable_default_eval_metric = TRUE))
}

m2_frequency_stopping <- function(fitting, stopping, params, plan) {
    if (length(intersect(fitting$IDpol, stopping$IDpol))) {
        stop("The fitting and stopping policies overlap.")
    }
    encoder <- fit_m2_encoder(fitting)
    a <- m2_frequency_matrix(fitting, encoder, params$nthread, labelled = TRUE)
    b <- m2_frequency_matrix(stopping, encoder, params$nthread)
    y <- stopping$ModelCount
    e <- stopping$Exposure

    # XGBoost 3.2.1.1 passes raw log counts to its R custom metric.
    # Use the existing project definition, then check it on the response scale.
    metric <- function(margin, dmat) {
        value <- frequency_deviance(y, exp(as.numeric(margin)) / e, e)
        if (length(value) != 1L || !is.finite(value)) stop("Invalid stopping score.")
        list(metric = "poisson", value = unname(value))
    }
    set.seed(plan$seed)
    fit <- xgboost::xgb.train(
        params = params, data = a$matrix, nrounds = plan$rounds,
        evals = list(stopping = b$matrix), custom_metric = metric,
        early_stopping_rounds = plan$patience, maximize = FALSE, verbose = 0
    )
    history <- as.data.frame(attr(fit, "evaluation_log"))
    scores <- history[["stopping_poisson"]]
    if (is.null(scores) || !length(scores) || any(!is.finite(scores))) {
        stop("The stopping history is incomplete.")
    }
    best <- which.min(scores)
    evaluated <- length(scores)
    stopifnot(all(history$iter == seq_len(evaluated)),
              evaluated == min(plan$rounds, best + plan$patience),
              as.integer(xgboost::xgb.attr(fit, "best_iteration")) + 1L == best)
    # The R prediction interval starts at one and includes both endpoints.
    best_counts <- as.numeric(predict(fit, b$matrix, iterationrange = c(1L, best)))
    check <- frequency_deviance(y, best_counts / e, e)
    if (!isTRUE(all.equal(unname(check), scores[best], tolerance = 1e-6))) {
        stop("The response-scale stopping check failed.")
    }
    list(rounds = best, evaluated = evaluated, score = scores[best],
         history = data.frame(Round = seq_len(evaluated), PoissonDeviance = scores),
         fallback = b$fallback)
}

m2_frequency_refit <- function(fitting, assessment, params, plan, rounds) {
    if (length(intersect(fitting$IDpol, assessment$IDpol))) {
        stop("The refitting and assessment policies overlap.")
    }
    stopifnot(length(rounds) == 1L, rounds == as.integer(rounds),
              rounds >= 1L, rounds <= plan$rounds)
    encoder <- fit_m2_encoder(fitting)
    a <- m2_frequency_matrix(fitting, encoder, params$nthread, labelled = TRUE)
    set.seed(plan$seed)
    fit <- xgboost::xgb.train(params = params, data = a$matrix, nrounds = as.integer(rounds),
                              verbose = 0)
    stopifnot(xgboost::xgb.get.num.boosted.rounds(fit) == rounds)
    b <- m2_frequency_matrix(assessment, encoder, params$nthread)
    expected <- as.numeric(predict(fit, b$matrix))
    stopifnot(length(expected) == nrow(assessment), all(is.finite(expected)), all(expected > 0))
    list(expected = expected, fallback = b$fallback, columns = nrow(encoder$map))
}

m2_frequency_fold <- function(training, config, candidate, assessment) {
    plan <- m2_design(config)
    params <- m2_frequency_params(plan, candidate)
    ix <- m2_split_indices(training, assessment)$policy
    p <- training$eligible
    k <- plan$rotation$Stopping[plan$rotation$Assessment == assessment]
    stopifnot(length(k) == 1L, all(p$Fold[ix$stop] == k),
              length(unique(p$Fold[ix$fit])) == 3L,
              all(p$Fold[ix$assess] == assessment),
              setequal(ix$refit, c(ix$fit, ix$stop)),
              !length(intersect(ix$assess, ix$refit)))

    # Restore the caller's random state, including when a check fails.
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
    on.exit({
        if (had_seed) {
            assign(".Random.seed", old_seed, envir = globalenv())
        } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    }, add = TRUE)

    first <- m2_frequency_stopping(p[ix$fit, , drop = FALSE],
                                    p[ix$stop, , drop = FALSE], params, plan)
    invisible(gc())
    # Exclude all assessment responses from the prediction function.
    scoring <- p[ix$assess, c("IDpol", "Partition", "Exposure", pricing_predictors()),
                 drop = FALSE]
    final <- m2_frequency_refit(p[ix$refit, , drop = FALSE], scoring,
                                params, plan, first$rounds)
    e <- scoring$Exposure
    y <- p$ModelCount[ix$assess]
    count <- final$expected
    rate <- count / e
    dev <- frequency_deviance(y, rate, e)
    # Independently calculate Poisson deviance, defining 0 log(0) as zero.
    positive <- y > 0
    check <- 2 * (sum(count - y) + sum(y[positive] * log(y[positive] / count[positive]))) /
        sum(e)
    stopifnot(isTRUE(all.equal(unname(dev), unname(check), tolerance = 1e-8)),
              all(is.finite(rate)), all(rate > 0), !anyDuplicated(scoring$IDpol))
    predictions <- data.frame(IDpol = scoring$IDpol, Fold = assessment, Exposure = e,
                              ExpectedClaims = count, AnnualFrequency = rate)
    metrics <- data.frame(
        Candidate = candidate, AssessmentFold = assessment, StoppingFold = k,
        InitialPolicies = length(ix$fit), StoppingPolicies = length(ix$stop),
        RefitPolicies = length(ix$refit), AssessmentPolicies = length(ix$assess),
        Columns = final$columns, RoundsEvaluated = first$evaluated,
        BestRound = first$rounds, StoppingDeviance = first$score,
        Exposure = sum(e), Claims = sum(y), ExpectedClaims = sum(count),
        ActualExpectedRatio = sum(y) / sum(count), FrequencyDeviance = dev
    )
    list(metrics = metrics, predictions = predictions, history = first$history,
         fallback = rbind(Stopping = first$fallback, Assessment = final$fallback))
}
