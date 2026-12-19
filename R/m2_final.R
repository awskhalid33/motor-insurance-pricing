# Refit the two selected components on the eligible training population.
m2_final_choice <- function(search, grid, metric, limit) {
    a <- search$comparison
    b <- search$selected
    stopifnot(is.data.frame(a), is.data.frame(b), nrow(b) == 1L,
              identical(a$Candidate, grid$Candidate),
              identical(a$max_depth, grid$max_depth) ||
                  isTRUE(all.equal(a$max_depth, grid$max_depth)),
              isTRUE(all.equal(a$min_child_weight, grid$min_child_weight)),
              metric %in% names(a), all(is.finite(a[[metric]])), all(a[[metric]] >= 0))
    winner <- a[which.min(a[[metric]]), , drop = FALSE]
    if (!identical(b, winner)) stop("The selected candidate differs from the pooled result.")
    f <- search$folds
    f <- f[f$Candidate == b$Candidate, , drop = FALSE]
    stopifnot(nrow(f) == 5L, setequal(f$AssessmentFold, 1:5),
              length(f$BestRound) == 5L, all(is.finite(f$BestRound)),
              all(f$BestRound == floor(f$BestRound)),
              all(f$BestRound >= 1 & f$BestRound <= limit))
    if (!isTRUE(b$MedianRounds == stats::median(f$BestRound))) {
        stop("The selected round count differs from the five-fold median.")
    }
    b
}

m2_restore_booster <- function(component) {
    stopifnot(is.raw(component$bytes), length(component$bytes) > 0L)
    fit <- xgboost::xgb.load.raw(component$bytes)
    stopifnot(xgboost::xgb.get.num.boosted.rounds(fit) == component$rounds)
    fit
}

m2_fit_component <- function(data, encoder, params, rounds, seed) {
    set.seed(seed)
    fit <- xgboost::xgb.train(params = params, data = data,
                              nrounds = as.integer(rounds), verbose = 0)
    part <- list(bytes = xgboost::xgb.save.raw(fit, raw_format = "ubj"),
                 encoder = encoder, rounds = as.integer(rounds), params = params)
    # Check every fitting row after restoring the portable model.
    before <- as.numeric(predict(fit, data))
    after <- as.numeric(predict(m2_restore_booster(part), data))
    stopifnot(length(before) > 0L, all(is.finite(before)), all(before > 0))
    m2_check_close(after, before, 1e-6)
    part
}

fit_m2_tariff <- function(training, config, frequency_search, severity_search) {
    plan <- m2_design(config)
    owner <- m2_split_indices(training, 1L)$owner
    p <- training$eligible
    s <- training$severity
    stopifnot(nrow(s) > 0L, all(is.finite(p$ModelCount)),
              nrow(p) == length(p$ModelLoss), all(is.finite(p$ModelLoss)),
              all(p$ModelLoss >= 0))
    if ("ModelEligible" %in% names(p)) stopifnot(all(p$ModelEligible))
    sums <- rowsum(s$ClaimAmount, owner, reorder = FALSE)
    loss <- numeric(nrow(p))
    loss[as.integer(rownames(sums))] <- sums[, 1L]
    m2_check_close(p$ModelLoss, loss, 1e-9)

    f <- m2_final_choice(frequency_search, plan$frequency, "FrequencyDeviance", plan$rounds)
    g <- m2_final_choice(severity_search, plan$severity, "SeverityDeviance", plan$rounds)
    stopifnot(f$Policies == nrow(p), g$Policies == nrow(p),
              f$Claims == nrow(s), g$Claims == nrow(s))
    m2_check_close(f$Exposure, sum(p$Exposure))
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
    on.exit({
        if (had_seed) {
            assign(".Random.seed", old_seed, envir = globalenv())
        } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    }, add = TRUE)

    enc <- fit_m2_encoder(p)
    fp <- m2_frequency_params(plan, f$Candidate)
    fm <- m2_frequency_matrix(p, enc, fp$nthread, labelled = TRUE)
    frequency <- m2_fit_component(fm$matrix, enc, fp, f$MedianRounds, plan$seed)
    rm(fm)
    invisible(gc())

    # Each individual claim contributes one row, including repeated policy IDs.
    x <- p[owner, pricing_predictors(), drop = FALSE]
    enc <- fit_m2_encoder(x)
    z <- encode_m2(x, enc)
    stopifnot(all(z$fallback == 0))
    q <- config$large_losses$primary_quantile
    cap <- as.numeric(stats::quantile(s$ClaimAmount, q, type = 7))
    y <- pmin(s$ClaimAmount, cap)
    gp <- c(plan$common, list(objective = "reg:gamma", base_score = mean(y),
                              max_depth = as.integer(g$max_depth),
                              min_child_weight = g$min_child_weight,
                              disable_default_eval_metric = TRUE))
    gm <- xgboost::xgb.DMatrix(z$x, label = y, nthread = gp$nthread)
    severity <- m2_fit_component(gm, enc, gp, g$MedianRounds, plan$seed)
    parameters <- data.frame(
        Component = c("Frequency", "CappedSeverity"), Candidate = c(f$Candidate, g$Candidate),
        MaxDepth = c(fp$max_depth, gp$max_depth),
        MinChildWeight = c(fp$min_child_weight, gp$min_child_weight),
        Rounds = c(frequency$rounds, severity$rounds), Rows = c(nrow(p), nrow(s)),
        Columns = c(nrow(frequency$encoder$map), nrow(severity$encoder$map)),
        Seed = plan$seed, XGBoost = as.character(utils::packageVersion("xgboost"))
    )
    list(frequency = frequency, severity = severity, parameters = parameters,
         probability = q, threshold = cap,
         annual_loading = sum(s$ClaimAmount - y) / sum(p$Exposure))
}

m2_score_component <- function(component, x, exposure = NULL) {
    z <- encode_m2(x, component$encoder)
    stopifnot(identical(colnames(z$x), component$encoder$map$Column))
    dm <- xgboost::xgb.DMatrix(z$x, nthread = component$params$nthread,
                               base_margin = if (is.null(exposure)) NULL else log(exposure))
    value <- as.numeric(predict(m2_restore_booster(component), dm))
    stopifnot(length(value) == nrow(x), all(is.finite(value)), all(value > 0))
    list(value = value, fallback = z$fallback)
}

predict_m2_tariff <- function(model, policies) {
    stopifnot(is.data.frame(policies), nrow(policies) > 0L,
              all(c("IDpol", "Exposure") %in% names(policies)),
              !anyNA(policies$IDpol), !anyDuplicated(policies$IDpol),
              length(model$annual_loading) == 1L, is.finite(model$annual_loading),
              model$annual_loading >= 0)
    e <- policies$Exposure
    if (!is.numeric(e) || any(!is.finite(e)) || any(e <= 0)) stop("Invalid exposure.")
    x <- m2_predictors(policies)
    f <- m2_score_component(model$frequency, x, e)
    s <- m2_score_component(model$severity, x)
    rate <- f$value / e
    cost <- rate * s$value + model$annual_loading
    stopifnot(all(is.finite(cost)), all(cost > 0), all(is.finite(cost * e)))
    out <- data.frame(IDpol = policies$IDpol, Exposure = e, ExpectedClaims = f$value,
                      AnnualFrequency = rate, MeanSeverity = s$value,
                      AnnualExcessLoading = model$annual_loading,
                      AnnualRiskCost = cost, ExpectedLoss = cost * e)
    attr(out, "fallback") <- rbind(Frequency = f$fallback, Severity = s$fallback)
    out
}

summarise_m2_training <- function(training, model) {
    owner <- m2_split_indices(training, 1L)$owner
    p <- training$eligible
    s <- training$severity
    y <- pmin(s$ClaimAmount, model$threshold)
    z <- predict_m2_tariff(model, p)
    fallback <- attr(z, "fallback")
    stopifnot(identical(z$IDpol, p$IDpol), all(fallback["Frequency", ] == 0))
    e <- z$Exposure
    m2_check_close(sum(z$AnnualExcessLoading * e), sum(s$ClaimAmount - y))
    m2_check_close(z$ExpectedLoss, z$ExpectedClaims * z$MeanSeverity + e * model$annual_loading)
    metrics <- data.frame(
        Policies = nrow(p), Exposure = sum(e), Claims = nrow(s),
        ExpectedClaims = sum(z$ExpectedClaims), FrequencyAE = nrow(s) / sum(z$ExpectedClaims),
        Probability = model$probability, Threshold = model$threshold,
        CappedClaimMean = mean(y), CappedSeverityAE = sum(y) / sum(z$MeanSeverity[owner]),
        ExcessLoss = sum(s$ClaimAmount - y), AnnualLoading = model$annual_loading,
        RecordedLoss = sum(p$ModelLoss), ExpectedLoss = sum(z$ExpectedLoss),
        LossAE = actual_expected_ratio(p$ModelLoss, z$AnnualRiskCost, e),
        FrequencyDeviance = frequency_deviance(p$ModelCount, z$AnnualFrequency, e),
        SeverityDeviance = severity_deviance(y, z$MeanSeverity[owner]),
        TweedieDeviance = loss_cost_deviance(p$ModelLoss, z$AnnualRiskCost, e)
    )
    stopifnot(all(is.finite(as.matrix(metrics))))
    list(parameters = model$parameters, metrics = metrics,
         fallback = data.frame(Component = rownames(fallback), fallback, row.names = NULL))
}

export_m2_training <- function(summary, output_dir) {
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
    paths <- file.path(output_dir, paste0("m2_training_", names(summary), ".csv"))
    for (i in seq_along(paths)) {
        utils::write.csv(summary[[i]], paths[i], row.names = FALSE)
        copy <- utils::read.csv(paths[i], check.names = FALSE)
        stopifnot(identical(names(copy), names(summary[[i]])),
                  isTRUE(all.equal(copy, summary[[i]], tolerance = 1e-9, check.attributes = FALSE)))
    }
    paths
}
