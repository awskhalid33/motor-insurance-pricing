# Verify the M2 modelling engine on synthetic observations only.
# Run from the project root with Rscript scripts/check_m2_engine.R.
# No project data are read. All parameters below are for software checks.
check_m2_engine <- function() {
    if (!requireNamespace("xgboost", quietly = TRUE)) {
        stop("Install xgboost in the project library before running this check.")
    }
    cat(R.version.string, "\nPlatform:", R.version$platform,
        "\nxgboost:", as.character(utils::packageVersion("xgboost")), "\n")
    threads <- 2L
    dm <- function(x, y = NULL, exposure = NULL) {
        margin <- NULL
        if (!is.null(exposure)) {
            stopifnot(length(exposure) == nrow(x), all(is.finite(exposure)), all(exposure > 0))
            margin <- log(exposure)
        }
        xgboost::xgb.DMatrix(data = x, label = y, base_margin = margin, nthread = threads)
    }
    train <- function(objective, data, rounds, initial = 1) {
        set.seed(42L)
        xgboost::xgb.train(
            params = list(
                objective = objective, tree_method = "hist", max_depth = 2L,
                learning_rate = 0.2, min_child_weight = 1,
                base_score = initial, nthread = threads
            ),
            data = data, nrounds = rounds, verbose = 0
        )
    }
    check_close <- function(actual, expected, label, tol = 2e-5) {
        if (!length(actual) || length(actual) != length(expected) ||
            any(!is.finite(actual)) || any(!is.finite(expected)) ||
            any(abs(actual - expected) > tol * pmax(1, abs(expected)))) {
            stop("Check failed for ", label, call. = FALSE)
        }
    }
    shap_check <- function(fit, data, n, p) {
        values <- predict(fit, data, predcontrib = TRUE)
        margin <- predict(fit, data, outputmargin = TRUE)
        stopifnot(is.matrix(values), nrow(values) == n, ncol(values) == p + 1L)
        check_close(rowSums(values), as.numeric(margin), "SHAP additivity on the log scale")
        check_close(exp(as.numeric(margin)), as.numeric(predict(fit, data)), "log link")
    }

    # With a constant feature, the fitted rate must reproduce the pooled rate.
    # At the starting rate of one, the sum of the gradients is zero only
    # when the training offset is supplied correctly.
    x0 <- matrix(1, nrow = 80, ncol = 1, dimnames = list(NULL, "Constant"))
    e0 <- rep(c(0.25, 0.5, 0.5, 0.75), 20)
    y0 <- rep(c(0, 1, 0, 1), 20)
    d0 <- dm(x0, y0, e0)
    pooled <- train("count:poisson", d0, 5L)
    check_close(as.numeric(predict(pooled, d0)), e0 * sum(y0) / sum(e0),
                "Poisson training offset")
    cat("1. Poisson training offset passed.\n")

    # Generate two risk profiles with different claim experience.
    x <- cbind(DriverAge = rep(c(24, 54), each = 200),
               VehiclePower = rep(rep(5:8, each = 8), length.out = 400))
    e <- rep(c(0.25, 0.5, 0.75, 1), 100)
    count <- c(rep(c(0, 0, 1, 1), 50), rep(c(0, 0, 0, 0, 0, 0, 0, 1), 25))
    freq_data <- dm(x, count, e)
    frequency <- train("count:poisson", freq_data, 24L)
    profiles <- rbind(x[rep(1, 3), , drop = FALSE], x[rep(201, 3), , drop = FALSE])
    duration <- rep(c(0.25, 0.5, 1), 2)
    scoring <- dm(profiles, exposure = duration)
    units <- dm(profiles, exposure = rep(1, 6))
    expected <- as.numeric(predict(frequency, scoring))
    annual <- expected / duration
    stopifnot(all(expected > 0), annual[1] > annual[4])
    check_close(annual, as.numeric(predict(frequency, units)), "annualisation")
    check_close(annual, rep(annual[c(3, 6)], each = 3), "equal risks across durations")
    cat("2. Exposure at prediction and annualisation passed.\n")
    print(data.frame(Profile = rep(c("A", "B"), each = 3),
                     Exposure = duration, ExpectedClaims = expected,
                     AnnualFrequency = annual), digits = 6, row.names = FALSE)

    # Severity is conditional on a claim. No policy exposure is supplied.
    z <- x[count > 0, , drop = FALSE]
    amount <- ifelse(z[, "DriverAge"] == 24, 2200, 900) + seq_len(nrow(z))
    sev_data <- dm(z, amount)
    severity <- train("reg:gamma", sev_data, 24L, mean(amount))
    sev_score <- dm(profiles)
    mu <- as.numeric(predict(severity, sev_score))
    stopifnot(all(is.finite(mu)), all(mu > 0), mu[1] > mu[4])
    check_close(mu, rep(mu[c(3, 6)], each = 3), "conditional severity")
    cat("3. Gamma severity passed.\n")

    # Use one policy-year for frequency explanations so the offset is zero.
    shap_check(frequency, units, 6L, ncol(x))
    shap_check(severity, sev_score, 6L, ncol(x))
    cat("4. Tree SHAP contributions reconcile to both raw predictions.\n")

    second <- train("count:poisson", freq_data, 24L)
    check_close(as.numeric(predict(second, scoring)), expected, "repeat fit")
    file <- tempfile(fileext = ".ubj")
    on.exit(unlink(file), add = TRUE)
    xgboost::xgb.save(frequency, file)
    loaded <- xgboost::xgb.load(file)
    check_close(as.numeric(predict(loaded, scoring)), expected, "reloaded model")
    cat("5. Repeat fitting and model reloading passed.\n")
    cat("All synthetic M2 checks passed.\n")
    invisible(TRUE)
}

if (sys.nframe() == 0L) check_m2_engine()
