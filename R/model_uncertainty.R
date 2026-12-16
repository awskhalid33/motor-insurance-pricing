# Estimate uncertainty in the relative improvement in deviance
paired_deviance_bootstrap <- function(
    observed_loss,
    baseline_prediction,
    challenger_prediction,
    exposure,
    power = 1.5,
    iterations = 2000L,
    confidence_level = 0.95,
    seed = 42L
) {

    validate_evaluation_inputs(
        observed_loss,
        baseline_prediction
    )

    validate_evaluation_inputs(
        observed_loss,
        challenger_prediction
    )

    n <- length(observed_loss)

    validate_evaluation_exposure(exposure, n)

    stopifnot(
        n >= 2L,
        is_numeric_scalar(iterations),
        iterations >= 2,
        iterations == floor(iterations),
        is_numeric_scalar(confidence_level),
        confidence_level > 0,
        confidence_level < 1,
        is_numeric_scalar(seed),
        seed >= 0,
        seed <= .Machine$integer.max,
        seed == floor(seed)
    )

    # Calculate policy-level weighted deviance contributions
    annual_loss <- observed_loss / exposure

    baseline <- exposure * tweedie_deviance(
        annual_loss,
        baseline_prediction,
        power
    )

    challenger <- exposure * tweedie_deviance(
        annual_loss,
        challenger_prediction,
        power
    )

    stopifnot(
        all(is.finite(baseline)),
        all(is.finite(challenger)),
        sum(baseline) > 0
    )

    point_estimate <- relative_deviance_improvement(
        sum(baseline),
        sum(challenger)
    )

    # Preserve the original random number generator state
    old_kind <- RNGkind()

    had_seed <- exists(
        ".Random.seed",
        envir = .GlobalEnv,
        inherits = FALSE
    )

    if (had_seed) {

        old_seed <- get(
            ".Random.seed",
            envir = .GlobalEnv
        )
    }

    on.exit({

        do.call(RNGkind, as.list(old_kind))

        if (had_seed) {

            assign(
                ".Random.seed",
                old_seed,
                envir = .GlobalEnv
            )

        } else if (exists(
            ".Random.seed",
            envir = .GlobalEnv,
            inherits = FALSE
        )) {

            rm(".Random.seed", envir = .GlobalEnv)
        }

    }, add = TRUE)

    set.seed(
        as.integer(seed),
        kind = "Mersenne-Twister",
        normal.kind = "Inversion",
        sample.kind = "Rejection"
    )

    improvements <- numeric(iterations)

    # Use the same policy sample for both models
    for (b in seq_len(iterations)) {

        index <- sample.int(
            n,
            size = n,
            replace = TRUE
        )

        baseline_sum <- sum(baseline[index])
        challenger_sum <- sum(challenger[index])

        if (baseline_sum <= 0) {

            stop(
                "Bootstrap baseline deviance is zero.",
                call. = FALSE
            )
        }

        improvements[b] <-
            1 - challenger_sum / baseline_sum
    }

    alpha <- 1 - confidence_level

    interval <- quantile(
        improvements,
        probs = c(alpha / 2, 1 - alpha / 2),
        type = 7,
        names = FALSE
    )

    summary <- data.frame(
        Policies = n,
        Iterations = iterations,
        ConfidenceLevel = confidence_level,
        BaselineDeviance = sum(baseline) / sum(exposure),
        ChallengerDeviance = sum(challenger) / sum(exposure),
        RelativeImprovement = point_estimate,
        BootstrapMean = mean(improvements),
        BootstrapSE = sd(improvements),
        LowerCI = interval[1],
        UpperCI = interval[2],
        PositiveImprovementShare = mean(improvements > 0)
    )

    list(
        summary = summary,
        replicates = improvements
    )
}
