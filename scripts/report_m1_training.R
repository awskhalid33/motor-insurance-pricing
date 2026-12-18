# Rebuild the M1 training review from the frozen out-of-fold predictions.
# Use --record once to append the corresponding decisions to DECISIONS.md.
# Run from the project root. The script never fits models or changes Git.
m1_review <- function(training, selection, sensitivity, exposure, diagnostics, config) {
    p <- training$eligible
    claims <- training$severity
    cv <- selection$selected_cv
    pred <- cv$predictions
    q <- config$large_losses$primary_quantile
    tab <- exposure$exposure_cv
    detail <- exposure$exposure_cv_folds
    preferred <- selection$preferred
    stopifnot(
        nrow(preferred) == 1L, preferred$Geography == "area",
        preferred$Transformation == "grouped",
        q == 0.995, config$evaluation$tweedie_power == 1.5,
        "Partition" %in% names(p), "Partition" %in% names(claims),
        all(p$Partition == "train"), all(claims$Partition == "train"),
        nrow(p) == 468308L, nrow(claims) == 18639L,
        !anyDuplicated(p$IDpol), !anyDuplicated(pred$IDpol),
        !anyNA(p$IDpol), nrow(p) == nrow(pred),
        nrow(tab) == 5L, nrow(detail) == 25L,
        !anyDuplicated(detail[c("Period", "Fold")])
    )
    pos <- match(p$IDpol, pred$IDpol)
    m0 <- pred$ReferenceCost[pos]
    m1 <- pred$AnnualRiskCost[pos]
    e <- p$Exposure
    y <- p$ModelLoss
    stopifnot(!anyNA(pos), length(m0) == nrow(p), length(m1) == nrow(p),
              all(is.finite(m0)), all(is.finite(m1)), all(m0 > 0), all(m1 > 0),
              all(is.finite(e)), all(e > 0), all(is.finite(y)), all(y >= 0))
    # Recalculate both exposure-weighted mean deviances at power 1.5.
    score <- function(use, loss = y) {
        dev <- function(mu) {
            4 * sum((sqrt(loss[use]) - sqrt(e[use] * mu[use]))^2 /
                    sqrt(mu[use])) / sum(e[use])
        }
        a <- dev(m0)
        b <- dev(m1)
        c(M0 = a, M1 = b, Gain = 100 * (1 - b / a))
    }
    all_rows <- rep(TRUE, nrow(p))
    full <- score(all_rows)
    primary <- subset(sensitivity$overall, Probability == q & Method == "constant")
    near <- function(a, b, tol = 1e-6) {
        length(a) == length(b) && all(is.finite(a)) && all(abs(a - b) < tol)
    }
    stopifnot(nrow(primary) == 1L, near(full[1], primary$M0Deviance),
              near(full[2], primary$M1Deviance), near(full[2], cv$overall$TweedieDeviance),
              near(full, c(84.88746, 81.79571, 3.642171), 1e-5))
    largest <- which.max(claims$ClaimAmount)
    owner <- match(claims$IDpol[largest], p$IDpol)
    adjusted <- y
    adjusted[owner] <- adjusted[owner] - claims$ClaimAmount[largest]
    stopifnot(adjusted[owner] >= -1e-6)
    adjusted[owner] <- max(0, adjusted[owner])
    changed <- score(all_rows, adjusted)
    stopifnot(near(changed[3], 3.353535, 1e-5),
              near(claims$ClaimAmount[largest], 4075400.56, 0.01))

    periods <- c("Up to 1 month", "1-3 months", "3-6 months", "6-12 months", "Over 1 year")
    group <- cut(e, c(0, 1/12, .25, .5, 1, Inf), labels = periods)
    stopifnot(setequal(periods, tab$Period))
    tab <- tab[match(periods, tab$Period), ]
    comparison <- do.call(rbind, lapply(seq_along(periods), function(j) {
        take <- group == periods[j]
        f <- detail[detail$Period == periods[j], ]
        stopifnot(sum(take) == tab$Policies[j], near(sum(e[take]), tab$Exposure[j]),
                  sum(p$ModelCount[take]) == tab$Claims[j],
                  setequal(f$Fold, 1:5), near(sum(f$Expected), tab$Expected[j]),
                  near(sum(f$Claims) / sum(f$Expected), tab$AE[j]),
                  if (j <= 3) all(f$AE > 1) else all(f$AE < 1))
        score(take)
    }))
    stopifnot(near(weighted.mean(comparison[, 1], tab$Exposure), full[1]),
              near(weighted.mean(comparison[, 2], tab$Exposure), full[2]),
              near(tab$AE, c(1.9014053, 1.4986087, 1.1611495, 0.9028790, 0.5752122)),
              near(sum(tab$Expected), 18639.97561, .001),
              near(tab$PearsonPct[1], 44.28791, .001))
    comp <- diagnostics$components
    stopifnot(near(comp$PearsonDispersion[comp$Component == "Frequency"], 1.90785, 1e-5),
              near(comp$PearsonDispersion[comp$Component == "Severity"], 3.19456, 1e-5))
    a <- sensitivity$overall
    stopifnot(nrow(a) == 5L, all(a$M1Deviance < a$M0Deviance),
              near(a$M1Deviance[a$Probability == q & a$Method == "frequency_linked"],
                   81.44534, 1e-5), near(a$M1Deviance[a$Method == "uncapped"], 82.62601, 1e-5))
    # Report each group even if M1 has higher deviance than M0.
    rows <- sprintf("| %s | %s | %s | %.3f | %.2f | %.2f | %.2f%% |",
                    periods, prettyNum(tab$Claims, big.mark = ","),
                    formatC(tab$Expected, format = "f", digits = 1, big.mark = ","),
                    tab$AE, comparison[, 1], comparison[, 2], comparison[, 3])
    message("Verified pooled and exposure-specific results.")
    print(data.frame(Period = periods, ClaimAE = tab$AE, comparison),
          row.names = FALSE, digits = 6)
    rows
}

m1_review_text <- function(rows) {
    c(
        "<!-- M1 training review, generated by scripts/report_m1_training.R -->",
        "# Motor pricing review | Conventional actuarial model",
        "",
        "## 1. Model specification",
        "",
        "The investigation considered 468,308 eligible training policies and 18,639 recorded claims.",
        "A Poisson generalised linear model was fitted to the number of recorded claims, with the logarithm of exposure included as an offset. A Gamma generalised linear model was fitted to the individual capped claim amounts. Both models used a logarithmic link.",
        "",
        "The grouped specification using area produced the lowest out-of-fold mean Tweedie deviance of the four specifications considered. The corresponding deviances were 81.7957 for M1 and 84.8875 for the constructed reference tariff, M0. This represents a reduction of 3.64% across the five training folds.",
        "",
        "## 2. Calibration by exposure period",
        "",
        "M1 predicted 18,639.98 claims in total, compared with 18,639 recorded claims. The agreement at portfolio level concealed two differences of a similar magnitude.",
        "",
        "For exposures of up to six months, 5,942 claims were recorded compared with 4,549.42 expected. For longer exposures, 12,697 claims were recorded compared with 14,090.55 expected. The direction of the discrepancy in each exposure band was the same in all five assessment folds.",
        "",
        "| Exposure | Recorded claims | Expected claims | M1 claim A/E | M0 deviance | M1 deviance | Reduction |",
        "|---|---:|---:|---:|---:|---:|---:|",
        rows,
        "",
        "The actual-to-expected ratio relates to claim counts. The deviances relate to annual loss cost and are weighted by exposure, with the Tweedie power set to 1.5. A negative reduction indicates that M1 produced a higher deviance than M0. The exposure bands were examined after the initial model comparison and are exploratory.",
        "",
        "![Out-of-fold claim calibration and contribution to the Pearson statistic](../outputs/figures/m1_exposure_cv.png)",
        "",
        "Policies with exposure of up to one month accounted for 16.89% of policies, 1.76% of exposure and 44.29% of the out-of-fold Pearson statistic. Only 44 claims were recorded for exposures exceeding one year. The estimate for this group should therefore be interpreted with particular care.",
        "",
        "The data do not establish why observed duration and claim experience are associated. Realised exposure may be unknown when a quotation is provided. It was retained as time at risk and was excluded from the explanatory variables used to determine the annual claim frequency.",
        "",
        "## 3. Fitted model diagnostics",
        "",
        "The fitted frequency model produced a Pearson dispersion estimate of 1.908. The Poisson variance assumption should therefore be treated with caution when interpreting conventional standard errors. The corresponding estimate for the Gamma model was 3.195. The Gamma model allows a separate dispersion parameter.",
        "",
        "![In-sample experience by fitted frequency and severity band](../outputs/figures/m1_fitted_experience.png)",
        "",
        "The fitted risk bands summarise the observations used to estimate each component. Some individual rating categories contain relatively few claims. For example, region R43 contains 28 recorded claims from 27 policies. The severity relativity for this region may be sensitive to individual observations.",
        "",
        "## 4. Large claims",
        "",
        "The primary analysis capped individual claim amounts at the 99.5th percentile of the fitting observations and allocated the excess cost as a constant annual amount per policy-year. Each threshold and allowance was estimated separately within the fitting folds. Performance was assessed against the original recorded losses.",
        "",
        "M1 produced a lower overall deviance than M0 under all five treatments. Linking the excess allowance to predicted frequency reduced M1 deviance from 81.7957 to 81.4453 at the 99.5th percentile. The uncapped specification produced a deviance of 82.6260.",
        "",
        "The largest individual claim amounted to EUR 4,075,400.56. The policy belonged to both the under-25 and vehicle power 8 to 9 groups. This claim accounted for approximately 54% of the recorded losses in each group. These two observations therefore share a common source of variation.",
        "",
        "Setting this amount to zero for the calculation of deviance reduced the improvement over M0 from 3.64% to 3.35%. Exposure, all other claims and the fitted predictions were held constant. This calculation measures the influence of the observed amount on the comparison. It does not measure the effect of refitting the models without the claim.",
        "",
        "## 5. Conclusion",
        "",
        "M1 was retained as the conventional actuarial benchmark. The exposure discrepancy remains a limitation and will be examined alongside subsequent model comparisons. The results relate to the reconciled training population. Independent validation, final testing and commercial assessment remain outstanding."
    )
}

m1_decisions <- function(n) {
    c(
        sprintf("## D%03d. Selection of the Conventional Actuarial Tariff", n),
        "",
        "The grouped specification using area was retained as M1.",
        "The out-of-fold mean Tweedie deviance decreased from",
        "84.8875 for M0 to 81.7957 for M1, a reduction of 3.64%.",
        "",
        "The 99.5th percentile cap and constant annual excess",
        "allowance were retained for the primary comparison.",
        "The frequency-linked allowance and uncapped specification",
        "were retained as sensitivity analyses.",
        "",
        "The largest claim was included in the primary analysis.",
        "When its amount was set to zero for scoring purposes,",
        "the improvement over M0 decreased to 3.35%. The models",
        "were not refitted for this calculation.",
        "",
        "Status: Retained for independent validation.",
        "",
        sprintf("## D%03d. Convergence of the Uncapped Severity Model", n + 1L),
        "",
        "The uncapped Gamma model failed to converge within 100",
        "iterations when folds 3 and 5 were assessed. This was",
        "identified during the training sensitivity analysis.",
        "",
        "An auxiliary Poisson fit with a unit response, the",
        "negative design matrix and the logarithm of the claim",
        "amount as an offset was used to obtain starting values.",
        "The Gamma model was then fitted using these values.",
        "",
        "Both retries converged. The original observations, model",
        "specification and fold assignments were retained. The",
        "primary predictions were reproduced.",
        "",
        "Status: Implemented during training sensitivity analysis.",
        "",
        sprintf("## D%03d. Claim Frequency by Observed Exposure Period", n + 2L),
        "",
        "For policies with exposure of up to six months, 5,942",
        "claims were recorded compared with 4,549.42 expected.",
        "For longer exposures, 12,697 claims were recorded",
        "compared with 14,090.55 expected.",
        "",
        "The direction of the discrepancy within each exposure",
        "band was consistent across all five assessment folds.",
        "The cause of this relationship could not be established.",
        "",
        "Realised exposure may be unavailable at quotation.",
        "The logarithmic exposure offset was retained and",
        "realised duration was excluded from the rating factors.",
        "The same exposure groups will be examined when comparing",
        "the subsequent pricing models.",
        "",
        "Further results are given in [the M1 training review](reports/m1_training_review.md).",
        "",
        "Status: Limitation recorded before fitting M2."
    )
}

save_m1_review <- function(rows, record = FALSE) {
    path <- "reports/m1_training_review.md"
    log <- "DECISIONS.md"
    text <- m1_review_text(rows)
    stopifnot(dir.exists("reports"), file.exists(log),
              all(file.exists(file.path("outputs/figures",
                  c("m1_exposure_cv.png", "m1_fitted_experience.png")))))
    if (file.exists(path) && !identical(readLines(path, warn = FALSE), text)) {
        stop("An existing review differs. No files were changed.")
    }
    document <- readLines(log, warn = FALSE)
    headings <- grep("^## D[0-9]+[.]", document, value = TRUE)
    numbers <- as.integer(sub("^## D([0-9]+)[.].*", "\\1", headings))
    if (record && (!length(numbers) || anyNA(numbers) || anyDuplicated(numbers))) {
        stop("Review the decision identifiers first. No files were changed.")
    }
    write_record <- FALSE
    if (record) {
        matches <- grep("Selection of the Conventional Actuarial Tariff$", headings)
        if (length(matches)) {
            expected <- m1_decisions(numbers[matches[1]])
            start <- match(expected[1], document)
            if (is.na(start) || !identical(document[start + seq_along(expected) - 1L], expected)) {
                stop("An existing M1 decision differs. No files were changed.")
            }
        } else {
            entries <- m1_decisions(max(numbers) + 1L)
            last <- max(which(nzchar(trimws(document))))
            updated <- c(document[seq_len(last)], "", entries)
            backup <- paste0(log, ".before-m1-review.tmp")
            if (file.exists(backup)) stop("Review the existing backup first.")
            write_record <- TRUE
        }
    }
    if (write_record) {
        if (!file.copy(log, backup, overwrite = FALSE) ||
            !identical(unname(tools::md5sum(log)), unname(tools::md5sum(backup)))) {
            stop("Could not verify the decision log backup.")
        }
    }
    if (!file.exists(path)) writeLines(text, path)
    stopifnot(identical(text, readLines(path)))
    if (write_record) {
        tmp <- tempfile(tmpdir = ".", fileext = ".tmp")
        on.exit(unlink(tmp), add = TRUE)
        writeLines(updated, tmp)
        if (!identical(updated, readLines(tmp)) || !file.rename(tmp, log)) {
            stop("Could not save the decision log.")
        }
        cat("Appended decisions\n", paste(grep("^## D", entries, value = TRUE),
                                          collapse = "\n"), "\n")
    }
    cat("Verified", path, "\n")
}

if (sys.nframe() == 0L) {
    rows <- m1_review(
        targets::tar_read(training_data),
        targets::tar_read(actuarial_candidates),
        targets::tar_read(actuarial_sensitivity),
        targets::tar_read(m1_exposure_cv),
        targets::tar_read(m1_glm_diagnostics),
        targets::tar_read(config)
    )
    save_m1_review(rows, "--record" %in% commandArgs(trailingOnly = TRUE))
}
