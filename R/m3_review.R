# Assess the frequency interaction with the original M1 severity component.
# All predictions are held out within the training set.
m3_f_scores <- function(count, exposure, loss, expected1, expected_f, cost1, cost_f,
                        largest_row, amount) {
    n <- length(count)
    stopifnot(n > 0L, all(lengths(list(exposure, loss, expected1, expected_f, cost1, cost_f)) == n),
              all(is.finite(c(count, exposure, loss, expected1, expected_f, cost1, cost_f))),
              all(exposure > 0), all(count >= 0), all(count == floor(count)), all(loss >= 0),
              all(expected1 > 0), all(expected_f > 0), all(cost1 > 0), all(cost_f > 0),
              length(largest_row) == 1L, largest_row %in% seq_len(n),
              length(amount) == 1L, is.finite(amount), amount > 0,
              amount <= loss[largest_row] + 1e-5)
    # These are the policy contributions before division by total exposure.
    poisson <- function(mu) {
        term <- mu - count
        i <- count > 0
        term[i] <- term[i] + count[i] * log(count[i] / mu[i])
        2 * pmax(0, term)
    }
    tweedie <- function(y, rate) 4 * (sqrt(y) - sqrt(exposure * rate))^2 / sqrt(rate)
    stressed <- loss
    stressed[largest_row] <- max(0, loss[largest_row] - amount)
    ans <- cbind(P1 = poisson(expected1), PF = poisson(expected_f),
                 T1 = tweedie(loss, cost1), TF = tweedie(loss, cost_f),
                 T1Stress = tweedie(stressed, cost1), TFStress = tweedie(stressed, cost_f))
    stopifnot(all(is.finite(ans)), all(colSums(ans[, c(1, 3, 5)]) > 0))
    ans
}

m3_f_inputs <- function(training, selection, config, screen, rotations, expected1) {
    owner <- m2_split_indices(training, 1L)$owner
    p <- training$eligible
    s <- training$severity
    stopifnot(isTRUE(config$evaluation$tweedie_power == 1.5),
              isTRUE(config$large_losses$primary_quantile == .995),
              all(is.finite(expected1)), all(expected1 > 0), length(expected1) == nrow(p))
    if ("ModelEligible" %in% names(p)) stopifnot(all(p$ModelEligible))
    align <- function(x) {
        j <- match(p$IDpol, x$IDpol)
        stopifnot(!anyNA(j), !anyDuplicated(x$IDpol), nrow(x) == nrow(p))
        if ("Fold" %in% names(x)) stopifnot(all(p$Fold == x$Fold[j]))
        x[j, , drop = FALSE]
    }
    cost1 <- align(selection$selected_cv$predictions)$AnnualRiskCost
    z <- align(do.call(rbind, lapply(rotations, function(a) a$predictions)))
    e <- p$Exposure
    for (k in 1:5) {
        fitting <- s$ClaimAmount[s$Fold != k]
        cap <- as.numeric(stats::quantile(fitting, .995, type = 7))
        loading <- sum(pmax(fitting - cap, 0)) / sum(e[p$Fold != k])
        stopifnot(all(abs(z$Loading[p$Fold == k] - loading) < 1e-7))
    }
    # F changes only frequency. Ignore the revised severity stored in each rotation.
    stopifnot(all(cost1 > z$Loading))
    expected_f <- z$Frequency * e
    cost_f <- (cost1 - z$Loading) * (expected_f / expected1) + z$Loading
    largest <- which.max(s$ClaimAmount)
    row <- owner[largest]
    amount <- s$ClaimAmount[largest]
    scores <- m3_f_scores(p$ModelCount, e, p$ModelLoss, expected1, expected_f,
                          cost1, cost_f, row, amount)
    o <- screen$overall
    pair <- o[match(c("M1", "F"), o$Model), , drop = FALSE]
    total <- colSums(scores)
    m2_check_close(total[1:4] / sum(e), c(pair$FrequencyDeviance, pair$TweedieDeviance))
    m2_check_close(c(sum(expected1), sum(expected_f)), pair$ExpectedClaims)
    m2_check_close(c(sum(e * cost1), sum(e * cost_f)), pair$ExpectedLoss)
    m2_check_close(100 * (1 - total[6] / total[5]), pair$GainWithoutMaxPct[2])
    list(scores = scores, expected1 = expected1, expected_f = expected_f,
         cost1 = cost1, cost_f = cost_f, largest_row = row, largest_amount = amount)
}

# Use the same policy draws in each comparison. Only the six totals are needed.
m3_f_bootstrap <- function(scores, iterations, confidence, seed) {
    n <- nrow(scores)
    stopifnot(n > 0, identical(colnames(scores), c("P1","PF","T1","TF","T1Stress","TFStress")),
              all(is.finite(scores)), all(scores >= 0),
              length(iterations) == 1L, iterations >= 2, iterations == floor(iterations),
              length(confidence) == 1L, confidence > 0, confidence < 1)
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
    on.exit({
        if (had_seed) {
            assign(".Random.seed", old_seed, envir = globalenv())
        } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    }, add = TRUE)
    set.seed(seed)
    gain <- function(x) {
        den <- x[c(1, 3, 5)]
        if (any(den <= 0)) stop("Undefined relative gain in a bootstrap sample.")
        unname(100 * (1 - x[c(2, 4, 6)] / den))
    }
    point <- gain(colSums(scores))
    draws <- matrix(0, 3, iterations)
    for (b in seq_len(iterations)) {
        weights <- tabulate(sample.int(n, n, replace = TRUE), nbins = n)
        draws[, b] <- gain(drop(crossprod(weights, scores)))
    }
    alpha <- (1 - confidence) / 2
    ci <- t(apply(draws, 1L, stats::quantile, probs = c(alpha, 1 - alpha),
                  type = 7, names = FALSE))
    data.frame(Comparison = c("Frequency", "Loss cost", "Loss cost without largest amount"),
               Policies = n, Iterations = iterations, Confidence = confidence,
               GainPct = point, LowerPct = ci[, 1], UpperPct = ci[, 2],
               PositiveDrawPct = 100 * rowMeans(draws > 0))
}

m3_f_review <- function(training, x, groups, config) {
    p <- training$eligible
    stopifnot(all(p$Partition == "train"), nrow(x$scores) == nrow(p))
    a <- x$expected1
    b <- x$expected_f
    e <- p$Exposure
    y <- p$ModelLoss
    n <- p$ModelCount
    u <- x$cost1 * e
    v <- x$cost_f * e
    score <- x$scores
    # The age and bonus-malus cells use the original M1 group definitions.
    age <- as.character(groups$DriverAge)
    bm <- as.character(groups$BonusMalus)
    stopifnot(length(age) == nrow(p), length(bm) == nrow(p), !anyNA(age), !anyNA(bm))
    cells <- split(seq_len(nrow(p)), interaction(age, bm, drop = TRUE))
    by_cell <- do.call(rbind, lapply(cells, function(i) {
        j <- i[1]
        k <- p$Fold[i]
        yk <- vapply(1:5, function(t) sum(n[i[k == t]]), numeric(1))
        ps <- score[i, 1] - score[i, 2]
        gains <- vapply(1:5, function(t) sum(ps[k == t]), numeric(1))
        data.frame(DriverAge = age[j], BonusMalus = bm[j], Policies = length(i),
                   Exposure = sum(e[i]), Claims = sum(n[i]),
                   MinFittingClaims = min(sum(n[i]) - yk),
                   M1ExpectedClaims = sum(a[i]), FExpectedClaims = sum(b[i]),
                   M1CountAE = sum(n[i]) / sum(a[i]), FCountAE = sum(n[i]) / sum(b[i]),
                   ChangeInExpectedCountPct = 100 * (sum(b[i]) / sum(a[i]) - 1),
                   FoldsWithLowerPoisson = sum(gains > 0),
                   FrequencyGainPP = 100 * sum(ps) / sum(score[, 1]),
                   LossCostGainPP = 100 * sum(score[i, 3] - score[i, 4]) / sum(score[, 3]),
                   ContainsLargest = x$largest_row %in% i)
    }))
    rownames(by_cell) <- NULL
    by_cell <- by_cell[order(by_cell$MinFittingClaims, by_cell$Exposure), ]
    stopifnot(sum(by_cell$Policies) == nrow(p), sum(by_cell$Claims) == sum(n),
              sum(by_cell$ContainsLargest) == 1L)
    m2_check_close(sum(by_cell$FrequencyGainPP), 100 * (1 - sum(score[, 2]) / sum(score[, 1])))
    m2_check_close(sum(by_cell$LossCostGainPP), 100 * (1 - sum(score[, 4]) / sum(score[, 3])))

    band <- m2_reference_bands(x$cost1, e, config$evaluation$risk_groups)
    factors <- list(DriverAge = age, VehiclePower = groups$VehiclePower,
                    VehicleBrand = p$VehBrand, M1RiskBand = sprintf("%02d", band))
    stopifnot(all(lengths(factors) == nrow(p)), !any(vapply(factors, anyNA, logical(1))))
    calibration <- do.call(rbind, lapply(names(factors), function(name) {
        idx <- split(seq_len(nrow(p)), as.character(factors[[name]]))
        do.call(rbind, lapply(names(idx), function(level) {
            i <- idx[[level]]
            m1 <- sum(y[i]) / sum(u[i])
            f <- sum(y[i]) / sum(v[i])
            rule <- m2_review_rule(sum(e[i]), sum(a[i]), m1, f)
            loss <- sum(y[i]) - if (x$largest_row %in% i) x$largest_amount else 0
            data.frame(Factor = name, Level = level, Policies = length(i),
                       Exposure = sum(e[i]), Claims = sum(n[i]), M1ExpectedClaims = sum(a[i]),
                       FExpectedClaims = sum(b[i]), ObservedLoss = sum(y[i]),
                       M1ExpectedLoss = sum(u[i]), FExpectedLoss = sum(v[i]),
                       M1AE = m1, FAE = f, rule, M1AEWithoutMax = loss / sum(u[i]),
                       FAEWithoutMax = loss / sum(v[i]))
        }))
    }))
    for (key in names(factors)) {
        block <- calibration[calibration$Factor == key, ]
        m2_check_close(c(sum(block$Policies), sum(block$Exposure), sum(block$Claims),
                         sum(block$ObservedLoss), sum(block$M1ExpectedLoss), sum(block$FExpectedLoss)),
                       c(nrow(p), sum(e), sum(n), sum(y), sum(u), sum(v)))
    }
    list(cells = by_cell, calibration = calibration)
}

export_m3_f_review <- function(review, intervals, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    tables <- c(review, list(intervals = intervals))
    paths <- file.path(folder, paste0("m3_f_", names(tables), ".csv"))
    for (j in seq_along(tables)) {
        z <- tables[[j]]
        stopifnot(!"IDpol" %in% names(z))
        utils::write.csv(z, paths[j], row.names = FALSE)
        back <- utils::read.csv(paths[j], check.names = FALSE,
                                colClasses = vapply(z, function(v) class(v)[1L], character(1)))
        rownames(back) <- rownames(z) <- NULL
        stopifnot(isTRUE(all.equal(back, z, tolerance = 1e-9, check.attributes = FALSE)))
    }
    paths
}
