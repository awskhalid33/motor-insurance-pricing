# Group signed indicator contributions before taking absolute values.
m2_shap_groups <- function(map, variables = pricing_predictors()) {
    stopifnot(length(variables) > 1L, !anyDuplicated(variables),
              !anyDuplicated(map$Column), setequal(map$Factor, variables))
    setNames(lapply(variables, function(v) which(map$Factor == v)), variables)
}

m2_shap_sum <- function(values, groups) {
    n <- nrow(values)
    ans <- matrix(0, n, length(groups), dimnames = list(NULL, names(groups)))
    for (v in names(groups)) ans[, v] <- rowSums(values[, groups[[v]], drop = FALSE])
    ans
}

# Sum both off-diagonal blocks for each pair of original characteristics.
# Within-factor interactions remain in the diagonal blocks.
m2_shap_pairs <- function(array3, groups, values, tolerance = 5e-5) {
    d <- ncol(values)
    n <- nrow(values)
    stopifnot(identical(dim(array3), c(n, d, d)), all(is.finite(array3)))
    err <- max(abs(rowSums(array3, dims = 2L) - values))
    symmetry <- max(abs(array3 - aperm(array3, c(1, 3, 2))))
    if (err > tolerance || symmetry > tolerance) stop("Tree interaction check failed.")
    pairs <- utils::combn(names(groups), 2L)
    result <- matrix(0, n, ncol(pairs))
    for (j in seq_len(ncol(pairs))) {
        a <- groups[[pairs[1L, j]]]
        b <- groups[[pairs[2L, j]]]
        result[, j] <- rowSums(array3[, a, b, drop = FALSE]) +
                        rowSums(array3[, b, a, drop = FALSE])
    }
    list(values = result, row_error = err, symmetry = symmetry)
}

# Sample equally within the five existing folds, independently of the outcomes.
m2_shap_sample <- function(p, per_fold, seed) {
    stopifnot(length(per_fold) == 1L, is.finite(per_fold), per_fold >= 1L,
              per_fold == floor(per_fold), !anyDuplicated(p$IDpol),
              !anyNA(p$IDpol), setequal(p$Fold, 1:5))
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
    old_kind <- RNGkind()
    on.exit({
        do.call(RNGkind, as.list(old_kind))
        if (had_seed) {
            assign(".Random.seed", old_seed, envir = globalenv())
        } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
        }
    }, add = TRUE)
    set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    unlist(lapply(1:5, function(k) {
        i <- which(p$Fold == k)
        i <- i[order(p$IDpol[i], method = "radix")]
        i[sample.int(length(i), min(per_fold, length(i)))]
    }), use.names = FALSE)
}

m2_shap_batch <- function(fit, part, rows, frequency) {
    encoded <- encode_m2(rows, part$encoder)
    stopifnot(all(encoded$fallback == 0))
    # One policy-year gives a zero log offset. Gamma has no offset.
    dm <- xgboost::xgb.DMatrix(encoded$x, nthread = part$params$nthread,
                               base_margin = if (frequency) numeric(nrow(rows)) else NULL)
    phi <- predict(fit, dm, predcontrib = TRUE, approxcontrib = FALSE)
    margin <- as.numeric(predict(fit, dm, outputmargin = TRUE))
    stopifnot(is.matrix(phi), nrow(phi) == nrow(rows), all(is.finite(phi)),
              ncol(phi) == ncol(encoded$x) + 1L, all(is.finite(margin)),
              identical(colnames(phi)[-ncol(phi)], part$encoder$map$Column))
    list(dm = dm, phi = phi, margin = margin)
}

m2_shap_component <- function(training, model, component, per_fold = 1000L) {
    stopifnot(component %in% c("frequency", "severity"))
    owner <- m2_split_indices(training, 1L)$owner
    p <- training$eligible
    if ("ModelEligible" %in% names(p)) stopifnot(all(p$ModelEligible))
    frequency <- component == "frequency"
    part <- model[[component]]
    fit <- m2_restore_booster(part)
    groups <- m2_shap_groups(part$encoder$map)
    pairs <- utils::combn(names(groups), 2L)
    if (frequency) {
        idx <- seq_len(nrow(p))
        w <- p$Exposure
        pick <- m2_shap_sample(p, per_fold, model$parameters$Seed[1L])
        # Account for small differences in the sampling fraction by fold.
        ratio <- tabulate(p$Fold, 5L) / tabulate(p$Fold[pick], 5L)
        pw <- w[pick] * ratio[p$Fold[pick]]
    } else {
        idx <- owner
        w <- rep(1, length(owner))
        pick <- seq_along(owner)
        pw <- w
    }
    fold <- p$Fold[idx[pick]]
    stopifnot(length(idx) > 0L, length(w) == length(idx), all(is.finite(pw)),
              all(pw > 0), setequal(fold, 1:5))
    factors <- matrix(0, length(idx), length(groups), dimnames = list(NULL, names(groups)))
    intercept <- c(Inf, -Inf)
    margin_error <- 0
    # Limit peak memory by processing policy rows in batches.
    for (start in seq.int(1L, length(idx), by = 8192L)) {
        i <- start:min(start + 8191L, length(idx))
        batch <- m2_shap_batch(fit, part, p[idx[i], , drop = FALSE], frequency)
        factors[i, ] <- m2_shap_sum(batch$phi, groups)
        bias <- batch$phi[, ncol(batch$phi)]
        intercept <- range(c(intercept[is.finite(intercept)], bias))
        err <- abs(rowSums(factors[i, , drop = FALSE]) + bias - batch$margin)
        margin_error <- max(margin_error, err)
    }
    if (margin_error > 5e-5 || diff(intercept) > 5e-5) stop("Tree SHAP margin check failed.")
    importance <- data.frame(Component = component, Factor = names(groups),
                             MeanAbsSHAP = colSums(abs(factors) * w) / sum(w),
                             MeanSHAP = colSums(factors * w) / sum(w), row.names = NULL)
    importance <- importance[order(-importance$MeanAbsSHAP, importance$Factor), ]
    importance$Rank <- seq_len(nrow(importance))

    # Use the same fitted models for each descriptive fold summary.
    interactions <- matrix(0, length(pick), ncol(pairs))
    row_error <- symmetry <- 0
    for (start in seq.int(1L, length(pick), by = 256L)) {
        j <- start:min(start + 255L, length(pick))
        batch <- m2_shap_batch(fit, part, p[idx[pick[j]], , drop = FALSE], frequency)
        value <- predict(fit, batch$dm, predinteraction = TRUE, approxcontrib = FALSE)
        block <- m2_shap_pairs(value, groups, batch$phi)
        interactions[j, ] <- block$values
        row_error <- max(row_error, block$row_error)
        symmetry <- max(symmetry, block$symmetry)
    }
    summarise <- function(i) {
        data.frame(Component = component, First = pairs[1L, ], Second = pairs[2L, ],
                   MeanAbsInteraction = colSums(abs(interactions[i, , drop = FALSE]) * pw[i]) /
                       sum(pw[i]), row.names = NULL)
    }
    pooled <- summarise(seq_along(pick))
    by_fold <- lapply(1:5, function(k) {
        i <- which(fold == k)
        x <- summarise(i)
        x$Fold <- k
        x$Rows <- length(i)
        x$Weight <- sum(pw[i])
        x$Rank <- rank(-x$MeanAbsInteraction, ties.method = "min")
        x
    })
    ranks <- do.call(cbind, lapply(by_fold, function(x) x$Rank))
    pooled$Rank <- rank(-pooled$MeanAbsInteraction, ties.method = "min")
    pooled$BestFoldRank <- apply(ranks, 1L, min)
    pooled$WorstFoldRank <- apply(ranks, 1L, max)
    pooled <- pooled[order(pooled$Rank, pooled$First, pooled$Second), ]
    checks <- data.frame(Component = component, Rows = length(idx), PairRows = length(pick),
                         Weighting = if (frequency) "Exposure" else "Individual claim",
                         Intercept = intercept[1L], MaxMarginError = margin_error,
                         MaxRowError = row_error, MaxAsymmetry = symmetry)
    list(importance = importance, pairs = pooled, folds = do.call(rbind, by_fold), checks = checks)
}

# Inspect support on the full training population using the initial rating bands.
m2_shap_support <- function(p, groups) {
    stopifnot(all(p$Partition == "train"), all(is.finite(p$Exposure)), all(p$Exposure > 0))
    x <- list(Area = p$Area, VehPower = groups$VehiclePower,
              VehAge = groups$VehicleAge, DrivAge = groups$DriverAge,
              BonusMalus = groups$BonusMalus, VehBrand = p$VehBrand,
              VehGas = p$VehGas, Density = groups$Density, Region = p$Region)
    if (!all(lengths(x) == nrow(p)) || any(vapply(x, anyNA, logical(1)))) {
        stop("Check the names and values in initial_rating_groups().")
    }
    x <- lapply(x, factor)
    pairs <- utils::combn(pricing_predictors(), 2L)
    measures <- cbind(Exposure = p$Exposure, Claims = p$ModelCount)
    do.call(rbind, lapply(seq_len(ncol(pairs)), function(j) {
        a <- x[[pairs[1L, j]]]
        b <- x[[pairs[2L, j]]]
        key <- as.integer(a) + (as.integer(b) - 1L) * nlevels(a)
        cells <- nlevels(a) * nlevels(b)
        sums <- rowsum(measures, key, reorder = FALSE)
        empty <- cells - nrow(sums)
        stopifnot(abs(sum(sums[, 1L]) - sum(p$Exposure)) < 1e-5,
                  sum(sums[, 2L]) == sum(p$ModelCount))
        data.frame(First = pairs[1L, j], Second = pairs[2L, j],
                   BothInM1 = !("Density" %in% pairs[, j]),
                   Cells = cells, EmptyCells = empty,
                   OccupiedWithoutClaims = sum(sums[, 2L] == 0),
                   MinOccupiedExposure = min(sums[, 1L]),
                   MinOccupiedClaims = min(sums[, 2L]),
                   NominalExtraDF = (nlevels(a) - 1L) * (nlevels(b) - 1L))
    }))
}

m2_shap_summary <- function(frequency, severity, support) {
    out <- lapply(names(frequency), function(key) rbind(frequency[[key]], severity[[key]]))
    names(out) <- names(frequency)
    stopifnot(nrow(out$importance) == 18L, nrow(out$pairs) == 72L,
              nrow(out$folds) == 360L, nrow(support) == 36L,
              !anyDuplicated(support[c("First", "Second")]))
    pooled <- out$pairs
    for (i in seq_len(nrow(pooled))) {
        f <- out$folds
        take <- f$Component == pooled$Component[i] & f$First == pooled$First[i] &
                f$Second == pooled$Second[i]
        stopifnot(sum(take) == 5L, setequal(f$Fold[take], 1:5),
                  abs(weighted.mean(f$MeanAbsInteraction[take], f$Weight[take]) -
                      pooled$MeanAbsInteraction[i]) < 1e-9)
    }
    key <- function(z) paste(z$First, z$Second, sep = "/")
    i <- match(key(pooled), key(support))
    stopifnot(!anyNA(i))
    out$pairs <- cbind(pooled, support[i, setdiff(names(support), c("First", "Second"))])
    out
}

export_m2_shap <- function(summary, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    paths <- file.path(folder, paste0("m2_shap_", names(summary), ".csv"))
    for (j in seq_along(paths)) {
        utils::write.csv(summary[[j]], paths[j], row.names = FALSE)
        copy <- utils::read.csv(paths[j], check.names = FALSE)
        stopifnot(identical(names(copy), names(summary[[j]])),
                  isTRUE(all.equal(copy, summary[[j]], tolerance = 1e-9,
                                   check.attributes = FALSE)))
    }
    paths
}

plot_m2_shap <- function(summary, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    path <- file.path(folder, "m2_shap_training.png")
    grDevices::png(path, width = 2400, height = 1760, res = 185, bg = "white")
    device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(device), add = TRUE)
    par(mfrow = c(2, 2), oma = c(3.8, 0.8, 4, 1.5), family = "sans",
        col.axis = "#364D61", col.lab = "#253B4C", col.main = "#17334A",
        fg = "#536777", mgp = c(1.8, .55, 0), tcl = -.2, las = 1)
    labels <- c(DrivAge = "Driver age", VehAge = "Vehicle age", VehPower = "Power",
                VehBrand = "Brand", VehGas = "Fuel", Region = "Region", Area = "Area",
                BonusMalus = "Bonus-malus", Density = "Density")
    for (pair in c(FALSE, TRUE)) {
        for (kind in c("frequency", "severity")) {
            freq <- kind == "frequency"
            if (pair) {
                x <- head(summary$pairs[summary$pairs$Component == kind, ], 6L)
                y <- x$MeanAbsInteraction
                names_y <- paste(labels[x$First], labels[x$Second], sep = " + ")
            } else {
                x <- summary$importance[summary$importance$Component == kind, ]
                y <- x$MeanAbsSHAP
                names_y <- labels[x$Factor]
            }
            par(mar = c(3.2, if (pair) 12.7 else 7.8, 2.5, 1.8))
            pos <- rev(seq_along(y))
            limit <- max(1e-7, max(y)) * 1.24
            plot.new()
            plot.window(c(0, limit), c(.35, length(y) + .65), xaxs = "i", yaxs = "i")
            at <- pretty(c(0, limit), n = 4L)
            at <- at[at >= 0 & at <= limit]
            abline(v = at, col = "#E3E9EE")
            axis(1, at = at, cex.axis = .86, col = "#BBCBD4")
            axis(2, at = pos, labels = names_y, tick = FALSE, cex.axis = .88)
            rect(0, pos - .28, y, pos + .28, border = NA,
                 col = if (freq) "#315C79" else "#B67721")
            text(y + .015 * limit, pos, sprintf("%.4f", y), adj = 0,
                 cex = .82, col = "#263F52")
            title(main = paste(if (freq) "Annual frequency" else "Capped severity",
                               if (pair) "interactions" else "by factor"), cex.main = 1.08)
            mtext(if (pair) "Mean absolute pair contribution" else "Mean absolute contribution",
                  side = 1, line = 1.9, cex = .76, col = "#364D61")
        }
    }
    mtext("M2 training explanations on the log scale", side = 3, outer = TRUE,
          line = 1.5, font = 2, cex = 1.23, col = "#17334A")
    notes <- sprintf("Frequency uses exposure weights across %s policies and a sample of %s policies for interactions.",
                     format(summary$checks$Rows[1], big.mark = ","),
                     format(summary$checks$PairRows[1], big.mark = ","))
    mtext(notes, side = 1, outer = TRUE, line = .85, cex = .76, col = "#415769")
    mtext("Severity uses all individual training claims. Each lower panel shows the six highest ranked pairs.",
          side = 1, outer = TRUE, line = 2.05, cex = .76, col = "#415769")
    path
}
