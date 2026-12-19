# Fixed M2 search design. Component parameters are selected separately.
m2_design <- function(config) {
    stopifnot(config$cross_validation$folds == 5, config$project$seed == 42,
              config$large_losses$primary_quantile == 0.995)
    candidates <- function(weights) {
        data.frame(
            Candidate = sprintf("C%02d", 1:6),
            max_depth = rep(2:4, each = 2),
            min_child_weight = rep(rev(weights), 3)
        )
    }
    list(
        seed = 42L, rounds = 600L, patience = 40L,
        common = list(booster = "gbtree", tree_method = "hist", device = "cpu",
                      nthread = 8L, learning_rate = 0.05, subsample = 1,
                      colsample_bytree = 1, reg_lambda = 1, reg_alpha = 0),
        frequency = candidates(c(10, 50)),
        severity = candidates(c(20, 100)),
        rotation = data.frame(Assessment = 1:5, Stopping = c(2:5, 1L))
    )
}

# Obtain disjoint sets of policies and the corresponding individual claims.
m2_split_indices <- function(training, assessment) {
    p <- training$eligible
    s <- training$severity
    stopifnot(length(assessment) == 1L, assessment %in% 1:5,
              all(c("IDpol", "Partition", "Fold", "ModelCount", "Exposure") %in% names(p)),
              all(c("IDpol", "Partition", "Fold", "ClaimAmount") %in% names(s)))
    if (!all(p$Partition %in% "train") || !all(s$Partition %in% "train")) {
        stop("M2 development requires training records only.")
    }
    stopifnot(!anyNA(p$IDpol), !anyDuplicated(p$IDpol), setequal(p$Fold, 1:5),
              all(is.finite(p$Exposure)), all(p$Exposure > 0),
              all(is.finite(s$ClaimAmount)), all(s$ClaimAmount > 0))
    owner <- match(s$IDpol, p$IDpol)
    if (anyNA(owner) || anyNA(s$Fold) || any(s$Fold != p$Fold[owner])) {
        stop("Claim and policy fold assignments do not agree.")
    }
    if (!isTRUE(all(tabulate(owner, nbins = nrow(p)) == p$ModelCount))) {
        stop("Model counts do not reconcile to the severity records.")
    }
    stopping <- assessment %% 5L + 1L
    indices <- function(fold) {
        list(fit = which(!fold %in% c(stopping, assessment)),
             stop = which(fold == stopping),
             refit = which(fold != assessment),
             assess = which(fold == assessment))
    }
    list(policy = indices(p$Fold), claim = indices(s$Fold), owner = owner)
}

# Retain the five numerical variables and expand the four categorical factors.
m2_predictors <- function(data) {
    vars <- c("Area", "VehPower", "VehAge", "DrivAge", "BonusMalus",
              "VehBrand", "VehGas", "Density", "Region")
    if (!setequal(vars, pricing_predictors())) stop("Check the permitted M2 predictors.")
    if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)) ||
        !all(vars %in% names(data))) stop("Missing or duplicated M2 predictor columns.")
    x <- data[, vars, drop = FALSE]
    if (anyNA(x)) stop("Missing M2 predictor values.")
    for (v in c("VehPower", "VehAge", "DrivAge", "BonusMalus", "Density")) {
        if (!is.numeric(x[[v]]) || any(!is.finite(x[[v]]))) {
            stop("Invalid numerical predictor: ", v)
        }
    }
    for (v in c("Area", "VehBrand", "VehGas", "Region")) {
        x[[v]] <- as.character(x[[v]])
        if (any(!nzchar(trimws(x[[v]])))) stop("Empty factor level: ", v)
    }
    x
}

fit_m2_encoder <- function(data) {
    x <- m2_predictors(data)
    numeric_names <- c("VehPower", "VehAge", "DrivAge", "BonusMalus", "Density")
    cats <- c("Area", "VehBrand", "VehGas", "Region")
    by_factor <- lapply(x[cats], function(z) {
        # Use observed values only. Factor attributes can contain unused levels.
        values <- sort(unique(z), method = "radix")
        counts <- tabulate(match(z, values), nbins = length(values))
        list(values = values, fallback = values[which.max(counts)])
    })
    # Preserve a mapping from each indicator to its original risk factor.
    map <- data.frame(Column = numeric_names, Factor = numeric_names, Level = NA_character_)
    for (v in cats) {
        values <- by_factor[[v]]$values
        map <- rbind(map, data.frame(Column = sprintf("%s_%03d", v, seq_along(values)),
                                     Factor = v, Level = values))
    }
    stopifnot(!anyDuplicated(map$Column))
    list(numeric_names = numeric_names, by_factor = by_factor, map = map)
}

encode_m2 <- function(data, encoder) {
    x <- m2_predictors(data)
    n <- nrow(x)
    map <- encoder$map
    mat <- matrix(0, nrow = n, ncol = nrow(map), dimnames = list(NULL, map$Column))
    for (v in encoder$numeric_names) mat[, v] <- x[[v]]
    fallback <- setNames(integer(length(encoder$by_factor)), names(encoder$by_factor))
    for (v in names(encoder$by_factor)) {
        f <- encoder$by_factor[[v]]
        idx <- match(x[[v]], f$values)
        unseen <- is.na(idx)
        fallback[v] <- sum(unseen)
        idx[unseen] <- match(f$fallback, f$values)
        columns <- which(map$Factor == v)
        mat[cbind(seq_len(n), columns[idx])] <- 1
    }
    list(x = mat, fallback = fallback)
}

# Check one component at a time without retaining the large matrices.
audit_m2_pair <- function(fit, score, assessment, stage, component, cap) {
    encoder <- fit_m2_encoder(fit)
    inspect <- function(data) {
        encoded <- encode_m2(data, encoder)
        x <- encoded$x
        stopifnot(nrow(x) == nrow(data), identical(colnames(x), encoder$map$Column),
                  all(is.finite(x)))
        for (v in names(encoder$by_factor)) {
            stopifnot(all(rowSums(x[, encoder$map$Factor == v, drop = FALSE]) == 1))
        }
        encoded$fallback
    }
    stopifnot(all(inspect(fit) == 0))
    counts <- inspect(score)
    data.frame(Assessment = assessment, Stage = stage, Component = component,
               FittingRows = nrow(fit), ScoringRows = nrow(score), Columns = nrow(encoder$map),
               Threshold = if (component == "Severity") cap else NA_real_,
               Area = unname(counts["Area"]), VehBrand = unname(counts["VehBrand"]),
               VehGas = unname(counts["VehGas"]), Region = unname(counts["Region"]))
}

audit_m2_design <- function(training, config) {
    plan <- m2_design(config)
    p <- training$eligible
    s <- training$severity
    results <- list()
    coverage <- integer(nrow(p))
    claim_coverage <- integer(nrow(s))
    for (k in plan$rotation$Assessment) {
        idx <- m2_split_indices(training, k)
        stopifnot(all(p$Fold[idx$policy$stop] == plan$rotation$Stopping[k]))
        coverage[idx$policy$assess] <- coverage[idx$policy$assess] + 1L
        claim_coverage[idx$claim$assess] <- claim_coverage[idx$claim$assess] + 1L
        for (stage in c("Stopping", "Assessment")) {
            from <- if (stage == "Stopping") "fit" else "refit"
            to <- if (stage == "Stopping") "stop" else "assess"
            a <- idx$policy[[from]]
            b <- idx$policy[[to]]
            u <- idx$claim[[from]]
            v <- idx$claim[[to]]
            stopifnot(!length(intersect(a, b)), all(idx$owner[u] %in% a),
                      all(idx$owner[v] %in% b), length(u) > 0L, length(v) > 0L)
            cap <- as.numeric(quantile(s$ClaimAmount[u], config$large_losses$primary_quantile,
                                       type = 7))
            stopifnot(is.finite(cap), cap > 0)
            results[[length(results) + 1L]] <- audit_m2_pair(
                p[a, , drop = FALSE], p[b, , drop = FALSE], k, stage, "Frequency", cap)
            # Repeated policy indices retain one row per individual claim.
            results[[length(results) + 1L]] <- audit_m2_pair(
                p[idx$owner[u], , drop = FALSE], p[idx$owner[v], , drop = FALSE],
                k, stage, "Severity", cap)
        }
        invisible(gc())
    }
    stopifnot(all(coverage == 1L), all(claim_coverage == 1L))
    do.call(rbind, results)
}
