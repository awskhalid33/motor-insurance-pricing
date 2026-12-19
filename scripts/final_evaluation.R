# Standalone evaluation. The default mode uses validation only.
# No new targets, parameter estimation or policy-level exports.
final_population <- function(reconciled, split, setup) {
    stopifnot(isTRUE(setup$verified), nrow(split) == 678013L,
              !anyNA(split$IDpol), !anyDuplicated(split$IDpol),
              all(split$Partition %in% c("train", "validation", "test")))
    idx <- split$Partition == "test"
    stopifnot(sum(idx) == 101702L, all(is.na(split$Fold[idx])))
    v <- select_model_partition(reconciled, split, partition = "test")
    all_ids <- v$policies$IDpol
    good <- v$eligible$IDpol
    bad <- v$quarantined$IDpol
    stopifnot(!anyDuplicated(all_ids), setequal(all_ids, split$IDpol[idx]),
              !anyDuplicated(c(good, bad)), setequal(c(good, bad), all_ids),
              all(v$policies$Partition == "test"),
              setequal(good, v$policies$IDpol[v$policies$ModelEligible]),
              all(v$severity$IDpol %in% good))
    v
}

final_owners <- function(p, s, partition) {
    if (!identical(partition, "test")) {
        stop("Unexpected evaluation partition.")
    }
    for (d in list(p, s)) {
        if (!all(c("IDpol", "Partition", "Fold") %in% names(d)) ||
            !nrow(d) || anyNA(d$IDpol) || !isTRUE(all(d$Partition == partition)) ||
            any(!is.na(d$Fold))) {
            stop("Incorrect partition or fold assignment.")
        }
    }
    stopifnot(all(c("Exposure", "ModelCount", "ModelLoss", "ModelEligible") %in% names(p)),
              "ClaimAmount" %in% names(s), !anyDuplicated(p$IDpol), all(p$ModelEligible),
              all(is.finite(p$Exposure)), all(p$Exposure > 0),
              all(is.finite(s$ClaimAmount)), all(s$ClaimAmount > 0),
              all(is.finite(p$ModelLoss)), all(p$ModelLoss >= 0))
    owner <- match(s$IDpol, p$IDpol)
    if (anyNA(owner) || !isTRUE(all(tabulate(owner, nbins = nrow(p)) == p$ModelCount))) {
        stop("Claim ownership or counts differ from the eligible policies.")
    }
    by_owner <- rowsum(s$ClaimAmount, owner, reorder = FALSE)
    observed <- numeric(nrow(p))
    observed[as.integer(rownames(by_owner))] <- by_owner[, 1L]
    if (max(abs(observed - p$ModelLoss)) > 1e-5) stop("Policy losses do not reconcile.")
    owner
}

final_score <- function(population, setup, m0, m1, m2, m3) {
    stopifnot(isTRUE(setup$verified))
    p <- population$eligible
    s <- population$severity
    owner <- final_owners(p, s, "test")
    pred <- validation_predict(p, m0, m1, m2, m3, setup$allowance)
    g <- initial_rating_groups(validation_features(p))
    stopifnot(length(g$DriverAge) == nrow(p), length(g$VehiclePower) == nrow(p))
    max_index <- which.max(s$ClaimAmount)
    largest <- numeric(nrow(p))
    largest[owner[max_index]] <- s$ClaimAmount[max_index]
    x <- data.frame(DriverAge = g$DriverAge, VehiclePower = g$VehiclePower,
                    VehicleBrand = as.character(p$VehBrand), Exposure = p$Exposure,
                    Claims = p$ModelCount, Loss = p$ModelLoss, Largest = largest)
    stopifnot(!anyNA(x), all(x$Loss >= x$Largest - 1e-5))
    pick <- function(field) vapply(pred$scores, function(z) z[[field]], numeric(nrow(p)))
    list(data = x, cost = pick("AnnualRiskCost"), expected = pick("ExpectedClaims"),
         fallback = pred$fallback,
         metrics = validation_metrics(p, s, owner, pred$scores, setup$cap),
         population = data.frame(Original = nrow(population$policies), Eligible = nrow(p),
                                 Quarantined = nrow(population$quarantined),
                                 SeverityRows = nrow(s), TrainingCap = setup$cap,
                                 AnnualAllowance = setup$allowance))
}
final_prices <- function(scored, terms, factors) {
    d <- scored$data
    e <- d$Exposure
    y <- d$Loss
    price <- commercial_quote(scored$cost, terms)
    stopifnot(nrow(factors) == 5L, all(is.finite(factors$Multiplier)), all(factors$Multiplier > 0),
              nrow(d) == nrow(price), all(is.finite(y)), all(y >= 0), sum(y) > 0,
              identical(scored$metrics$Model, colnames(price)),
              all(scored$metrics$Policies == nrow(d)))
    m2_check_close(colSums(scored$cost * e), scored$metrics$ExpectedLoss)
    m2_check_close(rep(sum(y), 4), scored$metrics$RecordedLoss)
    groups <- d[c("DriverAge", "VehiclePower")]
    total <- colSums(price * e)
    fixed <- terms$fixed * sum(e)
    expected <- colSums(scored$cost * e)
    m2_check_close(total * terms$denominator, expected + fixed)
    portfolio <- data.frame(Model = names(total), Policies = nrow(d), Exposure = sum(e),
        ExpectedLossEUR = unname(expected), EarnedEUR = unname(total),
        AnnualEUR = unname(total / sum(e)), FixedExpenseEUR = fixed,
        CommissionEUR = unname(total * terms$commission),
        VariableExpenseEUR = unname(total * terms$variable),
        TargetProfitEUR = unname(total * terms$margin),
        ExpectedLRPct = unname(100 * expected / total),
        ObservedLRPct = unname(100 * sum(y) / total),
        ObservedMarginPct = unname(100 * (terms$margin + (expected - sum(y)) / total)))
    moves <- list()
    shocks <- list()
    for (m in names(total)) {
        shocks[[m]] <- data.frame(Basis = "Unscaled", Model = m, Reference = "None",
            commercial_stress(total[[m]], sum(e), sum(y), terms))
    }
    for (k in seq_len(nrow(factors))) {
        f <- factors[k, ]
        b <- price[, f$Reference]
        for (basis in c("Unscaled", "ValidationScaled")) {
            mult <- if (basis == "ValidationScaled") f$Multiplier else 1
            a <- price[, f$Challenger] * mult
            if (basis == "ValidationScaled") {
                shocks[[paste(f$Reference,f$Challenger)]] <- data.frame(
                    Basis = basis, Model = f$Challenger, Reference = f$Reference,
                    commercial_stress(sum(e*a), sum(e), sum(y), terms))
            }
            z <- commercial_movement(b, a, e, y, groups, terms$cuts)
            for (g in names(groups)) {
                part <- z[z$Factor == g, ]
                stopifnot(sum(part$Policies) == nrow(d))
                m2_check_close(c(sum(part$ReferenceEUR), sum(part$ChallengerEUR),
                                 sum(part$RecordedLossEUR)), c(sum(b*e), sum(a*e), sum(y)))
            }
            moves[[length(moves)+1L]] <- data.frame(Reference = f$Reference,
                Challenger = f$Challenger, Basis = basis, Multiplier = mult, z)
        }
    }
    list(portfolio = portfolio, factors = factors, movements = do.call(rbind, moves),
         stress = do.call(rbind, shocks))
}

final_tables <- function(x, setup, terms, f) {
    pairs <- validation_comparisons(x, setup)
    cal <- validation_calibration(x, setup)
    gate <- validation_gates(x$metrics, pairs, cal, setup$settings)
    gate$ProvisionalPreference <- NULL
    gate$FrozenComparator <- "M0 provisional"
    prices <- final_prices(x, terms, f)
    stopifnot(nrow(prices$stress) == 27L, sum(prices$movements$Factor == "Portfolio") == 10L)
    list(population = x$population, metrics = x$metrics, substitutions = x$fallback,
         comparisons = pairs, calibration = cal, criteria = gate,
         double_lift = validation_lift(x, setup), premiums = prices$portfolio,
         movements = prices$movements, stress = prices$stress)
}

final_export <- function(tables, folder) {
    stopifnot(!file.exists(folder), dir.exists(dirname(folder)))
    tmp <- tempfile("final-", tmpdir = dirname(folder))
    stopifnot(dir.create(tmp))
    on.exit(unlink(tmp, recursive = TRUE))
    for (key in names(tables)) {
        d <- tables[[key]]
        stopifnot(is.data.frame(d), nrow(d) > 0L, !anyNA(d), !"IDpol" %in% names(d))
        path <- file.path(tmp, paste0(key, ".csv"))
        utils::write.csv(d, path, row.names = FALSE)
        back <- utils::read.csv(path, check.names = FALSE,
                     colClasses = ifelse(vapply(d, is.character, logical(1)), "character", NA_character_))
        stopifnot(identical(names(back), names(d)), identical(dim(back), dim(d)),
                  isTRUE(all.equal(back, d, tolerance = 1e-9, check.attributes = FALSE)))
    }
    stopifnot(!file.exists(folder), file.rename(tmp, folder))
}

final_git <- function(mode) {
    paths <- c("scripts/freeze_test_plan.R","FINAL_TEST_PLAN.md","test_freeze.json","_targets.R")
    if (mode == "score") paths <- c(paths, "scripts/final_evaluation.R")
    for (path in paths) {
        id <- system2("git", c("rev-parse","--verify",paste0("HEAD:",path)), stdout = TRUE)
        local_id <- system2("git", c("hash-object",path), stdout = TRUE)
        if (!identical(id,local_id) || length(id) != 1L || !is.null(attr(id,"status")))
            stop("Commit and verify the intended version of ", path, " first.")
    }
}

final_run <- function(mode) {
    stopifnot(length(mode) == 1L, mode %in% c("rehearse","score"))
    final_git(mode)
    source("scripts/freeze_test_plan.R", local = TRUE)
    freeze_main("verify")
    manifest <- jsonlite::fromJSON("test_freeze.json")
    stopifnot(manifest$version == 2L, manifest$adoption == "None")
    for (file in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(file, local = globalenv())
    setup <- targets::tar_read(validation_setup)
    cfg <- targets::tar_read(config)
    terms <- targets::tar_read(commercial_assumptions)
    f <- manifest$factors
    f$Multiplier <- freeze_decode(f$MultiplierHex)
    stopifnot(identical(f$Multiplier, as.numeric(targets::tar_read(commercial_validation_factors)$Multiplier)))
    folder <- file.path(cfg$paths$tables, "final_test")
    if (file.exists(folder)) stop("Final output already exists. Review the saved tables.")
    if (length(targets::tar_outdated())) stop("Investigate outdated targets before proceeding.")
    models <- list(m0 = targets::tar_read(reference_tariff), m1 = targets::tar_read(actuarial_tariff),
                   m2 = targets::tar_read(m2_tariff), m3 = targets::tar_read(m3_tariff))
    v <- targets::tar_read(validation_data)
    replay <- do.call(validation_score, c(list(population = v, setup = setup), models))
    saved <- targets::tar_read(validation_scored)
    same <- function(a,b) stopifnot(isTRUE(all.equal(a,b,tolerance = 1e-10)))
    same(replay, saved)
    stopifnot(identical(as.double(replay$cost), as.double(saved$cost)),
              identical(as.double(replay$expected), as.double(saved$expected)))
    cat("All four validation predictions reproduced.\n")
    if (mode == "rehearse") {
        out <- final_tables(replay, setup, terms, f)
        same(out$comparisons, targets::tar_read(validation_pairs))
        same(out$calibration, targets::tar_read(validation_segments))
        same(out$double_lift, targets::tar_read(validation_double_lift))
        same(out$premiums, targets::tar_read(commercial_validation)$portfolio)
        z <- subset(out$movements, Basis == "ValidationScaled" & Factor == "Portfolio")
        stopifnot(nrow(z) == 5L, max(abs(z$BookChangePct)) < 1e-8)
        final_export(out, tempfile("rehearsal-"))
        cat("Validation rehearsal passed. Ten tables checked in temporary storage. No test outcomes read.\n")
        return(invisible(NULL))
    }
    split <- targets::tar_read(policy_split)
    verify_split_manifest(split, cfg, targets::tar_read(data_manifest),
                          yaml::read_yaml("split_manifest.yml", eval.expr = FALSE))
    pop <- final_population(targets::tar_read(reconciliation), split, setup)
    x <- do.call(final_score, c(list(population = pop, setup = setup), models))
    out <- final_tables(x, setup, terms, f)
    final_export(out, folder)
    for (key in c("population","metrics","substitutions","comparisons","criteria","double_lift","premiums")) {
        cat("\n",key,"\n")
        print(out[[key]], row.names = FALSE, digits = 7)
    }
    print(subset(out$calibration, Review, select = c(Reference, Challenger, Factor, Level,
          Exposure, ReferenceClaims, ReferenceAE, ChallengerAE)), row.names = FALSE)
    print(subset(out$movements, Factor == "Portfolio"), row.names = FALSE)
    print(out$stress, row.names = FALSE)
    cat("Final aggregate tables saved in", folder, "\nValidation decision unchanged.\n")
}
if (sys.nframe() == 0L) {
    args <- commandArgs(trailingOnly = TRUE)
    final_run(if (length(args)) args else "rehearse")
}
