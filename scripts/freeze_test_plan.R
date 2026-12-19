# This script reads completed development targets only.
freeze_values <- function(x) {
    stopifnot(is.numeric(x), length(x) > 0L, all(is.finite(x)))
    sprintf("%.17g", as.double(x))
}

freeze_hex <- function(x) {
    stopifnot(is.numeric(x), length(x) > 0L, all(is.finite(x)))
    vapply(as.double(x), function(z) {
        bytes <- writeBin(z, raw(), size = 8L, endian = "big")
        paste(sprintf("%02x", as.integer(bytes)), collapse = "")
    }, character(1), USE.NAMES = FALSE)
}

freeze_decode <- function(code) {
    stopifnot(is.character(code), length(code) > 0L, !anyNA(code),
              all(grepl("^[0-9a-f]{16}$", code)))
    i <- seq.int(1L, 15L, 2L)
    x <- vapply(code, function(s) {
        bytes <- as.raw(strtoi(substring(s, i, i + 1L), base = 16L))
        readBin(bytes, "double", n = 1L, size = 8L, endian = "big")
    }, numeric(1), USE.NAMES = FALSE)
    stopifnot(all(is.finite(x)))
    x
}

freeze_exact <- function(code, display, original) {
    x <- freeze_decode(code)
    stopifnot(identical(x, as.double(original), num.eq = FALSE),
              identical(freeze_values(x), as.character(display)))
    invisible(x)
}

freeze_check <- function(m, gates, f, recomputed) {
    stopifnot(identical(m$Model, paste0("M", 0:3)),
              all(m$Policies == 100302), all(m$Claims == 3880),
              all(abs(m$RecordedLoss - 10458756.61) < .02),
              all(abs(m$TweedieDeviance - c(91.973076,86.995848,84.833694,85.733179)) < 1e-5),
              all(abs(m$LossAE - c(1.1838777,1.1827549,1.1904973,1.1833635)) < 1e-6),
              nrow(gates) == 9L, all(gates$PortfolioPass == FALSE),
              all(gates$ProvisionalPreference == "M0 provisional"),
              identical(f$Reference, c("M0","M0","M0","M1","M1")),
              identical(f$Challenger, c("M1","M2","M3","M2","M3")),
              isTRUE(all.equal(f, recomputed, tolerance = 1e-12)),
              all(abs(f$Multiplier - c(.9991962,1.0047340,.9996319,1.0055423,1.0004360)) < 1e-7))
    invisible(TRUE)
}

freeze_file <- function(path, lines, mode) {
    if (mode == "create") {
        if (file.exists(path)) stop("Manifest already exists. Use verify.")
        tmp <- tempfile(tmpdir = dirname(path))
        on.exit(unlink(tmp))
        writeLines(lines, tmp)
        if (!file.link(tmp, path)) stop("Could not create manifest without overwriting.")
    }
    if (!file.exists(path) || !identical(readLines(path, warn = FALSE), lines))
        stop("Freeze mismatch or missing file. Investigate before test access.")
}

freeze_main <- function(mode) {
    stopifnot(length(mode) == 1L, mode %in% c("create","verify"))
    options(OutDec = ".")
    source("R/validation.R", local = TRUE)
    source("R/commercial_validation.R", local = TRUE)
    files <- c("FINAL_TEST_PLAN.md","scripts/freeze_test_plan.R",
               "EXPERIMENTAL_PROTOCOL.md","M2_DESIGN.md","M3_SPECIFICATION.md",
               "VALIDATION.md","VALIDATION_FINDINGS.md","VALIDATION_RECONCILIATION.md",
               "VALIDATION_SENSITIVITY.md","COMMERCIAL_METHOD.md","COMMERCIAL_FINDINGS.md",
               "split_manifest.yml","config.yml","data_manifest.yml","renv.lock",
               sort(list.files("R", pattern = "[.]R$", full.names = TRUE), method = "radix"))
    path <- "test_freeze.json"
    stopifnot(all(file.exists(files)))
    if (mode == "create" && file.exists(path)) stop("Manifest already exists. Use verify.")
    models <- c("reference_tariff","actuarial_tariff","m2_tariff","m3_tariff")
    needed <- c(models, "validation_setup","validation_scored","validation_criteria",
                "validation_pairs","validation_segments","commercial_assumptions",
                "commercial_validation_factors","config")
    stale <- targets::tar_outdated()
    if (length(intersect(needed, stale))) stop("Development targets are out of date.")
    meta <- targets::tar_meta()
    ids <- meta$data[match(models, meta$name)]
    stopifnot(length(ids) == 4L, !anyNA(ids), all(nzchar(ids)), !anyDuplicated(ids))
    setup <- targets::tar_read(validation_setup)
    cfg <- targets::tar_read(config)
    x <- targets::tar_read(validation_scored)
    g <- targets::tar_read(validation_criteria)
    p <- targets::tar_read(validation_pairs)
    s <- targets::tar_read(validation_segments)
    a <- targets::tar_read(commercial_assumptions)
    f <- targets::tar_read(commercial_validation_factors)
    stopifnot(isTRUE(setup$verified), identical(setup$settings, validation_settings(cfg)),
              setup$seed == 42, abs(setup$cap - 32053.6109) < .001,
              abs(setup$allowance - 42.0885634) < 1e-6,
              identical(a, commercial_terms(cfg$pricing)),
              identical(g, validation_gates(x$metrics, p, s, setup$settings)),
              nrow(x$data) == 100302L, sum(x$data$Claims) == 3880L,
              abs(sum(x$data$Loss) - 10458756.61) < .02,
              identical(dim(x$expected), dim(x$cost)), all(is.finite(x$expected)),
              all(x$expected > 0), all(x$cost > 0))
    recalc <- commercial_multipliers(commercial_quote(x$cost, a), x$data$Exposure)
    freeze_check(x$metrics, g, f, recalc)
    hash <- function(z) digest::digest(z, algo = "sha256", serialize = FALSE)
    hashes <- vapply(files, function(z) digest::digest(z, file = TRUE, algo = "sha256"), "")
    predictions <- vapply(1:4, function(i) {
        hash(writeBin(as.double(c(x$data$Exposure, x$expected[,i], x$cost[,i])),
                      raw(), size = 8, endian = "little"))
    }, "")
    record <- list(version = 2, comparator = "M0 provisional", adoption = "None",
                   cap_hex = freeze_hex(setup$cap), flat_hex = freeze_hex(setup$allowance),
                   model_targets = setNames(as.list(ids), models),
                   validation_prediction_sha256 = setNames(as.list(predictions), x$metrics$Model),
                   seed = setup$seed, settings = setup$settings, cap_probability = .995,
                   cap_eur = freeze_values(setup$cap), flat_eur_per_year = freeze_values(setup$allowance),
                   commercial_eur = a, validation = x$metrics, comparisons = p, criteria = g,
                   factors = data.frame(Reference = f$Reference, Challenger = f$Challenger,
                                        Multiplier = freeze_values(f$Multiplier),
                                        MultiplierHex = freeze_hex(f$Multiplier)),
                   file_sha256 = as.list(hashes))
    json <- jsonlite::toJSON(record, auto_unbox = TRUE, digits = NA, pretty = TRUE)
    decoded <- jsonlite::fromJSON(json)
    freeze_exact(decoded$cap_hex, decoded$cap_eur, setup$cap)
    freeze_exact(decoded$flat_hex, decoded$flat_eur_per_year, setup$allowance)
    freeze_exact(decoded$factors$MultiplierHex, decoded$factors$Multiplier, f$Multiplier)
    freeze_file(path, strsplit(as.character(json), "\n", fixed = TRUE)[[1]], mode)
    print(x$metrics[,c("Model","TweedieDeviance","LossAE")], row.names = FALSE)
    print(decoded$factors, row.names = FALSE)
    cat("Verified", path, "with", length(files), "file hashes. M0 provisional. No adoption.\n")
    cat("No final test outcomes read or scored by this script.\n")
}

if (sys.nframe() == 0L) freeze_main(commandArgs(trailingOnly = TRUE))
