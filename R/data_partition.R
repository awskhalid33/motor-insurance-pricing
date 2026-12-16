# Create reproducible policy-level data partitions
create_policy_split <- function(
    policy_ids,
    proportions,
    folds = 5L,
    seed = 42L
) {

    # Check the original policy identifiers
    if (!is.numeric(policy_ids) ||
        !all(valid_policy_id(policy_ids)) ||
        anyDuplicated(policy_ids) > 0L) {
        stop("Invalid or duplicate policy identifiers.",
             call. = FALSE)
    }

    proportions <- unlist(
        proportions,
        use.names = TRUE
    )

    required <- c("train", "validation", "test")

    # Check the partition proportions
    if (!setequal(names(proportions), required) ||
        length(proportions) != 3L ||
        !is.numeric(proportions) ||
        any(!is.finite(proportions)) ||
        any(proportions <= 0) ||
        abs(sum(proportions) - 1) > 1e-10) {
        stop("Invalid partition proportions.",
             call. = FALSE)
    }

    if (!is_numeric_scalar(folds) ||
        folds < 2 ||
        folds != floor(folds)) {
        stop("Invalid number of folds.",
             call. = FALSE)
    }

    if (!is_numeric_scalar(seed) ||
        seed < 0 ||
        seed > .Machine$integer.max ||
        seed != floor(seed)) {
        stop("Invalid random seed.", call. = FALSE)
    }

    # Sort identifiers so that assignments do not depend
    # on the original ordering of the observations
    ids <- sort(unname(policy_ids))

    n <- length(ids)

    n_train <- round(n * proportions[["train"]])
    n_validation <- round(n * proportions[["validation"]])
    n_test <- n - n_train - n_validation

    if (n_train < folds ||
        n_validation < 1L ||
        n_test < 1L) {
        stop("Insufficient policies for partitioning.",
             call. = FALSE)
    }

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

    # Fix the random number generation methodology
    set.seed(
        as.integer(seed),
        kind = "Mersenne-Twister",
        normal.kind = "Inversion",
        sample.kind = "Rejection"
    )

    # Randomly allocate policies to the three partitions
    shuffled <- sample.int(n)

    train_index <- shuffled[seq_len(n_train)]

    validation_index <- shuffled[
        n_train + seq_len(n_validation)
    ]

    test_index <- shuffled[
        n_train + n_validation + seq_len(n_test)
    ]

    partition <- rep(NA_character_, n)

    partition[train_index] <- "train"
    partition[validation_index] <- "validation"
    partition[test_index] <- "test"

    # Allocate balanced folds within the training partition
    fold <- rep(NA_integer_, n)

    fold[train_index] <- rep(
        seq_len(folds),
        length.out = n_train
    )

    assignments <- data.frame(
        IDpol = ids,
        Partition = partition,
        Fold = fold,
        stringsAsFactors = FALSE
    )

    # Verify that each policy has exactly one assignment
    stopifnot(
        nrow(assignments) == n,
        !anyDuplicated(assignments$IDpol),
        !anyNA(assignments$Partition),
        !anyNA(fold[partition == "train"]),
        all(is.na(fold[partition != "train"])),
        sum(partition == "train") == n_train,
        sum(partition == "validation") == n_validation,
        sum(partition == "test") == n_test
    )

    assignments
}
