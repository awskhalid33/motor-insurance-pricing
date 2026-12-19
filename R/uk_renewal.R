# Synthetic UK consumer motor quotes. All money is in whole pence.
# Only the illustrative controls below are implemented.
renewal_example <- function() {
    ids <- sprintf("UK%02d", 1:10)
    renewals <- data.frame(
        Case = ids, Risk = paste0("Risk", 1:10), Product = "MotorA", Cover = "Comprehensive",
        ExcessPence = 25000L, NoticeUTC = "2026-12-01T09:00:00Z",
        OriginalChannel = c("Web","Phone","Web","PCW-A","Web","PCW-B",
                            "Legacy","Unknown","PCW-A","Phone"),
        ProposedPence = c(48000,50000,53500,50001,50000,56000,52000,47500,59000,60000)
    )
    # Prices are before the two explicitly recorded new business discounts.
    quotes <- renewals[1:9, c("Case","Risk","Product","Cover","ExcessPence")]
    quotes$QuoteUTC <- renewals$NoticeUTC[1:9]
    quotes$Channel <- c("Web","Phone","Web","PCW-A","Web","PCW-B","Web","Web","PCW-B")
    quotes$PricePence <- c(50000,50000,50000,50000,51000,58500,50500,48000,55000)
    quotes$EligibleDiscountPence <- c(0,0,0,0,2500,0,0,0,0)
    quotes$NegotiatedDiscountPence <- c(0,0,0,0,0,2500,0,0,0)
    # A cheaper quote from a different channel must not replace the matched price.
    other <- quotes[3, ]
    other$Channel <- "Phone"
    other$PricePence <- 44000
    channels <- data.frame(Channel = c("Web","Phone","PCW-A","PCW-B","Legacy"),
                           Open = c(TRUE,TRUE,TRUE,TRUE,FALSE),
                           NewCustomers = c(430L,210L,240L,120L,0L))
    list(renewals = renewals, quotes = rbind(quotes, other), channels = channels)
}

renewal_fields <- function(x, chars, money) {
    required <- c(chars, money)
    if (!is.data.frame(x) || anyDuplicated(names(x)) || !all(required %in% names(x)))
        stop("Missing or duplicate fields.")
    for (v in chars) {
        a <- x[[v]]
        if (!is.character(a) || anyNA(a) || any(!nzchar(trimws(a))) || any(a != trimws(a)))
            stop("Invalid identifier or comparison field.")
    }
    for (v in money) {
        a <- x[[v]]
        if (!is.numeric(a) || any(!is.finite(a)) || any(a < 0 | a != floor(a) | a > 1e9))
            stop("Expected non-negative whole pence or counts within the example range.")
    }
}

renewal_compare <- function(renewals, quotes, channels) {
    r <- renewals
    q <- quotes
    a <- channels
    keys <- c("Case","Risk","Product","Cover")
    renewal_fields(r, c(keys,"NoticeUTC","OriginalChannel"), c("ExcessPence","ProposedPence"))
    renewal_fields(q, c(keys,"QuoteUTC","Channel"),
                   c("ExcessPence","PricePence","EligibleDiscountPence","NegotiatedDiscountPence"))
    renewal_fields(a, "Channel", "NewCustomers")
    if (!nrow(r) || anyDuplicated(r$Case) || any(r$ProposedPence <= 0))
        stop("Invalid or duplicated renewal.")
    if (!is.logical(a$Open) || length(a$Open) != nrow(a) || anyNA(a$Open) || !any(a$Open) ||
        anyDuplicated(a$Channel) || "Unknown" %in% a$Channel ||
        any(!r$OriginalChannel %in% c(a$Channel,"Unknown")) || any(!q$Channel %in% a$Channel))
        stop("Invalid channel register or unrecognised channel.")
    q$Net <- as.numeric(q$PricePence) - q$EligibleDiscountPence - q$NegotiatedDiscountPence
    if (any(q$Net <= 0)) stop("Invalid net quote after discounts.")
    eligible <- a$Open & a$NewCustomers > 0
    mode <- if (any(eligible)) a$Channel[eligible & a$NewCustomers == max(a$NewCustomers[eligible])]
            else character()
    rows <- lapply(seq_len(nrow(r)), function(i) {
        original <- r$OriginalChannel[i]
        fallback <- !original %in% a$Channel[a$Open]
        route <- if (!fallback) original else if (length(mode) == 1L) mode else NA_character_
        exact <- q$Case == r$Case[i] & q$Risk == r$Risk[i] & q$Product == r$Product[i] &
                 q$Cover == r$Cover[i] & q$ExcessPence == r$ExcessPence[i] &
                 q$QuoteUTC == r$NoticeUTC[i] & q$Channel == route
        j <- which(exact)
        status <- if (is.na(route)) "ReviewChannel" else
                  if (!length(j) && r$Case[i] %in% q$Case) "ReviewMismatch" else
                  if (!length(j)) "ReviewMissing" else
                  if (length(j) > 1L) "ReviewAmbiguous" else "Matched"
        proposed <- r$ProposedPence[i]
        enbp <- corrected <- delta <- NA_real_
        if (status == "Matched") {
            enbp <- q$Net[j]
            status <- if (proposed > enbp) "Above" else if (proposed == enbp) "Equal" else "Below"
            corrected <- min(proposed, enbp)
            delta <- proposed - corrected
        }
        data.frame(Case = r$Case[i], Original = original, Compared = route,
            Fallback = fallback, Matches = length(j), ProposedPence = proposed,
            ENBPPence = enbp, Status = status, RevisedPence = corrected, ReductionPence = delta)
    })
    do.call(rbind, rows)
}

renewal_control <- function(example) {
    x <- renewal_compare(example$renewals, example$quotes, example$channels)
    ok <- x$Status %in% c("Below","Equal","Above")
    z <- x[ok, , drop = FALSE]
    stopifnot(all(is.na(x$RevisedPence[!ok])), all(is.na(x$ReductionPence[!ok])),
              all(z$RevisedPence <= z$ENBPPence), all(z$RevisedPence <= z$ProposedPence),
              all((z$Status == "Above") == (z$ReductionPence > 0)),
              sum(z$ReductionPence) == sum(z$ProposedPence) - sum(z$RevisedPence))
    totals <- data.frame(Cases = nrow(x), Matched = sum(ok), Held = sum(!ok),
        Below = sum(z$Status == "Below"), Equal = sum(z$Status == "Equal"),
        Above = sum(z$Status == "Above"), ProposedGBP = sum(z$ProposedPence)/100,
        RevisedGBP = sum(z$RevisedPence)/100, ReductionGBP = sum(z$ReductionPence)/100)
    list(cases = x, totals = totals)
}

renewal_export <- function(control, folder) {
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    paths <- file.path(folder, paste0("uk_renewal_", names(control), ".csv"))
    for (i in seq_along(paths)) {
        x <- control[[i]]
        utils::write.csv(x, paths[i], row.names = FALSE, na = "NA")
        y <- utils::read.csv(paths[i], check.names = FALSE, na.strings = "NA")
        stopifnot(identical(names(x), names(y)), identical(dim(x), dim(y)),
                  isTRUE(all.equal(x, y, check.attributes = FALSE, tolerance = 1e-10)))
    }
    paths
}
