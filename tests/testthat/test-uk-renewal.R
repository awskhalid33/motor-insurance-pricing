test_that("below, equal and above prices are distinguished to the penny", {
    x <- renewal_control(renewal_example())$cases
    expect_equal(x$Status[1:4], c("Below","Equal","Above","Above"))
    expect_equal(x$ReductionPence[1:4], c(0,0,3500,1))
    expect_equal(x$RevisedPence[1:4], c(48000,50000,50000,50000))
    expect_equal(x$ENBPPence[3], 50000)
})

test_that("the two new business discounts are counted once", {
    a <- renewal_example()
    x <- renewal_control(a)$cases
    expect_equal(x$ENBPPence[5:6], c(48500,56000))
    expect_equal(x$Status[5:6], c("Above","Equal"))
    a$quotes$EligibleDiscountPence[1] <- 50000
    expect_error(renewal_control(a), "Invalid net")
})

test_that("the fallback channel must be uniquely supported", {
    a <- renewal_example()
    x <- renewal_control(a)$cases
    expect_equal(x$Compared[7:8], c("Web","Web"))
    expect_true(all(x$Fallback[7:8]))
    a$channels$NewCustomers[2] <- 430
    u <- renewal_control(a)$cases
    expect_true(all(u$Status[7:8] == "ReviewChannel"))
    expect_true(all(is.na(u$RevisedPence[7:8])))
    expect_equal(u$Status[1:6], x$Status[1:6])
})

test_that("missing, mismatched and duplicate comparators require review", {
    a <- renewal_example()
    x <- renewal_control(a)$cases
    expect_equal(x$Status[9:10], c("ReviewMismatch","ReviewMissing"))
    expect_true(all(is.na(x$ReductionPence[9:10])))
    a$quotes <- rbind(a$quotes, a$quotes[1, ])
    a$quotes$ExcessPence[2] <- 50000
    a$quotes$Risk[4] <- "Other"
    a$quotes$QuoteUTC[5] <- "2026-11-30T09:00:00Z"
    a$quotes$Product[6] <- "Other"
    u <- renewal_control(a)$cases
    expect_equal(u$Status[1], "ReviewAmbiguous")
    expect_true(all(u$Status[c(2,4,5,6)] == "ReviewMismatch"))
    expect_true(all(is.na(u$RevisedPence[c(1,2,4,5,6)])))
})

test_that("the reduction is calculated only for matched renewals", {
    a <- renewal_example()
    z <- renewal_control(a)
    expect_equal(z$totals$Matched, 8)
    expect_equal(z$totals$Held, 2)
    expect_equal(z$totals$Above, 4)
    expect_equal(z$totals$ProposedGBP, 4070.01)
    expect_equal(z$totals$RevisedGBP, 4005)
    expect_equal(z$totals$ReductionGBP, 65.01)
    a$quotes <- a$quotes[rev(seq_len(nrow(a$quotes))), ]
    expect_equal(renewal_control(a), z)
    i <- !is.na(z$cases$RevisedPence)
    a$renewals$ProposedPence[i] <- z$cases$RevisedPence[i]
    expect_equal(renewal_control(a)$totals$Above, 0)
    expect_equal(renewal_control(a)$totals$ReductionGBP, 0)
    folder <- tempfile()
    tryCatch({
        paths <- renewal_export(z, folder)
        expect_true(all(file.exists(paths)))
        expect_equal(length(paths), 2)
    }, finally = unlink(folder, recursive = TRUE))
})

test_that("invalid input cannot be treated as a valid price", {
    a <- renewal_example()
    for (price in c(-1, 0, 100.5, NA_real_, Inf)) {
        a$renewals$ProposedPence[1] <- price
        expect_error(renewal_control(a))
    }
    a <- renewal_example()
    a$renewals$OriginalChannel[1] <- "Wbe"
    expect_error(renewal_control(a), "channel")
    a <- renewal_example()
    a$renewals$Case[1] <- a$renewals$Case[2]
    expect_error(renewal_control(a), "duplicated")
})
