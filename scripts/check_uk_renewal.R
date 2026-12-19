z <- targets::tar_read(uk_renewal_control)
paths <- targets::tar_read(uk_renewal_tables)
x <- z$cases
s <- z$totals
ok <- x$Status %in% c("Above","Equal","Below")
stopifnot(length(paths) == 2L, all(file.exists(paths)), all(file.size(paths) > 0),
          identical(x$Case, sprintf("UK%02d",1:10)), sum(ok) == 8,
          identical(x$Case[x$Status == "Above"], c("UK03","UK04","UK05","UK07")),
          all(is.na(x$RevisedPence[!ok])), all(is.na(x$ReductionPence[!ok])),
          all(x$RevisedPence[ok] == pmin(x$ProposedPence[ok], x$ENBPPence[ok])),
          sum(x$ReductionPence[ok]) == 6501,
          s$Cases == 10, s$Matched == 8, s$Held == 2,
          s$Below == 2, s$Equal == 2, s$Above == 4,
          s$ProposedGBP == 4070.01, s$RevisedGBP == 4005, s$ReductionGBP == 65.01)
gbp <- function(p) ifelse(is.na(p), "Held", sprintf("%.2f",p/100))
cat("\n1. Synthetic UK motor renewals in GBP\n\n")
print(data.frame(x[c("Case","Original","Compared","Status")],
                 Proposed = gbp(x$ProposedPence), ENBP = gbp(x$ENBPPence),
                 Revised = gbp(x$RevisedPence), Reduction = gbp(x$ReductionPence)),
      row.names = FALSE)
cat("\n2. Counts and matched premium totals\n\n")
print(s, row.names = FALSE)
print(paths)
cat("\nSynthetic controls verified. Held cases have no automatic price.\n")
