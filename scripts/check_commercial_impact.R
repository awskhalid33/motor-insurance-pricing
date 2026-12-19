z <- targets::tar_read(commercial_validation_impact)
files <- c(targets::tar_read(commercial_impact_tables), targets::tar_read(commercial_review_figure))
lift <- targets::tar_read(validation_double_lift)
x <- z$neutral_transfers
m <- z$margin_influence
stopifnot(length(files) == 3L, all(file.exists(files)), all(file.size(files) > 0),
          nrow(x) == 5, nrow(m) == 4, all(x$Beyond25 <= x$Beyond10),
          all(x$Beyond10 <= x$Policies),
          all(abs(x$IncreasesEUR - x$DecreasesEUR) < .01),
          all(abs(m$WithoutMaxEUR - m$ResultEUR - m$LargestClaimEUR) < .01),
          sum(lift$Policies) == 100302, all(x$Policies == sum(lift$Policies)))
# Counts recovered from the original validation percentages.
stopifnot(all(x$Reference == c("M0","M0","M0","M1","M1")),
          all(x$Challenger == c("M1","M2","M3","M2","M3")),
          all(x$Beyond10 == c(74673,74684,75606,51130,14333)),
          all(x$Beyond25 == c(35173,34838,34664,14537,2661)),
          max(abs(m$WithoutMaxMarginPct - c(3.30128,3.36695,2.91451,3.33135))) < .0001)
cat("\n1. Commercial margins with premiums and expenses fixed\n\n")
print(m, row.names = FALSE, digits = 8)
cat("\n2. Neutral premium transfers and policy counts\n\n")
print(x, row.names = FALSE, digits = 8)
cat("\n3. Lowest and highest M3 to M1 risk cost ratios\n\n")
print(lift[c(1,nrow(lift)), ], row.names = FALSE, digits = 7)
cat("\nVerified files\n")
print(files)
cat("\nAll recorded claims remain in the primary comparison.\n")
