r <- targets::tar_read(commercial_validation)
paths <- targets::tar_read(commercial_validation_tables)
v <- targets::tar_read(validation_scored)
p <- r$portfolio
m <- subset(r$movements, Factor == "Portfolio")
n <- subset(m, Basis == "Neutral")
stopifnot(nrow(p) == 4L, nrow(m) == 10L, nrow(n) == 5L, nrow(r$stress) == 12L,
          length(paths) == 4L, all(file.exists(paths)), all(p$Policies == nrow(v$data)),
          all(abs(n$BookChangePct) < 1e-8),
          all(abs(r$stress$RestoreOriginalLRPct - r$stress$InflationPct) < 1e-8),
          all(abs(m$DownOver10Pct + m$Within10Pct + m$UpOver10Pct - 100) < 1e-8))
stopifnot(max(abs(p$EarnedEUR - p$ExpectedLossEUR - p$FixedExpenseEUR -
    p$CommissionEUR - p$VariableExpenseEUR - p$TargetProfitEUR)) < 1e-5)
show <- function(title, x) {
    cat("\n", title, "\n\n", sep = "")
    print(x, row.names = FALSE, digits = 7)
}
show("1. Unscaled annual and earned premiums in EUR", p)
show("2. Multipliers estimated on validation", r$factors)
show("3. Percentage of policies moving beyond each threshold",
     m[c("Reference","Challenger","Basis","BookChangePct","DownOver25Pct",
         "DownOver10Pct","Within10Pct","UpOver10Pct","UpOver25Pct")])
show("4. Neutral M2 relative to M0 by age and power",
     subset(r$movements, Reference == "M0" & Challenger == "M2" &
            Basis == "Neutral" & Factor != "Portfolio",
            select = c(Factor, Level, Policies, BookChangePct, DownOver25Pct,
                       UpOver25Pct, ReferenceLossRatioPct, ChallengerLossRatioPct)))
show("5. Claims stresses at fixed premiums", r$stress)
cat("\nVerified aggregate tables\n")
print(paths)
cat("\nCommercial validation checks passed. All tariffs remain illustrative.\n")
