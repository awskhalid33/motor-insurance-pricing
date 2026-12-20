source("scripts/build_quote.R")
source("scripts/freeze_test_plan.R")
freeze_main("verify")
for (p in list.files("R",pattern="[.]R$",full.names=TRUE)) source(p)
setup <- targets::tar_read(validation_setup)
terms <- targets::tar_read(commercial_assumptions)
stopifnot(isTRUE(setup$verified))
grid <- quote_grid()
page <- readLines("quote/index.html",encoding="UTF-8")
template <- readLines("quote/template.html",encoding="UTF-8")
k <- which(template=="QUOTE_DATA")
stopifnot(length(k)==1L,identical(page[-k],template[-k]))
payload <- jsonlite::fromJSON(page[k])
stopifnot(identical(names(payload),c("options","loading","cap","terms","models")),
          identical(names(payload$models),paste0("M",0:3)),
          isTRUE(all.equal(payload$options,grid$choices)),
          isTRUE(all.equal(payload$terms,terms)),
          abs(payload$loading-setup$allowance)<1e-8,abs(payload$cap-setup$cap)<1e-7)
# Score the synthetic profiles in reverse order to check row alignment.
x <- grid$x[rev(seq_len(nrow(grid$x))),]
z <- validation_predict(x,targets::tar_read(reference_tariff),
    targets::tar_read(actuarial_tariff),targets::tar_read(m2_tariff),
    targets::tar_read(m3_tariff),setup$allowance)
for (id in names(payload$models)) {
    s <- z$scores[[id]]
    m <- payload$models[[id]]
    stopifnot(identical(dim(m),c(5760L,3L)))
    m <- m[match(s$IDpol,grid$x$IDpol),]
    diff <- abs(m[,3]-commercial_quote(s$AnnualRiskCost,terms))
    stopifnot(max(diff)<1e-5,max(abs(m[,1]-s$AnnualFrequency))<1e-8,
              max(abs(m[,2]-s$MeanSeverity))<1e-5)
    cat(id, nrow(m), "profiles verified. Maximum premium difference in EUR",
        format(max(diff),digits=4), "\n")
}
cat("Offline comparison verified against all four saved tariffs.\n")
