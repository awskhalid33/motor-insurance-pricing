# Check committed validation aggregates without a local model store.
folder <- "supplement/ranking/results"
get_table <- function(n) read.csv(file.path(folder,paste0(n,".csv")),stringsAsFactors=FALSE)
s <- get_table("segments")
o <- get_table("overlap")
g <- get_table("gini")
cvs <- get_table("curves")
stopifnot(nrow(s)==44,nrow(o)==16,nrow(g)==8,nrow(cvs)==808,
          file.info(file.path(folder,"concentration.svg"))$size>1000,
          !anyNA(s), !anyNA(o), !anyNA(g), !anyNA(cvs))
near <- function(x,y,tol=1e-6) stopifnot(length(x)==length(y),all(abs(x-y)<tol))
measures <- c("Records","Exposure","Claims","LossEUR","PortfolioMaxEUR","ExpectedLossEUR",
              "ExpectedClaims","NeutralEUR","UnscaledEUR")
totals <- function(x) colSums(x[,measures])
allrows <- rbind(s,o)
stopifnot(!anyDuplicated(allrows[c("Model","Factor","Level")]))
near(allrows$LossAE,allrows$LossEUR/allrows$ExpectedLossEUR)
near(allrows$LossAEWithoutMax,(allrows$LossEUR-allrows$PortfolioMaxEUR)/allrows$ExpectedLossEUR)
near(allrows$NeutralLR,100*allrows$LossEUR/allrows$NeutralEUR)
near(g$Normalised,g$Gini/g$Ideal)
# The original build reconciles grouped sums within 1e-5 EUR.
# Keep counts exact and expose the largest monetary residual for every split.
compare_totals <- function(x,y,split) {
    stopifnot(identical(names(x),measures),identical(names(y),measures))
    money <- endsWith(measures,"EUR")
    limit <- ifelse(money,1e-5,1e-6)
    limit[measures %in% c("Records","Claims")] <- 0
    delta <- x-y
    bad <- !is.finite(delta) | abs(delta)>limit
    j <- which(money)[which.max(abs(delta[money]))]
    if (any(bad)) {
        print(data.frame(Model=model,Split=split,Field=measures[bad],
            GroupSum=x[bad],Reference=y[bad],Difference=delta[bad],
            Tolerance=limit[bad]),digits=16,row.names=FALSE)
        stop("Totals differ. Preserve the original tables for investigation.",call.=FALSE)
    }
    cat(sprintf("%s %-16s largest EUR difference %.10g (%s)\n",
                model, split, abs(delta[j]), measures[j]))
}
for (model in paste0("M",0:3)) {
    a <- s[s$Model==model,]
    b <- o[o$Model==model,]
    book <- totals(a[a$Factor=="Portfolio",])
    near(book[c("Records","Claims","LossEUR","NeutralEUR")],c(100302,3880,10458756.61,13031993.38),0.01)
    compare_totals(totals(b),book,"Overlap")
    for (f in c("DriverAge","BonusMalus")) compare_totals(totals(a[a$Factor==f,]),book,f)
    compare_totals(totals(b[b$Level %in% c("Both","Under 25 only"),]),totals(a[a$Level=="Under 25",]),"Under 25")
    compare_totals(totals(b[b$Level %in% c("Both","BM 100 only"),]),totals(a[a$Level=="100",]),"BM 100")
    for (basis in c("Recorded","WithoutMax")) {
        z <- cvs[cvs$Model==model & cvs$Basis==basis,]
        near(z$ExposurePct,0:100)
        near(z$LossPct[c(1,101)],c(0,100))
        stopifnot(all(diff(z$LossPct)>= -1e-8))
        near(100-z$LossPct[91],g$Top10LossPct[g$Basis==basis & g$Model==model])
    }
}
j <- match(paste(rep(c("Recorded","WithoutMax"),each=4),paste0("M",0:3)),paste(g$Basis,g$Model))
near(g$Gini[j],c(.31812,.45342,.49831,.46454,.21771,.37649,.42293,.38626),.00001)
both <- subset(o,Level=="Both" & Model=="M2")
near(c(both$Records,both$Claims,both$LossEUR,both$PortfolioMaxEUR),c(1038,96,2900393.11,1403057.4))
cat("Validation ranking, segment totals and overlap reconciled.\n")
