# Run from the repository root with Rscript --vanilla supplement/test.R.
source("supplement/analysis.R")
x <- data.frame(IDpol=c(1,3,4,9,10,11),Exposure=c(.1,.77,1.2,.6,.6,.25),
                Partition=c("train","test","test","train","test","validation"),
                InTrainingFit=c(TRUE,FALSE,FALSE,FALSE,FALSE,FALSE))
for (v in pricing_predictors()) x[[v]] <- c(1,1,2,1,1,3)
g <- runs(x)
stopifnot(identical(g,c(1L,1L,2L,3L,3L,4L)))
for (v in pricing_predictors()) {
    changed <- x
    changed[[v]][2] <- 0
    stopifnot(runs(changed)[2]==2L)
}
bad <- x
bad$IDpol[2] <- bad$IDpol[1]
stopifnot(inherits(try(runs(bad),silent=TRUE),"try-error"))
z <- audit_years(g,x$Exposure)
stopifnot(all(z$OverOneWithTolerance==c(2,1,1)),
          audit_years(c(1L,1L),c(.5,.5+1e-12))$OverOneWithTolerance[1]==0L)
o <- overlap(x)
stopifnot(o$WithTraining==2,o$WithEligibleTraining==1,o$RunsOverYear==1)
d <- cbind(M0=1:6,M1=c(2,3,1,7,2,3),M2=c(1,4,1,2,4,1),M3=rep(2,6))
a <- gain_table(d,seq_len(nrow(d)),100L)
b <- gain_table(d,g,100L)
c1 <- gain_table(rowsum(d,g,reorder=FALSE),1:4,100L)
stopifnot(all(a$Units==6),all(b$Units==4),identical(b,c1),
          max(abs(a$GainPct-b$GainPct))<1e-10,
          abs(b$GainPct[2]-100*(1-13/18))<1e-10)
cat("Synthetic run, exposure, overlap and paired bootstrap checks passed.\n")
