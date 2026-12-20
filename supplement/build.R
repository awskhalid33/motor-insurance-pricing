# Regenerate aggregate evidence without changing the original pipeline.
source("supplement/analysis.R")
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==1L,args %in% c("build","check"))
path <- "supplement/tables"
x <- targets::tar_read(frequency)[,c("IDpol","Exposure",pricing_predictors())]
tr <- targets::tar_read(training_data)
out <- c(source_review(x,tr,targets::tar_read(policy_split)),
         validation_review(x,tr$eligible,targets::tar_read(validation_data)$eligible,
                           targets::tar_read(validation_scored)))

# Cross-check the results quoted in the accompanying note.
stopifnot(length(out)==10L,all(out$matches$Links==96478L),
          all(out$matches$WithTraining==20213L),
          all(out$exposure$OverOneWithTolerance==c(1319,1217,102)),
          all(out$missing$Missing==c(6301,6232,69)),
          all(out$claim_amounts$Claims==c(2148,3374)),
          all(out$validation$Rows==c(100302,19700,80602,80643)),
          all(out$intervals$Units==rep(c(100302,98037,78864),each=3)),
          abs(out$selection$AUC[2]-.7298923)<1e-6,
          abs(out$selection$BrierSkill[2]-.00580451)<1e-6,
          max(abs(out$validation$M2vsM1-c(2.485354,.861192,2.685944,2.686848)))<1e-5,
          abs(out$without_max$M2vsM1[3]-1.471125)<1e-5,
          abs(out$intervals$LowerPct[5]-.973498)<1e-5,
          all(out$calibration$CappedCostAE>.95 & out$calibration$CappedCostAE<1.05))
stage <- tempfile(tmpdir="supplement")
stopifnot(dir.create(stage))
for (key in names(out)) {
    z <- out[[key]]
    stopifnot(is.data.frame(z),!anyNA(z),nrow(z)<=10,!any(names(z)=="IDpol"))
    write.csv(z,file.path(stage,paste0(key,".csv")),row.names=FALSE)
}
if (args=="build" && !file.exists(path)) {
    stopifnot(file.rename(stage,path))
} else {
    files <- list.files(stage)
    if (!identical(list.files(path),files)) stop("Check the file list. New output in ",stage)
    for (file in files) {
        bytes <- function(d) {
            f <- file.path(d,file)
            readBin(f,"raw",n=file.size(f))
        }
        if (!identical(bytes(path),bytes(stage))) stop("Difference in ",file,". Inspect ",stage)
    }
    unlink(stage,recursive=TRUE)
    cat("Rebuilt tables match the existing ten files byte for byte.\n")
}
print(out$intervals,row.names=FALSE,digits=6)
cat("Ten aggregate tables verified. No tariff fitting or test scoring.\n")
