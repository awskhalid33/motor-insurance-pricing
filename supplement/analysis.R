# Supplementary analysis using existing v1.0.0 functions and saved predictions.
source("R/validation.R")
source("R/model_predictors.R")
source("R/selection_bias.R")

capped_ae <- function(prefix) {
    read_result <- function(name) read.csv(paste0("outputs/tables/",prefix,name,".csv"))
    metrics <- read_result("metrics")
    pop <- read_result("population")
    stopifnot(nrow(pop)==1L, identical(metrics$Model,paste0("M",0:3)),
              all(metrics$Policies==pop$Eligible),all(metrics$Claims==pop$SeverityRows),
              length(unique(metrics$Exposure))==1L, length(unique(metrics$RecordedLoss))==1L)
    predicted <- metrics$ExpectedLoss - metrics$Exposure * pop$AnnualAllowance
    # M0 has constant capped severity, so its implied fitted mean is recoverable.
    m0_mean <- predicted[1] / metrics$ExpectedClaims[1]
    observed <- metrics$Claims[1] * metrics$CappedSeverityAE[1] * m0_mean
    stopifnot(all(predicted>0),observed>0,observed<=metrics$RecordedLoss[1],
              abs(m0_mean-1653.5009)<0.001)
    data.frame(Model=metrics$Model, LossAE=metrics$LossAE,
               CappedCostAE=observed/predicted,
               ComponentProduct=metrics$FrequencyAE*metrics$CappedSeverityAE)
}

# Adjacent means consecutive in the chosen ordering, even across ID gaps.
# A run is a diagnostic grouping. It does not identify people or contracts.
runs <- function(x) {
    n <- nrow(x)
    stopifnot(n>1L, !anyNA(x), !anyDuplicated(x$IDpol))
    equal <- rep(TRUE,n-1L)
    stopifnot(all(pricing_predictors() %in% names(x)))
    for (v in pricing_predictors()) {
        a <- x[[v]]
        equal <- equal & (a[-1L]==a[-n])
    }
    cumsum(c(TRUE,!equal))
}

overlap <- function(x) {
    group <- runs(x)
    count <- tabulate(group)
    multi <- count>1L
    total <- as.numeric(rowsum(x$Exposure,group,reorder=FALSE))
    is_test <- x$Partition=="test"
    is_train <- x$Partition=="train"
    any_train <- tabulate(group[is_train],nbins=length(count))>0L
    any_fit <- tabulate(group[x$InTrainingFit],nbins=length(count))>0L
    hits <- sum(is_test & any_train[group])
    data.frame(Links=sum(count-1L),MultiRuns=sum(multi),RowsInRuns=sum(count[multi]),
               RunsOverYear=sum(multi & total>1+1e-9),
               TestRows=sum(is_test),WithTraining=hits,
               PctWithTraining=100*hits/sum(is_test),
               WithEligibleTraining=sum(is_test & any_fit[group]))
}

source_review <- function(x,tr,assignment){
    stopifnot(nrow(x)==678013L, !anyDuplicated(assignment$IDpol),
              setequal(x$IDpol,assignment$IDpol),is.numeric(x$IDpol),
              setequal(tr$policies$IDpol,assignment$IDpol[assignment$Partition=="train"]),
              nrow(tr$eligible)==468308L,nrow(tr$severity)==18639L)
    x$Partition <- assignment$Partition[match(x$IDpol,assignment$IDpol)]
    x$InTrainingFit <- x$IDpol %in% tr$eligible$IDpol
    stopifnot(sum(x$Partition=="test")==101702L,all(x$Exposure>0))
    raw <- overlap(x)
    x <- x[order(x$IDpol),]
    links <- rbind(FileOrder=raw,NumericID=overlap(x))
    # Context only. Shuffling preserves exact profiles and coarse local mix.
    set.seed(42)
    block <- (seq_len(nrow(x))-1L) %/% 1000L
    sims <- replicate(10L, {
        j <- order(block,runif(nrow(x)))
        sum(diff(runs(x[j,]))==0L)
    })

    p <- tr$policies[tr$policies$ClaimNb>0,]
    stopifnot(nrow(p)==23851L, all(p$Partition=="train"),sum(p$RecordedCount==0)==6301L)
    parts <- list(All=p, LowID=p[p$IDpol<=24800,], HigherID=p[p$IDpol>24800,])
    missing <- do.call(rbind,lapply(parts,function(d){
        miss <- d$RecordedCount==0
        data.frame(Claimants=nrow(d),Missing=sum(miss),MissingPct=100*mean(miss))
    }))
    ref <- read.csv("outputs/tables/selection_diagnostic_overall.csv")
    base <- severity_availability_diagnostic(p)$overall
    stopifnot(isTRUE(all.equal(base,ref,tolerance=1e-8,check.attributes=FALSE)))
    selection <- rbind(Original=base,Above24800=severity_availability_diagnostic(parts$HigherID)$overall)

    y <- tr$severity$ClaimAmount
    stopifnot(all(is.finite(y)),all(y>0))
    value <- c(1128.12,1204)
    n <- vapply(value,function(z) sum(abs(y-z)<1e-7),integer(1))
    mass <- data.frame(EUR=value,Claims=n,Percent=100*n/length(y))
    calibration <- rbind(data.frame(Sample="Validation",capped_ae("validation_")),
                         data.frame(Sample="Final test",capped_ae("final_test/")))
    list(matches=label_rows(links),shuffles=data.frame(Shuffle=seq_along(sims),Links=sims),
         missing=label_rows(missing),selection=label_rows(selection),
         claim_amounts=mass,calibration=calibration)
}

audit_years <- function(g,e) {
    sizes <- tabulate(g)
    years <- as.numeric(rowsum(e,g,reorder=FALSE))
    stopifnot(length(years)==length(sizes),abs(sum(years)-sum(e))<1e-5)
    z <- lapply(list(All=sizes>0,Single=sizes==1,Multiple=sizes>1),function(i)
        data.frame(Groups=sum(i),Records=sum(sizes[i]),StrictOverOne=sum(years[i]>1),
                   WithinRoundingAboveOne=sum(years[i]>1 & years[i]<=1+1e-9),
                   OverOneWithTolerance=sum(years[i]>1+1e-9)))
    do.call(rbind,z)
}

gain_table <- function(d,unit,draws=2000L,seed=42L) {
    stopifnot(length(unit)==nrow(d), !anyNA(unit))
    z <- rowsum(d,unit,reorder=FALSE)
    stopifnot(isTRUE(all.equal(colSums(z),colSums(d),tolerance=1e-10)))
    sim <- validation_draws(z,draws,seed)
    a <- c("M0","M1","M1")
    b <- c("M1","M2","M3")
    do.call(rbind,lapply(seq_along(a),function(i){
        ref <- a[i]
        alt <- b[i]
        stopifnot(all(sim[,ref]>0))
        ci <- validation_ci(100*(1-sim[,alt]/sim[,ref]),.95)
        data.frame(Reference=ref,Challenger=alt,Units=nrow(z),
                   GainPct=100*(1-sum(d[,alt])/sum(d[,ref])),
                   LowerPct=ci[1],UpperPct=ci[2])
    }))
}

validation_review <- function(x,tr,p,score) {
    x <- x[order(x$IDpol),]
    stopifnot(all(diff(x$IDpol)>0))
    published <- read.csv("outputs/tables/validation_comparisons.csv")
    stopifnot(nrow(x)==678013L,nrow(tr)==468308L,nrow(p)==100302L,
              !anyDuplicated(p$IDpol),!anyDuplicated(tr$IDpol),
              !any(p$IDpol %in% tr$IDpol),
              all(p$Partition=="validation"),all(tr$Partition=="train"),
              all(p$ModelEligible),all(tr$ModelEligible))
    j <- match(p$IDpol,x$IDpol)
    k <- match(tr$IDpol,x$IDpol)
    stopifnot(!anyNA(j),!anyNA(k),all(p$Exposure==x$Exposure[j]),
              nrow(score$data)==nrow(p),all(score$data$Exposure==p$Exposure),
              all(score$data$Claims==p$ModelCount),all(score$data$Loss==p$ModelLoss),
              all(score$data$VehicleBrand==as.character(p$VehBrand)),
              identical(colnames(score$cost),paste0("M",0:3)))
    g <- runs(x)
    counts <- tabulate(g)
    years <- as.numeric(rowsum(x$Exposure,g,reorder=FALSE))
    stopifnot(sum(counts>1)==85317L,sum(counts[counts>1])==181795L)
    exposure <- audit_years(g,x$Exposure)
    # Membership in a matching run is a proxy, not proof of common identity.
    unit <- g[j]
    shared <- unit %in% g[k]
    stopifnot(any(shared),any(!shared))
    d <- vapply(as.data.frame(score$cost),function(cost)
        validation_contributions(p$ModelLoss,p$Exposure,cost),numeric(nrow(p)))
    stopifnot(all(abs(colSums(d)/sum(p$Exposure)-score$metrics$TweedieDeviance)<1e-7))
    groups <- list(All=rep(TRUE,nrow(p)),Shared=shared,NoShared=!shared,
                   NoSharedShortRun=!(shared & years[unit]<=1+1e-9))
    show <- function(i,values) {
        e <- sum(p$Exposure[i])
        v <- colSums(values[i,,drop=FALSE])/e
        ne <- tabulate(unit[i])
        data.frame(Rows=sum(i),Years=e,Claims=sum(p$ModelCount[i]),
                   ObservedEUR=sum(p$ModelLoss[i]),MaxClaimEUR=sum(score$data$Largest[i]),
                   RepeatedGroups=sum(ne>1),RepeatedRows=sum(ne[ne>1]),
                   M1vsM0=100*(1-v[[2]]/v[[1]]),M2vsM1=100*(1-v[[3]]/v[[2]]),
                   M3vsM1=100*(1-v[[4]]/v[[2]]))
    }
    totals <- do.call(rbind,lapply(groups,show,values=d))
    names(totals)[names(totals)=="MaxClaimEUR"] <- "PortfolioMaxIncludedEUR"
    cols <- c("Rows","Years","Claims","ObservedEUR")
    for (key in cols) stopifnot(abs(totals[1,key]-sum(totals[2:3,key]))<1e-5)
    totals$RowPct <- 100*totals$Rows/totals$Rows[1]
    totals$ExposurePct <- 100*totals$Years/totals$Years[1]
    totals$LossPct <- 100*totals$ObservedEUR/totals$ObservedEUR[1]
    full <- gain_table(d,seq_len(nrow(d)))
    key <- function(z) paste(z$Reference,z$Challenger)
    ref <- published[match(key(full),key(published)),]
    for (field in c("GainPct","LowerPct","UpperPct"))
        stopifnot(max(abs(full[[field]]-ref[[field]]))<1e-7)
    by_run <- gain_table(d,unit)
    filtered <- gain_table(d[!shared,,drop=FALSE],unit[!shared])
    intervals <- rbind(data.frame(Sample="All",Unit="Record",full),
                data.frame(Sample="All",Unit="Run",by_run),
                data.frame(Sample="NoShared",Unit="Run",filtered))
    stopifnot(sum(score$data$Largest>0)==1L)
    d <- vapply(as.data.frame(score$cost),function(cost)
        validation_contributions(pmax(0,p$ModelLoss-score$data$Largest),p$Exposure,cost),
        numeric(nrow(p)))
    stress <- do.call(rbind,lapply(groups,show,values=d))[,c("M1vsM0","M2vsM1","M3vsM1")]
    stopifnot(max(abs(unlist(stress[1,])-ref$GainWithoutLargestPct))<1e-7)
    stopifnot(max(abs(full$GainPct-by_run$GainPct))<1e-9,
              max(abs(filtered$GainPct-unlist(totals["NoShared",names(stress)])))<1e-8)
    list(exposure=label_rows(exposure),validation=label_rows(totals),
         intervals=intervals,without_max=label_rows(stress))
}

label_rows <- function(z) data.frame(Group=rownames(z),z,row.names=NULL)
