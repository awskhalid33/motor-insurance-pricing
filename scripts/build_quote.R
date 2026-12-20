# Generate a portable illustration from a fixed grid of synthetic profiles.
quote_grid <- function(){
    choices <- list(DrivAge=c(21,24,25,32,40,55,65,72), BonusMalus=c(50,65,85,100,120),
                    VehAge=c(1,5,12),VehPower=c(5,7,9,11),VehGas=c("Regular","Diesel"),
                    VehBrand=c("B1","B12"),Location=c("A","C","E"))
    x <- expand.grid(choices, KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)
    i <- match(x$Location,choices$Location)
    x$Area <- x$Location
    x$Location <- NULL
    x$Density <- c(30,350,3500)[i]
    x$Region <- "R24"
    x$IDpol <- seq_len(nrow(x))
    x$Exposure <- 1
    stopifnot(nrow(x)==5760L,!anyDuplicated(x[pricing_predictors()]))
    list(x=x,choices=choices)
}

quote_payload <- function(grid, pred, terms, setup) {
    scores <- pred$scores
    stopifnot(identical(names(scores),paste0("M",0:3)),
              all(as.matrix(pred$fallback[,-1,drop=FALSE])==0),
              all(abs(c(terms$fixed,terms$commission,terms$variable,terms$margin,terms$denominator)-
                      c(30,.1,.05,.05,.8))<1e-10))
    out <- lapply(scores,function(s){
        stopifnot(identical(as.numeric(s$IDpol),as.numeric(grid$x$IDpol)),
                  all(s$Exposure==1),all(s$AnnualFrequency>0),all(s$MeanSeverity>0))
        premium <- commercial_quote(s$AnnualRiskCost,terms)
        check <- (s$AnnualFrequency*s$MeanSeverity + setup$allowance + 30)/.8
        stopifnot(all(is.finite(premium)),max(abs(check-premium))<.0001)
        unname(cbind(s$AnnualFrequency,s$MeanSeverity,premium))
    })
    stopifnot(max(abs(out$M1[,2]-out$M3[,2]))<.001)
    list(options=grid$choices,loading=setup$allowance,cap=setup$cap,
         terms=terms,models=out)
}

build_quote <- function() {
    source("scripts/freeze_test_plan.R",local=TRUE)
    freeze_main("verify")
    for (p in list.files("R",pattern="[.]R$",full.names=TRUE)) source(p,local=globalenv())
    setup <- targets::tar_read(validation_setup)
    stopifnot(isTRUE(setup$verified))
    terms <- targets::tar_read(commercial_assumptions)
    grid <- quote_grid()
    pred <- validation_predict(grid$x,targets::tar_read(reference_tariff),
        targets::tar_read(actuarial_tariff),targets::tar_read(m2_tariff),
        targets::tar_read(m3_tariff),setup$allowance)
    payload <- quote_payload(grid,pred,terms,setup)
    html <- readLines("quote/template.html",encoding="UTF-8")
    stopifnot(sum(html=="QUOTE_DATA")==1L)
    json <- as.character(jsonlite::toJSON(payload,auto_unbox=TRUE,digits=NA))
    stopifnot(!grepl("<",json,fixed=TRUE))
    back <- jsonlite::fromJSON(json)
    for (name in names(payload$models)){
        z <- back$models[[name]]
        stopifnot(identical(dim(z),c(5760L,3L)),max(abs(z-payload$models[[name]]))<1e-6,
                  max(abs(z[,3]-(z[,1]*z[,2]+back$loading+30)/.8))<.0001)
    }
    html[html=="QUOTE_DATA"] <- json
    temp <- tempfile(tmpdir="quote")
    on.exit(unlink(temp))
    writeLines(enc2utf8(html),temp,useBytes=TRUE)
    stopifnot(identical(readLines(temp,encoding="UTF-8"),html),
              file.rename(temp,"quote/index.html"))
    cat("Verified 5,760 synthetic profiles across four tariffs. No substitutions.\n")
    cat("Annual EUR premiums at age 40, bonus-malus 65, vehicle age 5, power 7, Regular, B1, area C\n")
    i <- with(grid$x,which(DrivAge==40 & BonusMalus==65 & VehAge==5 & VehPower==7 &
                            VehGas=="Regular" & VehBrand=="B1" & Area=="C"))
    print(round(vapply(payload$models,function(m)m[i,3],numeric(1)),2))
    cat("Created quote/index.html. No validation or test policies exported.\n")
}
if (sys.nframe()==0L) build_quote()
