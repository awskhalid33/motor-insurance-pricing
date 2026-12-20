# M1 in-sample severity diagnostics. Run from the project root.
amount_group <- function(y, cap) {
    stopifnot(all(is.finite(y)),all(y>0),length(cap)==1L,is.finite(cap),cap>1204)
    z <- rep("Other",length(y))
    z[abs(y-1128.12)<1e-7] <- "1128.12"
    z[abs(y-1204)<1e-7] <- "1204"
    z[y>=cap] <- "At or above cap"
    factor(z,levels=c("Other","1128.12","1204","At or above cap"))
}

gamma_residual <- function(y,mu) {
    stopifnot(length(y)==length(mu),all(is.finite(c(y,mu))),all(y>0),all(mu>0))
    t <- (y-mu)/mu
    sign(t)*sqrt(2*pmax(0,t-log1p(t)))
}

analyse_amounts <- function(y,mu,cap,age,vehicle) {
    g <- amount_group(y,cap)
    z <- pmin(y,cap)
    r <- gamma_residual(z,mu)
    stopifnot(!anyNA(c(age,vehicle)),length(age)==length(y),length(vehicle)==length(y))
    by_group <- function(k) do.call(rbind,lapply(split(seq_along(y),k,drop=TRUE),function(i)
        data.frame(Claims=length(i),ClaimPct=100*length(i)/length(y),
                   RawLossPct=100*sum(y[i])/sum(y),CappedLossPct=100*sum(z[i])/sum(z),
                   MeanFitted=mean(mu[i]),MeanResidual=mean(r[i]),
                   DeviancePct=100*sum(r[i]^2)/sum(r^2))))
    totals <- by_group(g)
    bands <- function(k,label) do.call(rbind,lapply(split(seq_along(y),k,drop=TRUE),function(i)
        data.frame(Factor=label,Level=as.character(k[i[1]]),Claims=length(i),
                   Pct1128=100*mean(g[i]=="1128.12"),Pct1204=100*mean(g[i]=="1204"),
                   BothAmountsPct=100*mean(g[i] %in% c("1128.12","1204")),
                   MeanCapped=mean(z[i]),MeanFitted=mean(mu[i]),
                   CappedSeverityAE=sum(z[i])/sum(mu[i]))))
    segments <- rbind(bands(age,"Driver age"),bands(vehicle,"Vehicle age"))
    stopifnot(sum(totals$Claims)==length(y),abs(sum(totals$DeviancePct)-100)<1e-7,
              all(tapply(segments$Claims,segments$Factor,sum)==length(y)))
    list(totals=totals,segments=segments,g=g,r=r)
}

severity_plot <- function(y,mu,cap,ans,path) {
    png(path,width=2100,height=1180,res=165,bg="white")
    on.exit(dev.off())
    ink <- "#23323B"
    cols <- c("#657683","#862E46","#245C81","#AA731F")
    par(mfrow=c(1,2),mar=c(4.4,4.6,3,1),oma=c(4.2,1,4.5,1),
        col.axis=ink,col.lab=ink,fg=ink,las=1,cex.axis=.86,bty="l")
    plot(ecdf(y),xlim=c(900,1450),ylim=c(0,1),verticals=TRUE,do.points=FALSE,
         col=cols[1],lwd=1.8,main="",xlab="Recorded amount (EUR)",ylab="",yaxt="n",col.01line=NA)
    axis(2,at=seq(0,1,.2),labels=paste0(seq(0,100,20),"%"))
    title("Cumulative share of claims",adj=0,cex.main=1.03)
    for(i in 1:2) {
        a <- c(1128.12,1204)[i]
        lo <- mean(y<a-1e-7)
        hi <- mean(y<=a+1e-7)
        segments(a,lo,a,hi,col=cols[i+1],lwd=4)
        text(a,(lo+hi)/2,sprintf("+%.1f pp",100*(hi-lo)),pos=c(2,4)[i],
             col=cols[i+1],font=2,cex=.86)
    }
    legend("topleft",legend=c("EUR 1,128.12","EUR 1,204.00"),col=cols[2:3],lwd=3,bty="n",cex=.85)
    plot(mu,ans$r,type="n",xlab="Fitted capped severity (EUR)",ylab="")
    title("Gamma deviance residuals",adj=0,cex.main=1.03)
    abline(h=0,lty=3,col=ink)
    for (i in c(1,4,2,3)) {
        j <- as.integer(ans$g)==i
        points(mu[j],ans$r[j],pch=16,cex=.43,col=adjustcolor(cols[i],if(i==1).17 else .72))
    }
    legend("topright",legend=c("Other claims","EUR 1,128.12","EUR 1,204.00","At or above cap"),
           pch=16,col=cols,bty="n",cex=.78)
    mtext("Claim amounts and fitted severity",3,outer=TRUE,adj=0,line=1.5,font=2,cex=1.35,col=ink)
    mtext(sprintf("M1 training sample | %s recorded claims | Individual cap EUR %s",
          format(length(y),big.mark=","),format(round(cap,2),big.mark=",",nsmall=2)),
          3,outer=TRUE,adj=0,line=.1,cex=.85,col=ink)
    mtext("The left panel shows a selected range of the original amounts. The jumps are measured in percentage points (pp).",
          1,outer=TRUE,adj=0,line=1,cex=.79,col=ink)
    mtext("The right panel uses all capped observations. A fixed observed amount traces a curve as fitted severity varies.",
          1,outer=TRUE,adj=0,line=2.4,cex=.79,col=ink)
}

repeated <- function(y) {
    v <- sort(unique(y))
    n <- tabulate(match(y,v),nbins=length(v))
    i <- which(n>=max(2,ceiling(.005*length(y))))
    data.frame(AmountEUR=v[i],Claims=n[i],ClaimPct=100*n[i]/length(y))
}

save_review <- function(y,mu,cap,ans,mode,root="supplement/severity") {
    out <- file.path(root,"results")
    tmp <- tempfile("severity-",tmpdir=root)
    stopifnot(dir.create(tmp))
    on.exit(unlink(tmp,recursive=TRUE))
    amounts <- repeated(y)
    print(amounts,row.names=FALSE)
    groups <- data.frame(Group=rownames(ans$totals),ans$totals,row.names=NULL)
    tables <- list(groups=groups,bands=ans$segments,amounts=amounts)
    for (nm in names(tables))
        write.csv(tables[[nm]],file.path(tmp,paste0(nm,".csv")),row.names=FALSE)
    chart <- "severity.png"
    severity_plot(y,mu,cap,ans,file.path(tmp,chart))
    if (mode=="build" && !file.exists(out)) {
        stopifnot(file.rename(tmp,out))
        cat("Created",out,"\n")
    } else {
        for (f in paste0(names(tables),".csv")) {
            bytes <- function(d) {
                p <- file.path(d,f)
                readBin(p,"raw",n=file.size(p))
            }
            if (!identical(bytes(tmp),bytes(out))) stop("Difference in ",f)
        }
        stopifnot(isTRUE(file.size(file.path(out,chart))>0))
        cat("Three CSVs match byte for byte. Stored figure present. PNG bytes not compared.\n")
    }
}

main <- function(){
    mode <- match.arg(commandArgs(TRUE),c("build","check","test"))
    if(mode=="test"){
        y <- c(500,1128.12,1128.12,1204,1500,3000)
        mu <- rep(1500,6)
        a <- analyse_amounts(y,mu,2000,rep(1:2,3),rep(1:3,2))
        stopifnot(identical(repeated(y)$AmountEUR,1128.12),
                  all(a$totals$Claims==c(2,2,1,1)),a$r[5]==0,
                  max(abs(a$r^2 - Gamma()$dev.resids(pmin(y,2000),mu,1)))<1e-10)
        d <- tempfile()
        dir.create(d)
        on.exit(unlink(d,recursive=TRUE))
        save_review(y,mu,2000,a,"build",d)
        save_review(y,mu,2000,a,"check",d)
        cat("Synthetic severity tests passed.\n")
        return(invisible(NULL))
    }
    for(f in list.files("R",pattern="[.]R$",full.names=TRUE)) source(f)
    tr <- targets::tar_read(training_data)
    p <- tr$eligible
    s <- tr$severity
    j <- validation_owners(p,s,"train")
    setup <- targets::tar_read(validation_setup)
    cap <- setup$cap
    stopifnot(isTRUE(setup$verified),nrow(s)==18639L,nrow(p)==468308L)
    x <- validation_features(p)
    fit <- predict_actuarial_tariff(targets::tar_read(actuarial_tariff),x,"constant")
    fit <- validation_align(fit,x,setup$allowance)
    mu <- fit$MeanSeverity[j]
    y <- s$ClaimAmount
    bands <- initial_rating_groups(x)
    ans <- analyse_amounts(y,mu,cap,bands$DriverAge[j],bands$VehicleAge[j])
    ref <- subset(setup$metrics,Model=="M1")
    stopifnot(nrow(ref)==1L,abs(mean(ans$r^2)-ref$SeverityDeviance)<1e-7,
              abs(sum(pmin(y,cap))/sum(mu)-ref$CappedSeverityAE)<1e-7,
              ans$totals["1128.12","Claims"]==2148,ans$totals["1204","Claims"]==3374)
    print(ans$totals,digits=6)
    print(ans$segments,row.names=FALSE,digits=6)
    cat("Mean squared deviance residual:",mean(ans$r^2),"\n")
    save_review(y,mu,cap,ans,mode)
}
if(sys.nframe()==0L) main()
