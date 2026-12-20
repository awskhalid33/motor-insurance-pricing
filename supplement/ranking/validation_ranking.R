# Exploratory diagnostics on existing validation predictions. No test inputs.
curve_data <- function(score, e, loss) {
    stopifnot(length(score) == length(e), length(e) == length(loss),
              all(is.finite(c(score,e,loss))), all(e > 0), all(loss >= 0), sum(loss) > 0)
    i <- order(score)
    group <- cumsum(c(TRUE, diff(score[i]) != 0))
    z <- rowsum(cbind(e[i], loss[i]), group, reorder = FALSE)
    x <- c(0, cumsum(z[,1])/sum(z[,1]))
    y <- c(0, cumsum(z[,2])/sum(z[,2]))
    list(x=x, y=y, gini=1-sum(diff(x)*(head(y,-1)+tail(y,-1))))
}

segments <- function(d, bm, cost, expected) {
    e <- d$Exposure
    y <- d$Loss
    stopifnot(nrow(d)==length(bm), nrow(cost)==nrow(d), identical(dim(cost),dim(expected)),
              identical(colnames(cost),colnames(expected)), all(is.finite(c(e,y,cost,expected,bm))),
              all(cost>0),all(expected>0),all(e>0),all(y>=0), !anyNA(d),
              all(d$Largest>=0),all(d$Largest<=y+1e-6),sum(d$Largest>0)==1)
    premium <- (cost+30)*e/0.8
    mult <- colSums(premium)[1]/colSums(premium)
    neutral <- sweep(premium,2,mult,"*")
    stopifnot(max(abs(colSums(neutral)-sum(premium[,1])))<1e-5)
    joint <- ifelse(d$DriverAge=="Under 25",
        ifelse(bm==100,"Both","Under 25 only"),
        ifelse(bm==100,"BM 100 only","Neither"))
    groups <- list(Overlap=joint,Portfolio=rep("All",nrow(d)),DriverAge=d$DriverAge,
        BonusMalus=cut(bm,c(-Inf,60,80,100,101,Inf),right=FALSE,
                       labels=c("Under 60","60-79","80-99","100","Above 100")))
    tab <- list()
    for (key in names(groups)) {
        ix <- split(seq_along(e),groups[[key]],drop=TRUE)
        for (level in names(ix)) {
            i <- ix[[level]]
            loss <- sum(y[i])
            mx <- sum(d$Largest[i])
            pred <- colSums(cost[i,,drop=FALSE]*e[i])
            n <- colSums(expected[i,,drop=FALSE])
            earned <- colSums(neutral[i,,drop=FALSE])
            raw <- colSums(premium[i,,drop=FALSE])
            tab[[length(tab)+1L]] <- data.frame(Factor=key,Level=level,Model=colnames(cost),
                Records=length(i),Exposure=sum(e[i]),Claims=sum(d$Claims[i]),
                LossEUR=loss,PortfolioMaxEUR=mx,ExpectedLossEUR=pred,
                ExpectedClaims=n,CountAE=sum(d$Claims[i])/n,LossAE=loss/pred,
                LossAEWithoutMax=(loss-mx)/pred,UnscaledEUR=raw,UnscaledLR=100*loss/raw,
                Multiplier=mult,NeutralEUR=earned,NeutralLR=100*loss/earned,
                NeutralLRWithoutMax=100*(loss-mx)/earned,row.names=NULL)
        }
    }
    do.call(rbind,tab)
}

check_synthetic <- function() {
    e <- c(1,3)
    y <- c(0,4)
    stopifnot(curve_data(c(1,2),e,y)$gini==0.25,curve_data(c(2,1),e,y)$gini== -0.25,
              curve_data(c(2,2),e,y)$gini==0)
    d <- data.frame(Exposure=e,Loss=y,Largest=c(0,3),Claims=c(0,2),DriverAge=c("A","Under 25"))
    cost <- cbind(M0=c(10,10),M1=c(50,50))
    t <- segments(d,c(60,100),cost,cost/100)
    a <- subset(t,Factor=="Portfolio")
    stopifnot(all(a$NeutralEUR==200),all(a$NeutralLR==2),all(a$NeutralLRWithoutMax==0.5),
              identical(a$Multiplier,c(1,0.5)),all(c("60-79","100") %in% t$Level))
    stopifnot(all(subset(t,Factor=="Overlap" & Level=="Both")$PortfolioMaxEUR==3))
    cat("Synthetic tests passed.\n")
}

review <- function(x,p,check=TRUE) {
    d <- x$data
    cost <- x$cost
    models <- paste0("M",0:3)
    stopifnot(identical(colnames(cost),models),!anyDuplicated(p$IDpol),
              identical(as.numeric(p$Exposure),as.numeric(d$Exposure)),
              identical(as.numeric(p$ModelCount),as.numeric(d$Claims)),
              max(abs(p$ModelLoss-d$Loss))<1e-6)
    if (check) {
        age <- cut(p$DrivAge,c(-Inf,25,35,50,65,Inf),right=FALSE,
                   labels=c("Under 25","25-34","35-49","50-64","65 and above"))
        stopifnot(all(as.character(d$DriverAge)==as.character(age)),
                  all(as.character(d$VehicleBrand)==as.character(p$VehBrand)))
    }
    tab <- segments(d,p$BonusMalus,cost,x$expected)
    if (check) {
        stopifnot(nrow(d)==100302L,abs(sum(d$Loss)-10458756.61)<0.01,
                  abs(sum(d$Largest)-1403057.4)<0.1,nrow(tab)==60)
        original <- read.csv("outputs/tables/commercial_validation_movements.csv")
        ref <- subset(original,Reference=="M0" & Basis=="Neutral" & Factor!="VehiclePower")
        key <- function(f,l,m) paste(f,l,m,sep="/")
        j <- match(key(ref$Factor,ref$Level,ref$Challenger),key(tab$Factor,tab$Level,tab$Model))
        stopifnot(length(j)==18,!anyNA(j),!anyDuplicated(j),
            max(abs(ref$ChallengerLossRatioPct-tab$NeutralLR[j]))<1e-6,
            max(abs(ref$ChallengerEUR-tab$NeutralEUR[j]))<0.01)
        m <- read.csv("outputs/tables/validation_metrics.csv")
        a <- subset(tab,Factor=="Portfolio")
        stopifnot(identical(m$Model,a$Model),max(abs(a$LossAE-m$LossAE))<1e-7,
                  max(abs(a$ExpectedClaims-m$ExpectedClaims))<1e-6)
    }
    e <- d$Exposure
    summaries <- curves <- list()
    for (basis in c("Recorded","WithoutMax")) {
        loss <- d$Loss - if (basis=="Recorded") 0 else d$Largest
        ideal <- curve_data(loss/e,e,loss)$gini
        stopifnot(ideal>0)
        for (model in models) {
            z <- curve_data(cost[,model],e,loss)
            grid <- (0:100)/100
            summaries[[length(summaries)+1L]] <- data.frame(Basis=basis,Model=model,
                Gini=z$gini,Ideal=ideal,Normalised=z$gini/ideal,
                Top10LossPct=100*(1-approx(z$x,z$y,0.9)$y))
            curves[[length(curves)+1L]] <- data.frame(Basis=basis,Model=model,
                ExposurePct=100*grid,LossPct=100*approx(z$x,z$y,grid)$y)
        }
    }
    g <- do.call(rbind,summaries)
    print(g,digits=5,row.names=FALSE)
    for (f in c("DriverAge","BonusMalus")) {
        b <- subset(tab,Factor==f)
        a <- subset(b,Model=="M0",select=c(Level,Records,Claims,LossEUR))
        for (model in models) a[[model]] <- round(b$NeutralLR[b$Model==model],2)
        cat("\n",f," | recorded losses as % of earned premium at M0 book total\n",sep="")
        print(a,row.names=FALSE)
    }
    cat("\nUnder 25 | fixed predictions, removing the portfolio maximum amount only\n")
    print(subset(tab,Factor=="DriverAge" & Level=="Under 25",
        select=c(Model,CountAE,LossAE,LossAEWithoutMax,NeutralLR,NeutralLRWithoutMax)),
        digits=5,row.names=FALSE)
    joint <- subset(tab,Factor=="Overlap")
    for (m in models) {
        u <- joint[joint$Model==m,]
        for (column in c("Records","Claims","Exposure","LossEUR","ExpectedLossEUR",
                         "NeutralEUR","PortfolioMaxEUR")) {
            close <- function(rows, factor, level) {
                total <- tab[tab$Model==m & tab$Factor==factor & tab$Level==level,column]
                stopifnot(length(total)==1, abs(sum(u[rows,column])-total)<1e-5)
            }
            close(rep(TRUE,nrow(u)),"Portfolio","All")
            close(u$Level %in% c("Under 25 only","Both"),"DriverAge","Under 25")
            close(u$Level %in% c("BM 100 only","Both"),"BonusMalus","100")
        }
    }
    cat("\nOverlap | M2 at the M0 premium total. Both means under 25 and bonus-malus 100.\n")
    print(subset(joint,Model=="M2",select=c(Level,Records,Claims,LossEUR,
        PortfolioMaxEUR,CountAE,LossAE,LossAEWithoutMax,NeutralLR,NeutralLRWithoutMax)),
        row.names=FALSE,digits=7)
    list(segments=subset(tab,Factor!="Overlap"),overlap=joint,gini=g,curves=do.call(rbind,curves))
}

# Plot at one percentage point intervals. Gini uses all distinct scores.
draw <- function(out,path) {
    colour <- c("#626c75","#205481","#8b3048","#167366")
    dash <- c("7 4","none","none","3 4")
    svg <- c('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1060 660" width="1060" height="660">',
             '<title>Validation loss concentration by predicted annual risk cost</title>',
             '<rect width="100%" height="100%" fill="white"/>')
    add <- function(...) svg <<- c(svg,sprintf(...))
    label <- function(x,y,t,size=15,col="#263746",anchor="start",face="Arial, sans-serif") {
        add('<text x="%d" y="%d" text-anchor="%s" fill="%s" font-size="%d" font-family="%s">%s</text>',
            x,y,anchor,col,size,face,t)
    }
    line <- function(x,y,u,v,col="#dbe1e5",w=1,style="none")
        add('<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="%s" stroke-width="%d" stroke-dasharray="%s"/>',
            x,y,u,v,col,w,style)
    label(42,35,"MOTOR INSURANCE    /    VALIDATION",14,"#8b3048")
    label(42,78,"Concentration of recorded losses",34,face="Georgia, serif")
    label(42,109,"Cumulative share of losses (%) by exposure, ordered from lowest to highest predicted annual risk cost.")
    for (j in 1:2) {
        left <- 85+510*(j-1)
        basis <- c("Recorded","WithoutMax")[j]
        label(left,155,c("All recorded losses","Largest claim set to zero")[j],22,face="Georgia, serif")
        for (k in seq(0,100,20)) {
            y <- 530-3*k
            line(left,y,left+380,y)
            label(left-10,y+5,k,14,anchor="end")
            label(left+3.8*k,552,k,14,anchor="middle")
        }
        line(left,530,left+380,230,"#929da5",1,"5 4")
        for (i in 1:4) {
            m <- paste0("M",i-1)
            a <- out$curves
            b <- a[a$Basis==basis & a$Model==m,]
            g <- out$gini
            value <- g$Gini[g$Basis==basis & g$Model==m]
            x <- left+(i-1)*100
            line(x,180,x+22,180,colour[i],3,dash[i])
            label(x+27,185,m,14,colour[i])
            label(x,206,sprintf("%.4f",value),14)
            pts <- paste(sprintf("%.3f,%.3f",left+3.8*b$ExposurePct,530-3*b$LossPct),collapse=" ")
            add('<polyline points="%s" fill="none" stroke="%s" stroke-width="2.5" stroke-dasharray="%s"/>',
                pts,colour[i],dash[i])
        }
        label(left+190,581,"Cumulative share of exposure (%)",15,anchor="middle")
    }
    line(42,602,1018,602)
    label(42,630,"Figures beneath each tariff are unnormalised Gini coefficients. The diagonal represents equal loss per policy-year.",14)
    writeLines(c(svg,"</svg>"),path)
}

write_outputs <- function(z,dest,mode) {
    stage <- tempfile(tmpdir=dirname(dest))
    stopifnot(dir.create(stage))
    on.exit(if(dir.exists(stage)) unlink(stage,recursive=TRUE))
    for (key in names(z)) write.csv(z[[key]],file.path(stage,paste0(key,".csv")),row.names=FALSE)
    draw(z,file.path(stage,"concentration.svg"))
    if (mode=="build") {
        if (file.exists(dest)) stop("Results already exist. Use check.")
        stopifnot(file.rename(stage,dest))
    } else {
        stopifnot(mode=="check", identical(list.files(stage),list.files(dest)))
        for (name in list.files(stage)) {
            read <- function(folder) readBin(file.path(folder,name),"raw",n=1e7)
            if (!identical(read(stage),read(dest))) stop("Mismatch in ",name)
        }
    }
    cat(if (mode=="build") "Created" else "Verified byte for byte", "four aggregate CSVs and one SVG.\n")
}

main <- function() {
    mode <- commandArgs(TRUE)
    check_synthetic()
    if (identical(mode,"test")) return(invisible(NULL))
    stopifnot(length(mode)==1L,mode %in% c("build","check"))
    script <- sub("^--file=","",grep("^--file=",commandArgs(FALSE),value=TRUE))
    folder <- dirname(normalizePath(script,mustWork=TRUE))
    stopifnot(basename(folder)=="ranking",basename(dirname(folder))=="supplement",
              dir.exists("_targets"))
    root <- dirname(dirname(folder))
    files <- c("test_freeze.json","outputs/tables/validation_metrics.csv",
               "outputs/tables/commercial_validation_movements.csv")
    for (file in files) {
        read <- function(path) readBin(path,"raw",n=file.size(path))
        stopifnot(identical(read(file),read(file.path(root,file))))
    }
    x <- targets::tar_read(validation_scored)
    p <- targets::tar_read(validation_data)$eligible
    z <- review(x,p)
    write_outputs(z,file.path(folder,"results"),mode)
}
if (sys.nframe()==0L) main()
