# Run from the project root. Read only aggregate pricing outputs.
read_review <- function(prefix, n) {
    read <- function(key) read.csv(paste0("outputs/tables/",prefix,key,".csv"),
                                   stringsAsFactors = FALSE)
    m <- read("metrics")
    p <- read("population")
    z <- read("comparisons")
    keys <- paste(z$Reference,z$Challenger)
    stopifnot(!anyDuplicated(keys))
    z <- z[match(c("M0 M1","M1 M2","M1 M3"),keys),]
    stopifnot(identical(m$Model,paste0("M",0:3)), all(m$Policies == n),
              nrow(p)==1, abs(p$TrainingCap-32053.61)<.01,
              abs(p$AnnualAllowance-42.0885634)<1e-5,
              all(z$Iterations==2000), all(z$Confidence==.95),
              all(z$LowerPct <= z$GainPct & z$GainPct <= z$UpperPct),
              all(abs(m$RecordedLoss/m$ExpectedLoss-m$LossAE)<1e-6),
              all(abs(z$GainPct-100*(1-m$TweedieDeviance[2:4]/
                                         m$TweedieDeviance[c(1,2,2)]))<.0001))
    # M0 predicts the same capped mean for every claim.
    allowance <- p$AnnualAllowance*m$Exposure[1]
    severity <- (m$ExpectedLoss[1]-allowance)/m$ExpectedClaims[1]
    capped <- severity*m$Claims[1]*m$CappedSeverityAE[1]
    actual <- m$RecordedLoss[1]
    stopifnot(abs(severity-1653.501)<.01, capped>0, capped<actual)
    list(z=z, ae=m$LossAE, loss=c(Capped=capped, Excess=actual-capped,
         Total=actual, Allowance=allowance)/1e6)
}

v <- read_review("validation_",100302)
tst <- read_review("final_test/",100287)
mv <- read.csv("outputs/tables/final_test/movements.csv", stringsAsFactors=FALSE)
mv <- subset(mv, Reference=="M1" & Basis=="ValidationScaled" & Factor=="Portfolio")
mv <- mv[order(mv$Challenger),]
large <- mv$DownOver25Pct+mv$UpOver25Pct
num <- round(mv$Policies*large/100)
stopifnot(identical(mv$Challenger,c("M2","M3")), all(mv$Policies==100287),
          all(num==c(14536,2699)), abs(v$loss[1]-6.797734)<.00001,
          abs(tst$loss[1]-6.80438)<.00002, all(v$ae>1.05), all(tst$ae<.95),
          all(abs(mv$BookChangePct-c(.081045,.084189))<.00001))
print(rbind(Validation=v$loss,Test=tst$loss),digits=6)
ink <- "#173448"
grey <- "#496272"
blue <- "#345E80"
green <- "#00796D"
gold <- "#B57420"
rule <- "#D9E3E6"
lab <- function(x,y,s,size=1,col=ink,b=FALSE,a=0)
    text(x,y,s,adj=c(a,.5),cex=size,col=col,font=if(b) 2 else 1)
line_at <- function(x,y,u,w,col=rule,lwd=1.4,lty=1)
    segments(x,y,u,w,col=col,lwd=lwd,lty=lty,lend=1)
box_at <- function(x,y,u,w,col) rect(x,y,u,w,col=col,border=NA)
pct <- function(x) sprintf("%.2f%%",x)
draw <- function(path,i,title,sub,body,foot) {
    png(path,width=2800,height=1600,res=200,bg="white",pointsize=12)
    on.exit(dev.off())
    par(mar=rep(0,4),xaxs="i",yaxs="i",family="sans")
    plot.new()
    plot.window(c(0,140),c(0,80))
    lab(5,75,"MOTOR PRICING REVIEW     /     INDEPENDENT EVALUATION",.88,green,TRUE)
    lab(135,75,sprintf("%02d   /   03",i),.88,grey,TRUE,1)
    lab(5,68,title,1.81,ink,TRUE)
    lab(5,62.6,sub,1.05,grey)
    line_at(5,59,135,59)
    body()
    line_at(5,11,135,11)
    lab(5,7.4,foot[1],.92,grey)
    lab(5,3.8,foot[2],.92,grey)
}

performance <- function(){
    xx <- function(a) 33+7*a
    lab(5,54,"Comparison",1,ink,TRUE)
    lab(29,54,"Deviance reduction (%)",1,ink,TRUE)
    lab(108,54,"Gain",1,ink,TRUE,1)
    lab(135,54,"95% interval",1,ink,TRUE,1)
    for(k in c(0,1,2,4,6,8)){
        line_at(xx(k),20,xx(k),50,if(k==1) gold else if(k==0) grey else rule,1.6,if(k==1) 2 else 1)
        lab(xx(k),17,k,.94,if(k==1) gold else grey,FALSE,.5)
    }
    for(j in 1:3){
        y <- 46-11*(j-1)
        lab(5,y,c("M1 vs M0","M2 vs M1","M3 vs M1")[j],1.05,ink,TRUE)
        for(k in 1:2){
            d <- list(v,tst)[[k]]$z[j,]
            h <- y+c(1.85,-1.85)[k]
            co <- c(blue,green)[k]
            lab(18,h,c("Validation","Test")[k],.88,co)
            line_at(xx(d$LowerPct),h,xx(d$UpperPct),h,co,3)
            points(xx(d$GainPct),h,pch=c(16,18)[k],cex=1.4,col=co)
            lab(108,h,pct(d$GainPct),1,co,TRUE,1)
            lab(135,h,sprintf("%.2f to %.2f%%",d$LowerPct,d$UpperPct),.98,grey,FALSE,1)
        }
    }
}
losses <- function(){
    lab(5,54,"Recorded losses (EUR millions)",1.14,ink,TRUE)
    lab(78,54,"Actual / expected loss",1.14,ink,TRUE)
    for(j in 1:2){
        a <- list(v,tst)[[j]]$loss
        h <- 43-13*(j-1)
        lab(5,h+5,c("Validation","Test")[j],1,ink,TRUE)
        lab(68,h+5,sprintf("%.3f total",a[3]),1,ink,TRUE,1)
        u <- 5+6*a[1]
        w <- 5+6*a[3]
        box_at(5,h-3,u,h+3,blue)
        box_at(u,h-3,w,h+3,"#EAC37D")
        lab((5+u)/2,h,sprintf("%.3f",a[1]),1.04,"white",TRUE,.5)
        lab((u+w)/2,h,sprintf("%.3f",a[2]),.98,ink,TRUE,.5)
    }
    box_at(5,19,7,21,blue)
    lab(8,20,"Up to the cap",.94)
    box_at(30,19,32,21,"#EAC37D")
    lab(33,20,"Above the cap",.94)
    xx <- function(x) 88+130*(x-.90)
    box_at(xx(.95),22,xx(1.05),46,"#E3F2ED")
    line_at(xx(1),22,xx(1),46,green,1.4,2)
    for(j in 1:4){
        h <- 43-6*(j-1)
        lab(78,h,paste0("M",j-1),1,ink,TRUE)
        line_at(xx(tst$ae[j]),h,xx(v$ae[j]),h,"#B7C9CF",2)
        points(xx(tst$ae[j]),h,col=green,pch=18,cex=1.45)
        points(xx(v$ae[j]),h,col=blue,pch=16,cex=1.15)
        lab(xx(tst$ae[j])-1.4,h,sprintf("%.3f",tst$ae[j]),.91,green,TRUE,1)
        lab(xx(v$ae[j])+1.4,h,sprintf("%.3f",v$ae[j]),.91,blue,TRUE)
    }
    lab(91,49,"Test",.95,green,TRUE,.5)
    lab(125,49,"Validation",.95,blue,TRUE,.5)
    lab(xx(1),19,"0.95 to 1.05",.92,green,TRUE,.5)
    lab(xx(1),15.8,"Acceptance range",.88,grey,FALSE,.5)
}
commercial <- function(){
    lab(5,54,"Model",1,ink,TRUE)
    lab(32,54,"Gain vs M1",1,ink,TRUE,1)
    lab(39,54,"Policies by absolute premium change",1,ink,TRUE)
    lab(135,54,"Over 25%",1,ink,TRUE,1)
    for(j in 1:2){
        y <- 43-13*(j-1)
        lab(5,y,mv$Challenger[j],1.25,ink,TRUE)
        lab(32,y,pct(tst$z$GainPct[j+1]),1.18,green,TRUE,1)
        a <- c(mv$Within10Pct[j],100-mv$Within10Pct[j]-large[j],large[j])
        x <- 39+.72*c(0,cumsum(a))
        for(k in 1:3){
            box_at(x[k],y-3.4,x[k+1],y+3.4,c("#DDE9ED",blue,"#EAC37D")[k])
            if(k<3) lab(mean(x[k:(k+1)]),y,sprintf("%.1f%%",a[k]),.91,if(k==1) ink else "white",TRUE,.5)
        }
        lab(135,y+1.2,pct(large[j]),1.14,ink,TRUE,1)
        lab(135,y-2,format(num[j],big.mark=","),.94,grey,FALSE,1)
    }
    for(k in 1:3){
        x <- c(39,62,91)[k]
        box_at(x,19,x+2,21,c("#DDE9ED",blue,"#EAC37D")[k])
        lab(x+3,20,c("Up to 10%","Over 10% to 25%","Over 25%")[k],.9)
    }
}
folder <- "outputs/figures"
if(!dir.exists(folder)) dir.create(folder, recursive=TRUE)
paths <- file.path(folder,paste0("pricing_review_",c("performance","losses","movements"),".png"))
draw(paths[1],1,"M2 gained 2.49% over M1 in validation and 1.34% in testing",
     "Exposure-weighted mean Tweedie deviance at power 1.5. Positive gains favour the challenger.",
     performance,c("Each interval uses 2,000 paired policy bootstrap draws. The dashed line marks the 1% threshold for the point estimate.",
     "M2 cleared the gain and interval criteria against M1. All four models missed the portfolio calibration range."))
draw(paths[2],2,"Losses above the cap explain the change in calibration",
     "The two samples each contributed about 53,000 policy-years. Recorded losses up to the cap were almost equal.",
     losses,c("The split uses M0's constant severity and capped severity A/E. The training cap was EUR 32,054 per individual claim.",
     sprintf("The excess allowance was EUR %.3fm in validation and EUR %.3fm in testing. Shading marks the portfolio acceptance range.",v$loss[4],tst$loss[4])))
draw(paths[3],3,"Large premium changes were 5.4 times as common with M2",
     "Final test sample of 100,287 policies. Both challengers use the multipliers estimated against M1 on validation.",
     commercial,c(sprintf("Total earned premium changed by %+.3f%% for M2 and %+.3f%% for M3 against M1. Gains refer to test Tweedie deviance.",mv$BookChangePct[1],mv$BookChangePct[2]),
     "Movements include increases and decreases. These illustrative premiums exclude tax. M3's gain interval includes zero."))
stopifnot(all(file.size(paths)>10000))
print(paths)
