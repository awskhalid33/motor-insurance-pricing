# Run from the project root. This paper describes the frozen release only.
read_book <- function(prefix) {
    tab <- function(key) read.csv(paste0("outputs/tables/",prefix,key,".csv"))
    m <- tab("metrics")
    z <- tab("comparisons")
    p <- tab("population")
    z <- z[match(c("M0 M1","M1 M2","M1 M3"),paste(z$Reference,z$Challenger)),]
    stopifnot(identical(m$Model,paste0("M",0:3)), all(z$Iterations==2000),
              all(z$Confidence==.95), abs(p$TrainingCap-32053.61)<.01)
    excess <- p$AnnualAllowance * m$Exposure[1]
    mean_cap <- (m$ExpectedLoss[1]-excess)/m$ExpectedClaims[1]
    cap <- mean_cap*m$Claims[1]*m$CappedSeverityAE[1]
    list(m=m,z=z,amount=c(cap,m$RecordedLoss[1]-cap,excess)/1e6)
}
v <- read_book("validation_")
tst <- read_book("final_test/")
a <- subset(read.csv("outputs/tables/final_test/movements.csv"),
            Reference=="M1" & Basis=="ValidationScaled" & Factor=="Portfolio")
a <- a[order(a$Challenger),]
down <- round(a$Policies*a$DownOver25Pct/100)
up <- round(a$Policies*a$UpOver25Pct/100)
stopifnot(identical(a$Challenger,c("M2","M3")), all(a$Policies==100287),
          all(down==c(5029,1292)),all(up==c(9507,1407)),
          all(round(a$BookChangePct,3)==c(.081,.084)),
          all(round(tst$z$GainPct,2)==c(3.98,1.34,.17)),
          all(round(v$amount,3)==c(6.798,3.661,2.232)),
          all(round(tst$amount,3)==c(6.804,1.400,2.236)),
          all(v$m$LossAE>1.05),all(tst$m$LossAE<.95))
dir.create("reports",showWarnings=FALSE)
path <- "reports/pricing_committee.pdf"
navy <- "#183449"
teal <- "#006F68"
blue <- "#376585"
gold <- "#D99742"
muted <- "#496273"
pale <- "#E9F4F1"
txt <- function(x,y,s,sz=11,b=FALSE,col=navy,adj=0){
    if(any(strwidth(s,cex=sz/10,font=1+b)>596-x+adj*x)) stop(s)
    text(x,842-y,s,adj=c(adj,.5),cex=sz/10,font=1+b,col=col)
}
rule <- function(y) segments(42,842-y,553,842-y,col="#C9D9DB")
block <- function(x,y,w,h,c) rect(x,842-y,x+w,842-y-h,col=c,border=NA)
para <- function(y,s,width=509,sz=11,step=16,x=42){
    row <- ""
    for(word in strsplit(s," ",fixed=TRUE)[[1]]){
        line <- trimws(paste(row,word))
        if(strwidth(line,cex=sz/10)>width){
            txt(x,y,row,sz)
            y <- y+step
            row <- word
        } else row <- line
    }
    txt(x,y,row,sz)
    invisible(y)
}
page <- function(i,title){
    plot.new()
    plot.window(c(0,595),c(0,842))
    txt(42,38,"MOTOR PRICING    /    COMMITTEE PAPER",9,TRUE,teal)
    txt(553,38,"AWS KHALID     /     19 DEC 2026",9,TRUE,muted,1)
    rule(53)
    txt(42,86,title,23,TRUE)
    rule(790)
    txt(42,807,"French motor liability    /    Illustrative portfolio review",9,FALSE,muted)
    txt(553,807,paste0("0",i,"   /   02"),9,TRUE,teal,1)
}
heading <- function(y,s) txt(42,y,s,15,TRUE)
fmt <- function(x) format(x,big.mark=",",trim=TRUE,scientific=FALSE)
pdf(path,width=595/72,height=842/72,pointsize=10,family="Helvetica",
    title="Motor pricing committee | Decision on the frozen tariffs",useDingbats=FALSE)
par(mar=rep(0,4),xaxs="i",yaxs="i")
page(1,"Defer the tariff change")
block(42,112,511,87,pale)
txt(55,132,"Decision requested",12,TRUE,teal)
para(153,"Retain M0 as the comparison baseline only. No tariff met the portfolio calibration rule. Keep M2 as the leading candidate for further investigation and defer any change to customer premiums.",479,11,16,55)
heading(232,"Better predictions came with larger price changes")
para(257,"Against the conventional model (M1), gradient boosting (M2) reduced test deviance by 1.34%. The model with a driver age and bonus-malus interaction (M3) reduced it by 0.17%. The evidence for M3 weakened on the independent test.")
txt(42,327,"Policies with an illustrative premium change exceeding 25% against M1",11,TRUE)
block(42,344,10,10,blue)
txt(58,349,"Decrease",10)
block(141,344,10,10,gold)
txt(157,349,"Increase",10)
txt(553,349,"Total policies",10,TRUE,muted,1)
for(j in 1:2){
    y <- 372+46*(j-1)
    txt(42,y+14,a$Challenger[j],12,TRUE)
    l <- down[j]*.025
    r <- up[j]*.025
    block(85,y,l,28,blue)
    block(85+l,y,r,28,gold)
    txt(85+l/2,y+14,fmt(down[j]),9,TRUE,"white",.5)
    txt(85+l+r/2,y+14,fmt(up[j]),9,TRUE,navy,.5)
    txt(553,y+14,fmt(up[j]+down[j]),12,TRUE,navy,1)
}
para(469,"After validation scaling, total test premium rose by 0.081% for M2 and 0.084% for M3 relative to M1. Individual changes exceeded 25% for 14.49% and 2.69% of policies respectively. No actual renewal premiums or retention outcomes were observed.")
rule(528)
heading(557,"The portfolio average conceals a recurring concern")
para(582,"For drivers under 25, recorded test losses were 1.60 times M2 predictions and 1.49 times M1 predictions. M2 also underestimated losses in the highest M1 risk band. Both groups triggered review in validation and testing. They overlap, so their losses cannot be added.")
heading(665,"What would change the decision?")
para(690,"Use a later period of claims experience to test a revised large-loss allowance. Reassess the flagged groups and quantify the effect of limiting premium changes. Reconsider adoption only if calibration, predictive improvement and segment review criteria are met.")
txt(42,766,"Sources    final_test/movements.csv, comparisons.csv and calibration.csv",9,FALSE,muted)
page(2,"Why the models missed the target")
para(124,"The test covered 100,287 eligible policies, 53,125 policy-years and 3,925 recorded claims. Actual losses exceeded predictions in validation and fell below predictions in testing. All four tariffs missed the required actual-to-expected (A/E) range of 0.95 to 1.05.")
heading(194,"Predictive performance and loss calibration")
block(42,214,511,26,navy)
for(k in 1:5) txt(c(51,219,248,429,544)[k],227,c("Comparison","Test gain","95% interval","Validation A/E","Test A/E")[k],9.5,TRUE,"white",if(k==1 || k==3) 0 else 1)
for(j in 1:4){
    y <- 255+(j-1)*26
    if(j%%2==0) block(42,y-13,511,26,pale)
    txt(51,y,c("M0 baseline","M1 vs M0","M2 vs M1","M3 vs M1")[j],10.5,TRUE)
    if(j>1){
        z <- tst$z[j-1,]
        txt(219,y,sprintf("%.2f%%",z$GainPct),10.5,FALSE,navy,1)
        txt(294,y,sprintf("%.2f to %.2f%%",z$LowerPct,z$UpperPct),10.5,FALSE,navy,.5)
    }
    txt(429,y,sprintf("%.3f",v$m$LossAE[j]),10.5,FALSE,navy,1)
    txt(544,y,sprintf("%.3f",tst$m$LossAE[j]),10.5,FALSE,navy,1)
}
para(366,"Gain measures the reduction in exposure-weighted Tweedie deviance at power 1.5. Intervals use 2,000 paired policy bootstrap draws with fixed models. A gain of at least 1% and a lower bound above zero were required. M1 and M2 cleared these two tests. M3 cleared neither.",509,10.5,15)
heading(439,"The difference came from losses above the cap")
para(464,"Capped losses were nearly identical at similar exposure. The amount above the training cap of EUR 32,054 per claim fell by EUR 2.26m between samples.")
txt(42,514,"EUR millions",10,TRUE,muted)
txt(422,514,"Validation",10,TRUE,muted,1)
txt(553,514,"Test",10,TRUE,muted,1)
rule(525)
for(j in 1:3){
    y <- 541+22*(j-1)
    txt(42,y,c("Recorded up to the cap","Recorded above the cap","Expected excess allowance")[j],10.5)
    txt(422,y,sprintf("%.3f",v$amount[j]),10.5,TRUE,navy,1)
    txt(553,y,sprintf("%.3f",tst$amount[j]),10.5,TRUE,navy,1)
}
para(611,"The split uses M0's constant capped severity and observed capped severity A/E. Applying a uniform increase after validation would have worsened the test overestimate.",509,10.5,15)
heading(666,"How far the evidence extends")
para(691,"At unscaled M2 premiums, the illustrative test margin fell from 9.29% to 2.95% under a 10% claims stress. A 20% stress produced a loss. The random split, unresolved claim amounts and assumed expenses limit conclusions about future profitability.")
txt(42,751,"Sources    outputs/tables/validation_* and final_test/ metrics, population, comparisons and stress",9,FALSE,muted)
txt(42,768,"Freeze 5026f15    /    Evaluation 8fbd0b2    /    Results 44c0542",9,TRUE,teal)
invisible(dev.off())
cat("Created",path,"from saved aggregate tables.\n")
