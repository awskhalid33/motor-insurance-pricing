# Shared inputs for both pricing publications.

root <- if (file.exists("test_freeze.json")) "." else ".."

tab <- function(key) {
    path <- file.path(root,"outputs","tables",paste0(key,".csv"))
    d <- read.csv(path, stringsAsFactors=FALSE, check.names=FALSE)
    stopifnot(nrow(d)>0, !anyNA(d), !"IDpol" %in% names(d))
    d
}
book <- function(prefix, count) {
    m <- tab(paste0(prefix,"metrics"))
    p <- tab(paste0(prefix,"population"))
    a <- tab(paste0(prefix,"comparisons"))
    pair <- paste(a$Reference,a$Challenger)
    stopifnot(!anyDuplicated(pair))
    a <- a[match(c("M0 M1","M1 M2","M1 M3"),pair),]
    gain <- 100*(1-m$TweedieDeviance[2:4]/m$TweedieDeviance[c(1,2,2)])
    stopifnot(identical(m$Model,paste0("M",0:3)), all(m$Policies==count),
              all(abs(m$RecordedLoss/m$ExpectedLoss-m$LossAE)<1e-6),
              all(abs(gain-a$GainPct)<.0001), all(a$Iterations==2000),
              all(a$Confidence==.95), abs(p$TrainingCap-32053.61)<.01)
    allowance <- m$Exposure[1]*p$AnnualAllowance
    severity <- (m$ExpectedLoss[1]-allowance)/m$ExpectedClaims[1]
    capped <- m$Claims[1]*severity*m$CappedSeverityAE[1]
    stopifnot(abs(severity-1653.501)<.01)
    list(m=m,a=a,loss=c(capped,m$RecordedLoss[1]-capped,allowance)/1e6)
}
v <- book("validation_",100302)
tt <- book("final_test/",100287)
mv <- subset(tab("final_test/movements"),Basis=="ValidationScaled" &
             Reference=="M1" & Factor=="Portfolio")
mv <- mv[order(mv$Challenger),]
big <- round(mv$Policies*(mv$DownOver25Pct+mv$UpOver25Pct)/100)
stopifnot(all(v$m$LossAE>1.05),all(tt$m$LossAE<.95),
          identical(mv$Challenger,c("M2","M3")),all(big==c(14536,2699)),
          all(round(tt$a$GainPct,2)==c(3.98,1.34,.17)),
          abs(v$loss[1]-6.797734)<.00001,abs(tt$loss[1]-6.80438)<.00002)
flags <- subset(tab("final_test/calibration"), Review)
stress <- subset(tab("final_test/stress"), Basis=="Unscaled")
down <- round(mv$Policies*mv$DownOver25Pct/100)
up <- round(mv$Policies*mv$UpOver25Pct/100)
stopifnot(nrow(flags)==5,all(down==c(5029,1292)),all(up==c(9507,1407)),
          all(round(mv$BookChangePct,3)==c(.081,.084)),nrow(stress)==12)
P <- paste0
fmt <- function(x) format(x,trim=TRUE,big.mark=",",scientific=FALSE)
pct <- function(x) sprintf("%.2f%%",x)
f3 <- function(x) sprintf("%.3f",x)
cap <- function(id,s) P('<div class="caption"><span>',id,'</span>',s,'</div>')
note <- function(s) P('<div class="source">',s,'</div>')
tbl <- function(head,...) {
    d <- cbind(...)
    row <- function(x,t) P('<tr>',paste(P('<',t,'>',x,'</',t,'>'),collapse=''),'</tr>')
    stopifnot(length(head)==ncol(d),!anyNA(d))
    P('<div class="scroll"><table><thead>',row(head,'th'),'</thead><tbody>',
      paste(apply(d,1,row,t='td'),collapse=''),'</tbody></table></div>')
}
perf <- tbl(c("Tariff","Validation A/E","Test A/E","Test deviance","Gain¹","95% interval¹"),
 c("M0   Reference","M1   Conventional","M2   Boosted","M3   Interaction"),
 f3(v$m$LossAE),f3(tt$m$LossAE),f3(tt$m$TweedieDeviance),c("–",pct(tt$a$GainPct)),
 c("–",sprintf("%.2f to %.2f%%",tt$a$LowerPct,tt$a$UpperPct)))
perf_note <- note("¹ M1 against M0, then M2 and M3 against M1. Relative reduction in exposure-weighted Tweedie deviance. Intervals use 2,000 paired policy bootstrap samples. A/E is recorded loss divided by predicted loss.<br>Source: validation and test metrics, final_test/comparisons.csv.")
loss <- tbl(c("EUR million","Validation","Test","Test less validation"),
 c("Recorded up to the cap","Recorded above the cap","Total recorded","Allowance above the cap"),
 f3(c(v$loss[1:2],sum(v$loss[1:2]),v$loss[3])),
 f3(c(tt$loss[1:2],sum(tt$loss[1:2]),tt$loss[3])),
 sprintf("%+.3f",c((tt$loss-v$loss)[1:2],sum((tt$loss-v$loss)[1:2]),tt$loss[3]-v$loss[3])))
loss_note <- note("Source: validation and test metrics and population tables. The split is reconstructed from M0’s constant capped severity. Figures are rounded independently.")
svg <- function(h,desc,items) P('<div class="scroll"><svg role="img" aria-label="',desc,
    '" viewBox="0 0 648 ',h,'">',paste(items,collapse=''),'</svg></div>')
tx <- function(x,y,s,a="start",colour="#253039") sprintf('<text x="%g" y="%g" text-anchor="%s" fill="%s">%s</text>',x,y,a,colour,s)
ln <- function(x,y,u,w,col="#d3d6d6",size=1) sprintf('<line x1="%g" y1="%g" x2="%g" y2="%g" stroke="%s" stroke-width="%g"/>',x,y,u,w,col,size)
wine <- "#802e41"
slate <- "#45637a"
changes <- svg(145,"Numbers of test policies with premium changes above 25% in either direction",
 c(tx(298,20,"Decrease of more than 25%","end",slate),tx(324,20,"Increase of more than 25%", "start",wine),
 ln(311,29,311,123,"#73818b"),
 unlist(lapply(1:2,function(j){
    y <- 52+(j-1)*48
    x <- 311-down[j]*.027
    z <- 311+up[j]*.027
    c(tx(1,y+4,c("M2  Boosted","M3  Interaction")[j]),ln(x,y,310,y,slate,23),
      ln(312,y,z,y,wine,23),tx(x-7,y+4,fmt(down[j]),"end"),tx(z+7,y+4,fmt(up[j])))
 })),ln(0,134,648,134)))
move_note <- note("Source: final_test/movements.csv. Counts cover 100,287 test policies. Both tariffs use the multipliers estimated on validation to match M1’s total earned premium. Prices exclude tax.")
forest <- svg(213,"Validation and test estimates with paired bootstrap intervals",c(
 tx(0,16,"Comparison"),tx(488,16,"Validation","end",slate),tx(616,16,"Test","end",wine),
 unlist(lapply(c(0,1,2,4,6,8),function(k)c(ln(144+32*k,25,144+32*k,183,if(k==0)"#585858" else "#ddd"),
 tx(144+32*k,201,P(k,"%"),"middle")))),
 unlist(lapply(1:3,function(i){
    y <- 51+(i-1)*52
    c(tx(0,y+5,c("M1 versus M0","M2 versus M1","M3 versus M1")[i]),
    unlist(lapply(1:2,function(j){
        z <- list(v,tt)[[j]]$a[i,]
        b <- y+c(-7,7)[j]
        col <- c(slate,wine)[j]
        c(ln(144+32*z$LowerPct,b,144+32*z$UpperPct,b,col,2),
          sprintf('<circle cx="%g" cy="%g" r="4" fill="%s"/>',144+32*z$GainPct,b,col),
          tx(c(488,616)[j],y+5,pct(z$GainPct),"end",col))
    })))
 }))))
margin <- function(k){
 d <- subset(stress,InflationPct==k)
 pct(d$MarginPct[match(tt$m$Model,d$Model)])
}
st <- tbl(c("Tariff","Base margin","Claims +10%","Claims +20%"),tt$m$Model,margin(0),margin(10),margin(20))
g <- tbl(c("Comparison","Group","Reference A/E","Challenger A/E"),
 paste(flags$Reference,"to",flags$Challenger),
 P(unname(c(DriverAge="Driver age, ",VehiclePower="Power ",VehicleBrand="Brand ",M1RiskBand="M1 band ")[flags$Factor]),as.character(flags$Level)),
 f3(flags$ReferenceAE),f3(flags$ChallengerAE))
publication <- function(type){
    template <- readLines(file.path(root,"reports",P(type,".txt")),encoding="UTF-8")
    css <- readLines(file.path(root,"reports","publication.css"),encoding="UTF-8")
    parts <- split(template,cumsum(startsWith(template,"@@")))
    label <- if(type=="committee") "Pricing committee paper" else "Actuarial research"
    pages <- vapply(seq_along(parts),function(i){
        a <- parts[[i]]
        section <- substring(a[1],3)
        content <- vapply(a[-1],function(z)if(startsWith(z,"$"))get(substring(z,2),inherits=TRUE) else z,"")
        P('<section class="paper" id="p',i,'"><div class="running"><b>',label,'</b><span>',section,
          '</span></div>',paste(content,collapse="\n"),'<div class="folio"><span>Aws Khalid &nbsp; / &nbsp; Motor insurance pricing</span><span>December 2026 &nbsp;&nbsp;&nbsp; <b>',i,'</b></span></div></section>')
    },"")
    P("<style>",paste(css,collapse="\n"),"</style>\n",paste(pages,collapse="\n"))
}
