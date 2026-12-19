# Separate changes in the aggregate result from movements between policies.
commercial_impact <- function(scored, terms, review) {
    d <- scored$data
    e <- d$Exposure
    y <- d$Loss
    largest <- d$Largest
    price <- commercial_quote(scored$cost, terms)
    f <- review$factors
    stopifnot(identical(f, commercial_multipliers(price, e)),
              identical(review$portfolio$Model, colnames(price)),
              length(y) == length(e), length(largest) == length(e),
              all(is.finite(y)), all(is.finite(largest)), all(largest >= 0),
              sum(largest > 0) == 1L, all(y >= largest - 1e-5))
    premium <- colSums(price * e)
    expense <- terms$fixed * sum(e) + premium * (terms$commission + terms$variable)
    result <- premium - expense - sum(y)
    stress <- premium - expense - sum(y - largest)
    m2_check_close(premium, review$portfolio$EarnedEUR)
    m2_check_close(100 * result / premium, review$portfolio$ObservedMarginPct)
    m2_check_close(stress - result, rep(sum(largest), length(result)))
    margins <- data.frame(Model = names(premium), EarnedEUR = unname(premium),
        ResultEUR = unname(result), MarginPct = unname(100 * result / premium),
        LargestClaimEUR = sum(largest), WithoutMaxEUR = unname(stress),
        WithoutMaxMarginPct = unname(100 * stress / premium),
        WithoutMaxTargetRateChangePct = unname(100 * ((sum(y - largest) +
            terms$fixed * sum(e)) / (premium * terms$denominator) - 1)))

    # Sum increases and decreases separately. Either side measures the transfer.
    moves <- review$movements
    transfers <- do.call(rbind, lapply(seq_len(nrow(f)), function(k) {
        b <- f$Reference[k]
        a <- f$Challenger[k]
        base <- price[, b]
        alt <- price[, a] * f$Multiplier[k]
        delta <- (alt - base) * e
        up <- sum(pmax(delta, 0))
        down <- sum(pmax(-delta, 0))
        if (abs(up - down) > 1e-9 * max(1, sum(base * e))) stop("Unequal transfers.")
        change <- round(alt / base - 1, 12)
        counts <- c(sum(change < -.25), sum(change < -.10), sum(change > .10), sum(change > .25))
        i <- moves$Reference == b & moves$Challenger == a &
             moves$Basis == "Neutral" & moves$Factor == "Portfolio"
        stopifnot(sum(i) == 1L, moves$Policies[i] == length(e))
        m2_check_close(100 * counts / length(e), c(moves$DownOver25Pct[i],
            moves$DownOver10Pct[i], moves$UpOver10Pct[i], moves$UpOver25Pct[i]))
        data.frame(Reference = b, Challenger = a, Policies = length(e),
            Down25 = counts[1], Down10 = counts[2], Up10 = counts[3], Up25 = counts[4],
            Beyond10 = counts[2] + counts[3], Beyond25 = counts[1] + counts[4],
            IncreasesEUR = up, DecreasesEUR = down, TransferPct = 100 * up / sum(base * e))
    }))
    list(margin_influence = margins, neutral_transfers = transfers)
}

# Keep the double-lift bands defined in the primary validation procedure.
plot_commercial_review <- function(lift, impact, folder) {
    t <- impact$neutral_transfers
    stopifnot(nrow(lift) >= 2L, all(diff(lift$RelativeCost) >= -1e-9),
              all(t$Policies == sum(lift$Policies)), nrow(t) == 5L,
              all(is.finite(lift$ObservedCost)), all(lift$Exposure > 0))
    m2_check_close(sum(lift$LargestClaimInPortfolioEUR), impact$margin_influence$LargestClaimEUR[1])
    m2_check_close(lift$ObservedCost - lift$CostWithoutPortfolioMaximum,
                   lift$LargestClaimInPortfolioEUR / lift$Exposure)
    if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
    path <- file.path(folder, "commercial_validation_review.png")
    grDevices::png(path, width = 2400, height = 1440, res = 150, bg = "white")
    on.exit(grDevices::dev.off(), add = TRUE)
    par(mar = rep(0, 4), family = "sans", xaxs = "i", yaxs = "i")
    plot.new()
    plot.window(c(0,1200), c(0,720))
    ink <- "#153349"
    muted <- "#445F71"
    rule <- "#D9E3E8"
    blue <- "#2D6285"
    gold <- "#AA651A"
    teal <- "#00776E"
    label <- function(x, y, z, size = 1, colour = ink, face = 1, align = 0) {
        text(x, y, z, adj = c(align, .5), cex = size, font = face, col = colour)
    }
    label(44, 684, "MOTOR PRICING REVIEW     /     VALIDATION", .91, teal, 2)
    label(1154, 684, paste(format(sum(lift$Policies), big.mark = ","), "eligible policies"),
          .95, muted, 1, 1)
    label(44, 638, "Loss costs and premium redistribution", 2.08, ink, 2)
    segments(44,607,1154,607,col=rule,lwd=2)
    label(44,575,"Where M3 and M1 disagree",1.30,ink,2)
    label(44,548,"Annual loss cost in EUR per policy-year",.98,muted)
    label(688,575,"Changes at equal total premium",1.30,ink,2)
    label(688,548,"Share of policies changing by more than each threshold",.95,muted)
    x <- seq(110,605,length.out=nrow(lift))
    ticks <- pretty(c(0,lift$ObservedCost,lift$M1Cost,lift$M3Cost), n=5)
    Y <- function(v) 185 + 290*v/max(ticks)
    segments(94,Y(ticks),626,Y(ticks),col=rule,lwd=1.2)
    label(83,Y(ticks),format(ticks,trim=TRUE,big.mark=","),.90,muted,1,1)
    label(x,163,lift$Band,.91,muted,1,.5)
    label(360,132,"Bands from lowest to highest M3 / M1 predicted risk cost",.93,muted,1,.5)
    lines(x,Y(lift$M1Cost),lwd=3.6,col=blue)
    lines(x,Y(lift$M3Cost),lwd=3.6,col=teal,lty=2)
    points(x,Y(lift$ObservedCost),pch=21,bg=gold,col="white",lwd=1.6,cex=1.25)
    j <- which(lift$LargestClaimInPortfolioEUR > 0)
    stopifnot(length(j)==1L)
    y0 <- Y(lift$CostWithoutPortfolioMaximum[j])
    y1 <- Y(lift$ObservedCost[j])
    segments(x[j],y0,x[j],y1-7,col=gold,lty=3,lwd=2)
    points(x[j],y0,pch=21,bg="white",col=gold,lwd=2,cex=1.12)
    if (y1-y0 > 40 && y0 > 185 + 290*max(c(lift$M1Cost,lift$M3Cost))/max(ticks) + 16) {
        dx <- if (x[j] > 360) -13 else 13
        label(x[j]+dx, c(y1,y0), sprintf("%.0f", c(lift$ObservedCost[j],
              lift$CostWithoutPortfolioMaximum[j])), .95, gold, 2, as.numeric(dx<0))
    }
    segments(c(54,151),511,c(82,179),511,col=c(blue,teal),lwd=3.6,lty=c(1,2))
    label(c(89,186),511,c("M1","M3"),.95)
    points(c(259,398),c(511,511),pch=21,col=gold,bg=c(gold,"white"),cex=1,lwd=2)
    label(c(273,412),511,c("Recorded","Without largest claim"),.93)
    cols <- c(837,925,1035,1148)
    label(691,498,"Change",.91,muted,2)
    label(cols,498,c("Down 25%","Down 10%","Up 10%","Up 25%"),.87,muted,2,1)
    yy <- seq(456,272,by=-46)
    for (i in 1:5) {
        if (t$Reference[i]=="M1") rect(683,yy[i]-23,1157,yy[i]+23,col="#EBF4F4",border=NA)
        segments(683,yy[i]+23,1157,yy[i]+23,col=rule)
        label(691,yy[i],paste(t$Reference[i],"to",t$Challenger[i]),.98,ink,2)
        z <- as.numeric(unlist(t[i,c("Down25","Down10","Up10","Up25")]))
        label(cols,yy[i],sprintf("%.1f",100*z/t$Policies[i]),1.02,ink,1,1)
    }
    segments(683,249,1157,249,col=rule)
    label(688,221,"The 25% figures are included in the 10% figures.",.91,muted)
    label(688,174,"Policies with changes above 25% in either direction",.92,teal,2)
    ii <- which(t$Reference == "M1")
    label(688,141,paste(paste0(t$Challenger[ii]," vs M1    ",
        format(t$Beyond25[ii],big.mark=",",trim=TRUE)),collapse="          "),1.15,ink,2)
    segments(44,97,1154,97,col=rule,lwd=2)
    label(44,68,"The open circle sets the largest recorded claim to zero in its band. All fitted predictions stay fixed.",.96,muted)
    label(44,37,"Each challenger is scaled to the reference earned premium. The quotes are illustrative and exclude tax.",.96,muted)
    invisible(path)
}
