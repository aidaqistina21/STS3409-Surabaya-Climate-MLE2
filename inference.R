# inference

test_means <- function(d, variable, method, groups=NULL, conf=.95) {
  if (method == "paired") {
    a <- seasonal_means(d)
    w <- a[a$Season=="Wet",c("Year",variable)]
    s <- a[a$Season=="Dry",c("Year",variable)]
    names(w)[2] <- "Wet"; names(s)[2] <- "Dry"
    p <- merge(w,s,by="Year"); p <- p[order(p$Year),]
    if(nrow(p)<3) stop("At least three complete wet/dry pairs are required.")
    fit <- t.test(p$Wet,p$Dry,paired=TRUE,conf.level=conf)
    plotdata <- data.frame(Group=rep(c("Wet","Dry"),each=nrow(p)), Value=c(p$Wet,p$Dry), Year=rep(p$Year,2))
    ac <- lag_one(p$Wet-p$Dry)
    desc <- "Paired t-test: wet minus dry seasonal means matched by season-ending year."
  } else if(method=="welch") {
    a <- annual_means(d)
    if(length(groups)!=2 || groups[1]==groups[2]) stop("Choose two different decades.")
    x <- a[a$Decade==groups[1],]; y <- a[a$Decade==groups[2],]
    if(min(nrow(x),nrow(y))<3) stop("Each decade must have at least three complete years.")
    fit <- t.test(x[[variable]],y[[variable]],conf.level=conf)
    plotdata <- data.frame(Group=c(rep(groups[1],nrow(x)),rep(groups[2],nrow(y))), Value=c(x[[variable]],y[[variable]]), Year=c(x$Year,y$Year))
    desc <- "Welch two-sample t-test: difference in annual means (first decade minus second)."
  } else {
    a <- annual_means(d)
    a$Group <- droplevels(a$Decade); a$Value <- a[[variable]]
    if(nlevels(a$Group)<2 || any(table(a$Group)<2)) stop("At least two groups with two years each are required.")
    f <- aov(Value~Group,data=a)
    tab <- summary(f)[[1]]
    pval <- tab[1,"Pr(>F)"]
    tuk <- as.data.frame(TukeyHSD(f,conf.level=conf)$Group)
    tuk$Comparison <- rownames(tuk); rownames(tuk)<-NULL
    tuk <- tuk[,c("Comparison","diff","lwr","upr","p adj")]
    plotdata <- a[,c("Group","Value","Year")]
    return(list(summary=data.frame(Test="One-way ANOVA",Statistic=tab[1,"F value"],DF1=tab[1,"Df"],DF2=tab[2,"Df"],P_value=pval),
                details=sprintf("ANOVA across %d decades using complete calendar-year means; residual lag-1 r = %.3f. Tukey intervals are simultaneous; assumptions still apply.",nlevels(a$Group),lag_one(residuals(f))),
                groups=plotdata, posthoc=tuk, residuals=residuals(f), fitted=fitted(f), p=pval,
                null="All decade means are equal.", alternative="At least one decade mean differs."))
  }
  if(method=="paired") {
    residual <- p$Wet-p$Dry-mean(p$Wet-p$Dry)
    fitted_values <- rep(mean(p$Wet-p$Dry),nrow(p))
    ac_text <- sprintf("Paired-difference lag-1 r = %.3f.",ac)
  } else {
    residual <- c(x[[variable]]-mean(x[[variable]]),y[[variable]]-mean(y[[variable]]))
    fitted_values <- c(rep(mean(x[[variable]]),nrow(x)),rep(mean(y[[variable]]),nrow(y)))
    ac_text <- sprintf("Within-decade lag-1 r: %.3f and %.3f.",lag_one(x[[variable]]),lag_one(y[[variable]]))
  }
  list(summary=data.frame(Test=fit$method,Statistic=unname(fit$statistic),DF=unname(fit$parameter),P_value=fit$p.value,
                          Difference=mean(plotdata$Value[plotdata$Group==unique(plotdata$Group)[1]])-mean(plotdata$Value[plotdata$Group==unique(plotdata$Group)[2]]),
                          CI_lower=fit$conf.int[1],CI_upper=fit$conf.int[2]),
       details=paste(desc, ac_text),groups=plotdata,posthoc=NULL,residuals=residual,fitted=fitted_values,p=fit$p.value,
       null="The two population means are equal.",alternative="The two population means differ.")
}