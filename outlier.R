# outlier


detect_anomalies <- function(d,variable,method,reference="Monthly",z_cut=3,iqr_cut=1.5,md_prob=.99) {
  d$Score <- NA_real_; d$Flag <- FALSE
  d$Lower <- d$Upper <- NA_real_
  groups <- if(reference=="Monthly") split(seq_len(nrow(d)),d$Month) else list(seq_len(nrow(d)))
  for(i in groups) {
    x <- d[[variable]][i]
    if(method=="z") {
      s <- sd(x); if(!is.finite(s)||s==0) next
      d$Score[i] <- (x-mean(x))/s
      d$Lower[i] <- mean(x)-z_cut*s; d$Upper[i] <- mean(x)+z_cut*s
      d$Flag[i] <- abs(d$Score[i])>z_cut
    } else if(method=="iqr") {
      q <- quantile(x,c(.25,.75)); width <- diff(q); if(width<=0) next
      lo <- q[1]-iqr_cut*width; hi <- q[2]+iqr_cut*width
      d$Score[i] <- pmax((q[1]-x)/width,(x-q[2])/width,0)
      d$Lower[i] <- lo; d$Upper[i] <- hi
      d$Flag[i] <- x<lo|x>hi
    } else if(method=="md") {
      m <- as.matrix(d[i,climate_vars]); s <- cov(m)
      if(qr(s)$rank<ncol(m)) stop("Singular covariance; cannot compute Mahalanobis distance.")
      d$Score[i] <- mahalanobis(m,colMeans(m),s)
      d$Upper[i] <- qchisq(md_prob,df=ncol(m))
      d$Flag[i] <- d$Score[i]>d$Upper[i]
    } else stop("Unknown outlier method")
  }
  d$Status <- factor(ifelse(d$Flag,"Flagged","Not flagged"),levels=c("Not flagged","Flagged"))
  d
}
