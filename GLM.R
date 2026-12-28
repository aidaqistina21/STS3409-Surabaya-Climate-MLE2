# GLM

fit_climate_glm <- function(d, response, predictors, resolution, family_choice, conf=.95) {
  a <- if(resolution=="Annual") annual_means(d) else seasonal_means(d)
  allowed <- c("Time",setdiff(climate_vars,response),if(resolution=="Seasonal") "Season")
  predictors <- intersect(predictors,allowed)
  if(!length(predictors)) stop("Choose at least one predictor other than the response.")
  a$Time <- a$Year-mean(a$Year)
  fam <- switch(family_choice, "gaussian"=gaussian(link="identity"),"gamma"=Gamma(link="log"),
                "auto"=if(response==climate_vars[1]) gaussian(link="identity") else Gamma(link="log"))
  if(is.null(fam)) stop("Unknown family")
  if(fam$family=="Gamma" && any(a[[response]]<=0)) stop("Gamma requires strictly positive response values.")
  f <- reformulate(predictors,response=response)
  model <- glm(f,data=a,family=fam)
  if(!model$converged || model$rank < length(coef(model))) stop("Model failed to converge or has collinear predictors.")
  co <- summary(model)$coefficients
  # Wald t intervals using the estimated dispersion for Gaussian and Gamma GLMs.
  q <- qt((1+conf)/2,df.residual(model))
  coeff <- data.frame(Term=rownames(co), Estimate=co[,1], SE=co[,2], Statistic=co[,3], P_value=co[,4],
                      CI_lower=co[,1]-q*co[,2],CI_upper=co[,1]+q*co[,2],row.names=NULL)
  if(fam$link=="log") coeff$Percent_change <- ifelse(coeff$Term=="(Intercept)", NA_real_, 100*expm1(coeff$Estimate))
  a$Observed <- a[[response]]; a$Fitted <- fitted(model); a$Residual <- residuals(model,type="deviance")
  a$Cook <- cooks.distance(model); a$Leverage <- hatvalues(model)
  threshold <- 4/nrow(a); a$Influential <- is.finite(a$Cook)&a$Cook>threshold
  list(model=model,coeff=coeff,data=a,threshold=threshold,family=fam$family,link=fam$link,
       stats=data.frame(N=nrow(a),AIC=AIC(model),Residual_deviance=deviance(model),Residual_df=df.residual(model),
                        Dispersion=summary(model)$dispersion,Residual_lag1=lag_one(a$Residual)),
       formula=paste(deparse(f),collapse=" "))
}