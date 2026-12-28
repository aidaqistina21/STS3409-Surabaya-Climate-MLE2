# data clean 

climate_vars <- c("Surface_Skin_Temperature_C", "Solar_Radiation_W_m2", "Wind_Speed_m_s")
climate_labels <- setNames(c("Surface skin temperature (°C)", "Solar radiation (W/m²)", "Wind speed (m/s)"), climate_vars)
var_choices <- setNames(climate_vars, unname(climate_labels))
label_for <- function(x) unname(climate_labels[x])
load_climate_data <- function(path = "Surabaya_GLDAS_Daily_1955_2014.csv") {
  d <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  stopifnot(all(c("Date", climate_vars) %in% names(d)))
  d$Date <- as.Date(d$Date, format = "%Y-%m-%d")
  if (anyNA(d$Date) || anyDuplicated(d$Date)) stop("Invalid or duplicate dates in CSV")
  for (v in climate_vars) {
    d[[v]] <- as.numeric(d[[v]])
    if (any(!is.finite(d[[v]]))) stop(paste("Non-finite data in", v))
  }
  d <- d[order(d$Date), c("Date", climate_vars)]
  d$Year <- as.integer(format(d$Date, "%Y"))
  d$Month <- as.integer(format(d$Date, "%m"))
  d$Decade <- factor(paste0(d$Year %/% 10L * 10L, "s"))
  d$Season <- factor(ifelse(d$Month %in% c(11,12,1:4), "Wet", "Dry"), levels = c("Wet", "Dry"))
  # Wet: Nov-Dec of previous year plus Jan-Apr; Dry: May-Oct of ending year.
  d$SeasonYear <- d$Year + as.integer(d$Month >= 11)
  d
}
lag_one <- function(x) {
  x <- as.numeric(x)
  if (length(x) < 3L || sd(x) == 0) return(NA_real_)
  cor(head(x, -1), tail(x, -1))
}
annual_means <- function(d) {
  a <- aggregate(d[climate_vars], list(Year = d$Year), mean)
  counts <- table(d$Year)
  a$Days <- as.integer(counts[as.character(a$Year)])
  expected <- as.integer(as.Date(paste0(a$Year+1,"-01-01"))-as.Date(paste0(a$Year,"-01-01")))
  # Use complete calendar years for inferential comparisons.
  a <- a[a$Days == expected, ]
  a$Decade <- if(nrow(a)) factor(paste0(a$Year %/% 10L * 10L, "s")) else factor(character())
  a[order(a$Year), ]
}
seasonal_means <- function(d) {
  a <- aggregate(d[climate_vars], list(Year=d$SeasonYear, Season=d$Season), mean)
  cnt <- aggregate(rep(1L, nrow(d)), list(Year=d$SeasonYear, Season=d$Season), sum)
  names(cnt)[3] <- "Days"
  a <- merge(a, cnt, by=c("Year","Season"))
  start <- as.Date(ifelse(a$Season=="Wet", paste0(a$Year-1,"-11-01"), paste0(a$Year,"-05-01")))
  end <- as.Date(ifelse(a$Season=="Wet", paste0(a$Year,"-05-01"), paste0(a$Year,"-11-01")))
  a <- a[a$Days == as.integer(end-start), ]
  a$Season <- factor(a$Season, levels=c("Wet","Dry"))
  a$Decade <- factor(paste0(a$Year %/% 10L * 10L,"s"))
  a[order(a$Year,a$Season), ]
}