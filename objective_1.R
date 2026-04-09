# Objective 1: Univariate Extreme Value Analysis

library(dplyr)
library(extRemes)

seasons <- c("DJF","MAM","JJA","SON")
fits_GEV_precip <- list()
fits_GEV_temp   <- list()

for (s in seasons) {
    precip_vals <- seasonal_extremes %>% filter(season == s) %>% pull(min_prec)
    temp_vals   <- seasonal_extremes %>% filter(season == s) %>% pull(max_temp)

    if (length(precip_vals) > 3) {
        fits_GEV_precip[[s]] <- fevd(precip_vals, type="GEV", method="MLE")
    }
    if (length(temp_vals) > 3) {
        fits_GEV_temp[[paste0("Temp_", s)]] <- fevd(temp_vals, type="GEV", method="MLE")
    }
}

summary(fits_GEV_precip$DJF)
summary(fits_GEV_temp$Temp_DJF)
