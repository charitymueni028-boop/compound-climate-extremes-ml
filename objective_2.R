# Objective 2: Copula Analysis

library(VineCopula)
library(dplyr)

results <- list()

for (s in seasons) {

    d_probs <- pevd(seasonal_extremes$min_prec[seasonal_extremes$season==s],
                    loc=fits_GEV_precip[[s]]$results$par["location"],
                    scale=fits_GEV_precip[[s]]$results$par["scale"],
                    shape=fits_GEV_precip[[s]]$results$par["shape"])

    h_probs <- 1 - pevd(seasonal_extremes$max_temp[seasonal_extremes$season==s],
                        loc=fits_GEV_temp[[paste0("Temp_", s)]]$results$par["location"],
                        scale=fits_GEV_temp[[paste0("Temp_", s)]]$results$par["scale"],
                        shape=fits_GEV_temp[[paste0("Temp_", s)]]$results$par["shape"])

    u <- d_probs
    v <- h_probs

    fit <- BiCopSelect(u, v, familyset=1:10)

    results[[s]] <- list(model=fit,
                         lambda_upper=BiCopLambda(u, v, fit$family, fit$par))
}
