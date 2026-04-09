# Objective 3: Joint Risk Analysis

library(ggplot2)

joint_risk_results <- data.frame()

for (s in seasons) {

    u <- pevd(seasonal_extremes$min_prec[seasonal_extremes$season==s],
              loc=fits_GEV_precip[[s]]$results$par["location"],
              scale=fits_GEV_precip[[s]]$results$par["scale"],
              shape=fits_GEV_precip[[s]]$results$par["shape"])

    v <- 1 - pevd(seasonal_extremes$max_temp[seasonal_extremes$season==s],
                  loc=fits_GEV_temp[[paste0("Temp_", s)]]$results$par["location"],
                  scale=fits_GEV_temp[[paste0("Temp_", s)]]$results$par["scale"],
                  shape=fits_GEV_temp[[paste0("Temp_", s)]]$results$par["shape"])

    cop <- results[[s]]$model

    prob_joint <- BiCopCDF(0.10, 0.90, family=cop$family, par=cop$par)

    joint_risk_results <- rbind(joint_risk_results,
                                 data.frame(season=s,
                                            prob_joint=prob_joint,
                                            tail_dependence=results[[s]]$lambda_upper))
}

print(joint_risk_results)
