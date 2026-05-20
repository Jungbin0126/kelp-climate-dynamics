sst_kelp_lag <- sst_kelp %>%
  arrange(year, quarter) %>%
  mutate(
    sst_lag1 = lag(mean_sst, 1),
    sst_lag2 = lag(mean_sst, 2),
    sst_lag3 = lag(mean_sst, 3),
    sst_lag4 = lag(mean_sst, 4)
  )

# Lag 0
m0 <- lm(mean_area ~ mean_sst, data = sst_kelp)
summary(m0)

# Lagged models
m1 <- lm(mean_area ~ sst_lag1, data = sst_kelp_lag)
m2 <- lm(mean_area ~ sst_lag2, data = sst_kelp_lag)
m3 <- lm(mean_area ~ sst_lag3, data = sst_kelp_lag)
m4 <- lm(mean_area ~ sst_lag4, data = sst_kelp_lag)

summary(m1)
summary(m2)
summary(m3)
summary(m4)

# 

extract_lm <- function(model, x_name){
  s <- summary(model)
  data.frame(
    Model = x_name,
    Beta = unname(coef(model)[2]),
    SE = s$coefficients[2, 2],
    t = s$coefficients[2, 3],
    p = s$coefficients[2, 4],
    R2 = s$r.squared,
    AdjR2 = s$adj.r.squared,
    n = length(model$fitted.values)
  )
}

results_table <- rbind(
  extract_lm(m0, "SST (same quarter)"),
  extract_lm(m1, "SST lag 1 quarter"),
  extract_lm(m2, "SST lag 2 quarters"),
  extract_lm(m3, "SST lag 3 quarters"),
  extract_lm(m4, "SST lag 4 quarters")
)

results_table$Beta  <- round(results_table$Beta, 3)
results_table$SE    <- round(results_table$SE, 3)
results_table$t     <- round(results_table$t, 3)
results_table$R2    <- round(results_table$R2, 3)
results_table$AdjR2 <- round(results_table$AdjR2, 3)
results_table$p     <- signif(results_table$p, 3)

results_table