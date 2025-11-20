# ESCI 620 – Project Assignment 5
# Predictive Analytics at Twanoh Mooring
# Regression: Predict seawater CO2 from air CO2

library(tidyverse)

# 1. Load Data -------------------------------------------------------------

twanoh <- read_csv("TWANOH_MOORING_CLEANED_20251107.csv")

# 2. Prepare the modeling dataset -----------------------------------------

twanoh_mod <- twanoh %>%
  filter(!is.na(xCO2_SW),
         !is.na(xCO2_Air),
         xCO2_SW > 0)

# 3. Train/test split ------------------------------------------------------

set.seed(620)
train_index <- sample(nrow(twanoh_mod), size = 0.8 * nrow(twanoh_mod))

train_data <- twanoh_mod[train_index, ]
test_data  <- twanoh_mod[-train_index, ]

# 4. Fit the regression model ---------------------------------------------

lm_fit <- lm(log10(xCO2_SW) ~ xCO2_Air, data = train_data)

summary(lm_fit)

# 5. Predict on test set ---------------------------------------------------

test_data$log10_obs  <- log10(test_data$xCO2_SW)
test_data$log10_pred <- predict(lm_fit, newdata = test_data)

# 6. MANUAL RMSE and R-squared --------------------------------------------

rmse_manual <- sqrt(mean((test_data$log10_obs - test_data$log10_pred)^2))
rmse_manual

sst <- sum((test_data$log10_obs - mean(test_data$log10_obs))^2)
sse <- sum((test_data$log10_obs - test_data$log10_pred)^2)
rsq_manual <- 1 - (sse / sst)
rsq_manual

# 7. Diagnostic Plot -------------------------------------------------------

ggplot(train_data, aes(x = xCO2_Air, y = xCO2_SW)) +
  geom_point() +
  geom_smooth(method = "lm", color = "blue") +
  scale_y_log10() +
  labs(
    title = "Air vs. Seawater CO₂ at Twanoh Mooring",
    x = "Air CO₂ (µatm)",
    y = "Seawater CO₂ (µatm, log scale)"
  )
