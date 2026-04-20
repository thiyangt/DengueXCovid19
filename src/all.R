# -----------------------------
# Libraries
# -----------------------------
library(dplyr)
library(car)
library(emmeans)
library(lme4)


# -----------------------------
# 1. Linear model 
# -----------------------------
#fit_lm <- lm(log(RMSE) ~ model * type + district,
             data = full_dataset_clean)

# Type II ANOVA
#anova_lm <- Anova(fit_lm, type = "II")
#print(anova_lm)

# Residual diagnostics
#res <- residuals(fit_lm)
#fitted_vals <- fitted(fit_lm)
#plot(fitted_vals, res, xlab = "Fitted values", ylab = "Residuals", main = "Residuals vs Fitted")
#abline(h = 0, col = "red", lty = 2)
#qqnorm(res); qqline(res, col = "red")
#shapiro.test(res)

# Linear model
#res_lm <- residuals(fit_lm)
#fitted_lm <- fitted(fit_lm)

#res_df_lm <- data.frame(Fitted = fitted_lm,
#                        Residuals = res_lm)

#p1 <- ggplot(res_df_lm, aes(x = Fitted, y = Residuals)) +
#  geom_point(alpha = 0.6) +
#  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  #theme_minimal() +
#  labs(title = "Residuals vs Fitted",
#       x = "Fitted values",
#       y = "Residuals")
# Linear model Q-Q
#p2 <- ggplot(res_df_lm, aes(sample = Residuals)) +
#  stat_qq() +
#  stat_qq_line(color = "red") +
  #theme_minimal() +
#  labs(title = "Q-Q Plot of Residuals")
#p1|p2

library(dplyr)

# Best combination per district
library(dplyr)

best_combination <- full_dataset_clean %>%
  dplyr::group_by(district) %>%
  dplyr::arrange(RMSE) %>%        # sort by RMSE
  dplyr::slice_head(n = 1) %>%    # pick the minimum RMSE
  dplyr::select(district, model, type, RMSE) %>%
  dplyr::ungroup()

best_combination


library(MASS)

fit_robust <- rlm(log(RMSE) ~ model * type + district,
                  data = full_dataset_clean)

summary(fit_robust)
library(car)
Anova(fit_robust, type = "II")  # Type II ANOVA
emm <- emmeans(fit_robust, ~ model * type | district)
pairs(emm, adjust = "tukey")
