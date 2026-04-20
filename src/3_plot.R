library(ggplot2)
library(dplyr)

# Compute mean log(RMSE)
interaction_data <- full_dataset_clean %>%
  group_by(model, type) %>%
  summarise(mean_logRMSE = mean(log(RMSE)), .groups = "drop")

# Plot
ggplot(interaction_data,
       aes(x = model,
           y = mean_logRMSE,
           color = type,
           group = type)) +
  geom_point(size = 3) +
  geom_line(size = 1) +
  labs(title = "Interaction Plot: Model × Type",
       x = "Model",
       y = "Mean log(RMSE)",
       color = "Type") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



library(ggplot2)
library(dplyr)

# Compute mean log(RMSE) for interaction plot
interaction_data <- full_dataset_clean %>%
  group_by(district, model, type) %>%
  summarise(mean_logRMSE = mean(log(RMSE)), .groups = "drop")

# Interaction plot
ggplot(interaction_data,
       aes(x = model,
           y = mean_logRMSE,
           color = type,
           group = type)) +
  geom_point(size = 2) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ district, ncol = 5,
             scales = "free") +
  labs(
    title = "Interaction Plot: Model × Type by District",
    x = "Model",
    y = "Mean log(RMSE)",
    color = "Type"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(size = 9)
  )


