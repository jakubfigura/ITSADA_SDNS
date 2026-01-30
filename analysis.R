library(tidyverse)
data <- read.csv('clean_data_chatbots.csv')
summary(data$PEU)


ind_var <- as.factor(data$Q5)

model <- aov(data$S ~ ind_var)
summary(model)


plot_data <- data %>%
  group_by(Q5) %>%
  summarise(
    mean_val = mean(S, na.rm = TRUE),
    se = sd(S, na.rm = TRUE) / sqrt(n())
  )


ggplot(plot_data, aes(x = Q5, y = mean_val, fill = Q5)) +
  geom_bar(stat = "identity", color = "black", width = 0.7) +
  geom_errorbar(aes(ymin = mean_val - se, ymax = mean_val + se), width = 0.2) +
  theme_classic() +
  labs(
    title = "Effect of conditions on Social Presence",
    x = "Conditions",
    y = "MEAN Social Presence"
  ) +
  theme(legend.position = "none")