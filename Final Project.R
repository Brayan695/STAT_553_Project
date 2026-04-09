library(ggplot2)
library(ggbeeswarm)
library(tidyr)
library(dplyr)

PCS1_long = data.frame(
  scenario = rep(1:12, times = 3),
  method = rep(c("3+3", "CRM", "BOIN"), each = 12),
  PCS = c(
    c(25.2,28.7,35.6,23.3,35.2,46.9,39.5,31.7,52.7,77.6,49.1,36.2),
    c(21,39,52,34,51,63,54,35,80,91,55,30),
    c(22.2,43.6,48.3,35.2,43.4,56.3,46.8,46.5,52.1,74.8,67.2,40.8)
  )
)

alloc1_long = data.frame(
  scenario = rep(1:12, times = 3),
  method = rep(c("3+3", "CRM", "BOIN"), each = 12),
  patients = c(
    c(10,12,10,9,8,9,7,8,7,8,15,7),
    c(7,14,12,10,10,12,9,8,13,16,18,9),
    c(6,15,12,10,9,11,8,9,8,11,19,9)
  )
)

PCS2_long = data.frame(
  scenario = rep(1:12, times = 3),
  method = rep(c("3+3", "CRM", "BOIN"), each = 12),
  PCS = c(
    c(33.7,13,28.8,23,24.3,31.9,26.8,20.7,28.2,59.5,34.9,20.3),
    c(54,38,58,41,55,64,57,47,60,80,56,44),
    c(60.5,26.8,54.2,39.9,50.4,67.4,54.2,40.3,66.8,94.6,65,44.1)
  )
)

alloc2_long = data.frame(
  scenario = rep(1:12, times = 3),
  method = rep(c("3+3", "CRM", "BOIN"), each = 12),
  patients = c(
    c(16,8,11,10,8,9,7,6,6,8,16,5),
    c(17,9,12,10,11,13,10,9,10,13,18,7),
    c(18,8,13,11,11,13,10,8,11,15,18,7)
  )
)

ggplot(PCS1_long, aes(x = method, y = PCS)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = PCS), size = 2.8, alpha = 0.9, width = 0.18) +
  scale_color_gradient(low = "lightyellow", high = "red3") +
  labs(
    title = "Selection Accuracy (Target = 0.2)",
    x = "Method",
    y = "PCS (%)",
    color = "PCS"
  ) +
  theme_minimal()


ggplot(alloc1_long, aes(x = method, y = patients)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = patients), size = 2.8, alpha = 0.9, width = 0.18) +
  scale_color_gradient(low = "lightyellow", high = "red3") +
  labs(
    title = "Allocation Accuracy (Target = 0.2)",
    x = "Method",
    y = "# Patients",
    color = "# Patients"
  ) +
  theme_minimal()


ggplot(PCS2_long, aes(x = method, y = PCS)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = PCS), size = 2.8, alpha = 0.9, width = 0.18) +
  scale_color_gradient(low = "lightyellow", high = "red3") +
  labs(
    title = "Selection Accuracy (Target = 0.3)",
    x = "Method",
    y = "PCS (%)",
    color = "PCS"
  ) +
  theme_minimal()


ggplot(alloc2_long, aes(x = method, y = patients)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = patients), size = 2.8, alpha = 0.9, width = 0.18) +
  scale_color_gradient(low = "lightyellow", high = "red3") +
  labs(
    title = "Allocation Accuracy (Target = 0.3)",
    x = "Method",
    y = "# Patients",
    color = "# Patients"
  ) +
  theme_minimal()

sel_above_02 = data.frame(
  scenario = 1:12,
  three_three = c(6.1, 44.3, 26.8, 37.9, 24.4, 15.1, 21.0, 31.9, 0.0, 0.0, 18.7, 39.0),
  CRM = c(1.0, 40.0, 25.0, 44.0, 20.0, 12.0, 17.0, 49.0, 0.0, 0.0, 19.0, 66.0),
  BOIN = c(2.0, 40.4, 23.7, 34.2, 19.4, 11.7, 15.4, 24.8, 0.0, 0.0, 11.5, 39.0)
)

alloc_above_02 = data.frame(
  scenario = 1:12,
  three_three = c(2,7,5,6,5,4,3,4,0,0,5,6),
  CRM = c(2,12,8,10,6,5,4,9,0,0,8,14),
  BOIN = c(2,11,6,8,5,4,3,5,0,0,6,7)
)

sel_above_03 = data.frame(
  scenario = 1:12,
  three_three = c(10.0, 16.4, 9.3, 13.2, 8.1, 5.3, 6.2, 9.8, 0.0, 0.0, 8.4, 2.8),
  CRM = c(22.0, 56.0, 29.0, 45.0, 28.0, 20.0, 27.0, 32.0, 0.0, 0.0, 10.0, 9.0),
  BOIN = c(22.0, 37.2, 26.1, 36.5, 25.2, 14.5, 22.0, 30.3, 0.0, 0.0, 17.5, 13.4)
)

alloc_above_03 = data.frame(
  scenario = 1:12,
  three_three = c(3,4,3,3,2,2,2,2,0,0,3,1),
  CRM = c(9,15,9,12,8,8,7,7,0,0,6,3),
  BOIN = c(9,11,8,9,6,5,5,5,0,0,8,3)
)

sel_above_02_long = sel_above_02 %>%
  pivot_longer(cols = -scenario, names_to = "method", values_to = "value")

alloc_above_02_long = alloc_above_02 %>%
  pivot_longer(cols = -scenario, names_to = "method", values_to = "value")

sel_above_03_long = sel_above_03 %>%
  pivot_longer(cols = -scenario, names_to = "method", values_to = "value")

alloc_above_03_long = alloc_above_03 %>%
  pivot_longer(cols = -scenario, names_to = "method", values_to = "value")

sel_above_02_long$method = factor(sel_above_02_long$method,
                                  levels = c("three_three", "CRM", "BOIN"),
                                  labels = c("3+3", "CRM", "BOIN")
)

alloc_above_02_long$method = factor(alloc_above_02_long$method,
                                    levels = c("three_three", "CRM", "BOIN"),
                                    labels = c("3+3", "CRM", "BOIN")
)

sel_above_03_long$method = factor(sel_above_03_long$method,
                                  levels = c("three_three", "CRM", "BOIN"),
                                  labels = c("3+3", "CRM", "BOIN")
)

alloc_above_03_long$method = factor(alloc_above_03_long$method,
                                    levels = c("three_three", "CRM", "BOIN"),
                                    labels = c("3+3", "CRM", "BOIN")
)

ggplot(alloc_above_02_long, aes(x = method, y = value)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = value), width = 0.18, size = 2.8, alpha = 0.9) +
  labs(
    title = "Patients Assigned Above the MTD (Target = 0.2)",
    x = "Method",
    y = "Average # Patients Above MTD",
    color = "Patients"
  ) +
  theme_minimal()

ggplot(sel_above_02_long, aes(x = method, y = value)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = value), width = 0.18, size = 2.8, alpha = 0.9) +
  labs(
    title = "Selection Percentage Above the MTD (Target = 0.2)",
    x = "Method",
    y = "Selection % Above MTD",
    color = "Selection %"
  ) +
  theme_minimal()

ggplot(alloc_above_03_long, aes(x = method, y = value)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = value), width = 0.18, size = 2.8, alpha = 0.9) +
  labs(
    title = "Patients Assigned Above the MTD (Target = 0.3)",
    x = "Method",
    y = "Average # Patients Above MTD",
    color = "Patients"
  ) +
  theme_minimal()

ggplot(sel_above_03_long, aes(x = method, y = value)) +
  geom_violin(aes(fill = method), trim = FALSE, alpha = 0.35, color = "gray30") +
  geom_boxplot(width = 0.10, outlier.shape = NA, alpha = 0.5) +
  geom_quasirandom(aes(color = value), width = 0.18, size = 2.8, alpha = 0.9) +
  labs(
    title = "Selection Percentage Above the MTD (Target = 0.3)",
    x = "Method",
    y = "Selection % Above MTD",
    color = "Selection %"
  ) +
  theme_minimal()
