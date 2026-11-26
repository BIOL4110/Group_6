# Figures

# Load libraries
library(dplyr)
library(ggplot2)
library(tidyr)
library(broom)
library(tidyverse)
library(ggpattern)


### Figure 1 for hypothesis 1

# Load clean data 
choice <- read.csv("Data/Clean Data/CleanChoiceData.csv")

# Keep relevant nudibranchs
choice_data <- choice |>
  filter(Bleached_choice_17hrs %in% c("H", "B"))

# Organize data
choice_summary <- choice_data |>
  pivot_longer(cols = c(Bleached_choice_45min, Bleached_choice_17hrs),
    names_to = "Time",
    values_to = "Choice") |>
  mutate(Choice = case_when(
      Choice == "H" ~ "Healthy",
      Choice == "B" ~ "Bleached",
      TRUE ~ "No Choice" )) |>
  count(Time, Choice) |>
  group_by(Time) |>
  mutate(Percent = n / sum(n) * 100) |>
  ungroup()

# Put 45 mins first and 17 hr second
choice_summary$Time <- factor(
  choice_summary$Time,
  levels = c("Bleached_choice_45min", "Bleached_choice_17hrs"),
  labels = c("45 mins", "17 hr"))

# H1 Graph
ggplot(choice_summary, aes(x = Choice, y = Percent, fill = Choice, pattern = Choice)) +
  geom_col_pattern() +
  geom_text(aes(label = paste0(round(Percent, 1), "%")), vjust = -0.5) +
  facet_wrap(~Time) +
  labs(x = "Coral Type", y = "Nudibranch Choice (%)") +
  scale_fill_viridis_d() +
  scale_pattern_manual(values = c("stripe", "circle", "none")) +
  theme_bw() +
  theme(legend.position = "none")

# Save
  ggsave("output/Figure1_H1.png",
       width = 8, height = 6, dpi = 300)

### Figure 2 for hypothesis 2

# Load cleaned data
growth <- read.csv("Data/Clean Data/CleanGrowthData.csv")

# Keep healthy and bleached coral
rus_data <- growth |>
  filter(Treatment %in% c("rus_healthy", "rus_bleached")) |>
  filter(!is.na(Mortality)) |>
  mutate(Treatment = factor(Treatment,
      levels = c("rus_healthy", "rus_bleached"),
      labels = c("Healthy rus", "Bleached rus")))

# Calculate mortality percentages
mortality_summary <- rus_data |>
  group_by(Treatment) |>
  summarise(Percent = mean(Mortality) * 100)

# H2 Graph
ggplot(mortality_summary,aes(x = Treatment, y = Percent, fill = Treatment, pattern = Treatment)) +
  geom_col_pattern() +
  geom_text(aes(label = paste0(round(Percent, 1), "%")), vjust = -0.5) +
  labs(x = "Coral Type", y = " Nudibranch Mortality (%)") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d()+
  scale_pattern_manual(values = c("stripe", "circle"))
# Save
ggsave("output/Figure2_H2.png",
       width = 8, height = 6, dpi = 300)

### Figure 3 for hypothesis 3

# Load cleaned data
growth_H3 <- read.csv("Data/Clean Data/TotalGrowthData.csv")

# Rename and order treatments
growth_H3 <- growth_H3 |>
  mutate(Treatment = factor(Treatment,
      levels = c("rus_healthy", "rus_bleached",
                 "lobata_healthy", "pulchra_healthy"),
      labels = c("Healthy rus", "Bleached rus",
                 "Healthy lobata", "Healthy pulchra")))
str(growth_H3)

# H3 Graph
ggplot(growth_H3,aes(x = fct_reorder(Treatment, Total_Growth_mm, .desc = TRUE), y = Total_Growth_mm, fill = Treatment)) +
  geom_boxplot(alpha = 0.6, outlier.shape = NA) +
  geom_jitter(position = position_jitter(width = 0.15, seed = 123), size = 1.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Coral Treatment",y = "Total Growth (mm)") +
  theme_bw() +
  scale_fill_viridis_d()+
  theme(legend.position = "none")
# Save
ggsave("output/Figure3_H3.png",
       width = 8, height = 6, dpi = 300)

## Figure for looking into coral they don't naturally feed on

# Load cleaned data
growth <- read.csv("Data/Clean Data/CleanGrowthData.csv")

# Keep healthy and bleached coral
mortality_data <- growth |>
  filter(Treatment %in% c("rus_healthy", "rus_bleached","pulchra_healthy")) |>
  filter(!is.na(Mortality)) |>
  mutate(Treatment = factor(Treatment,
                            levels = c("rus_healthy", "rus_bleached", "pulchra_healthy"),
                            labels = c("Healthy rus", "Bleached rus","Healthy pulchra")))

# Calculate mortality percentages
mortality_summary <- mortality_data |>
  group_by(Treatment) |>
  summarise(Percent = mean(Mortality) * 100)

#Graph
ggplot(mortality_summary,aes(x = Treatment, y = Percent, fill = Treatment, pattern = Treatment)) +
  geom_col_pattern() +
  geom_text(aes(label = paste0(round(Percent, 1), "%")), vjust = -0.5) +
  labs(x = "Coral Type", y = " Nudibranch Mortality (%)") +
  theme_bw() +
  theme(legend.position = "none") +
  scale_fill_viridis_d()+
  scale_pattern_manual(values = c("stripe", "circle","none"))
 
# Save
ggsave("output/Figure4_H3.png",
       width = 8, height = 6, dpi = 300)
