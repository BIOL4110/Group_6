# Figures

# Load libraries
library(dplyr)
library(ggplot2)
library(tidyr)

# Figure 1 for hypothesis 1

# Load clean data 
choice <- read.csv("CleanChoiceData.csv")

# Keep relevant nudibranchs
choice_data <- choice |>
  filter(Bleached_choice_17hrs %in% c("H", "B"))

# Organize data
choice_summary <- choice_data |>
  pivot_longer(
    cols = c(Bleached_choice_45min, Bleached_choice_17hrs),
    names_to = "Time",
    values_to = "Choice"
  ) |>
  mutate(
    Choice = case_when(
      Choice == "H" ~ "Healthy",
      Choice == "B" ~ "Bleached",
      TRUE ~ "No Choice"
    )
  ) |>
  count(Time, Choice) |>
  group_by(Time) |>
  mutate(Percent = n / sum(n) * 100) |>
  ungroup()

# Put 45 mins first and 17 hr second
choice_summary$Time <- factor(
  choice_summary$Time,
  levels = c("Bleached_choice_45min", "Bleached_choice_17hrs"),
  labels = c("45 mins", "17 hr")
)

# Graph
ggplot(choice_summary, aes(x = Choice, y = Percent, fill = Choice)) +
  geom_col() +
  geom_text(aes(label = paste0(round(Percent, 1), "%")),
            vjust = -0.5) +
  facet_wrap(~Time) +
  labs(
    title = "Nudibranch Coral Preference",
    x = "Coral Choice",
    y = "Nudibranchs (%)"
  ) +
  scale_fill_viridis_d(option = "plasma") +
  theme_bw() +
  theme(legend.position = "none")
