# =========================================
# Framingham ML Tutorial
# Module 2: Dataset Exploration
# =========================================

library(tidyverse)
library(janitor)
library(skimr)

df <- read_csv("data/Framingham Dataset.csv"
)

glimpse(df)

skim(df)

summary(df)

# =========================================
# Missing Data Assessment
# =========================================

missing_summary <- data.frame(
  Variable = names(df),
  Missing = colSums(is.na(df)),
  Missing_Percent = round(100 * colSums(is.na(df)) / nrow(df), 2)
)

missing_summary <- missing_summary %>%
  arrange(desc(Missing_Percent))

missing_summary

write.csv(
  missing_summary,
  "Outputs/Tables/missing_data_summary.csv",
  row.names = FALSE
)

# Missing data plot
missing_plot <- missing_summary %>%
  filter(Missing > 0) %>%
  ggplot(aes(
    x = reorder(Variable, Missing_Percent),
    y = Missing_Percent
  )) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Percentage Missing Data by Variable",
    x = "",
    y = "Missing (%)"
  ) +
  theme_bw()

missing_plot

ggsave(
  "Outputs/Figures/missing_data_plot.png",
  plot = missing_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# =========================================
# Outcome Distribution / Class Imbalance
# =========================================

cvd_distribution <- df %>%
  count(CVD) %>%
  mutate(
    Percent = round(100 * n / sum(n), 1)
  )

cvd_distribution

write.csv(
  cvd_distribution,
  "Outputs/Tables/cvd_distribution.csv",
  row.names = FALSE
)

cvd_plot <- ggplot(
  cvd_distribution,
  aes(
    x = factor(CVD),
    y = n
  )
) +
  geom_col() +
  labs(
    title = "Distribution of Cardiovascular Disease Outcome",
    x = "CVD",
    y = "Count"
  ) +
  theme_bw()

cvd_plot

ggsave(
  "Outputs/Figures/cvd_distribution.png",
  plot = cvd_plot,
  width = 6,
  height = 5,
  dpi = 300
)
