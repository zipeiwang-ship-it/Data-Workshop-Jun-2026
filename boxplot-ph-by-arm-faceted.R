# Boxplot: Vaginal pH by Treatment Arm, faceted by Time Point
# Violet & blue colour theme with grid

library(tidyverse)
library(here)

# ── Load data ───────────────────────────────────────────────────────────────
df <- read_csv(here("data/instructional_dataset",
                    "02_visit_clinical_measurements_UKZN_workshop_2023.csv"))

# ── Prepare the data ────────────────────────────────────────────────────────
# Turn time_point into a factor so the panels appear in chronological order
df <- df |>
  mutate(time_point = factor(time_point,
                             levels = c("baseline", "week_1", "week_7")))

# ── Build the plot ──────────────────────────────────────────────────────────
ggplot(df, aes(x = arm, y = ph, colour = arm, fill = arm)) +
  geom_boxplot(alpha = 0.3, outlier.colour = "grey40") +

  # Violet & blue colour palette
  scale_colour_manual(values = c("treatment" = "#7B3FA0",   # violet
                                  "placebo"   = "#3A86FF"),   # blue
                      name = "Arm") +
  scale_fill_manual(values = c("treatment" = "#7B3FA0",
                                 "placebo"   = "#3A86FF"),
                    name = "Arm") +

  # Facet in chronological order
  facet_wrap(~ time_point) +

  # Labels
  labs(x = "Treatment Arm",
       y = "Vaginal pH") +

  # Theme with grid and larger panel labels
  theme_bw() +
  theme(strip.text = element_text(size = 12))   # panel name font size 12
