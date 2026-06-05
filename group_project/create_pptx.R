# ============================================================
# Create PowerPoint Presentation from Yogurt Study Data
# ============================================================
# Run this script to generate a PPTX with all data tables,
# summaries, and plots from the data dictionary.
# ============================================================

library(tidyverse)
library(officer)
library(flextable)
library(here)
library(gtsummary)
library(ggpubr)

# ---- Load data (same as the qmd file) ----
data_dir <- "data/group_a_yogurt"

sample_ids <- read_csv(file.path(data_dir, "00_sample_ids_yogurt.csv"))
metadata   <- read_csv(file.path(data_dir, "01_participant_metadata_yogurt.csv"))
qpcr       <- read_csv(file.path(data_dir, "02_qpcr_results_yogurt.csv"))
luminex    <- read_csv(file.path(data_dir, "03_luminex_results_yogurt.csv"))

# ---- Join all tables ----
full_data <- sample_ids |>
  left_join(metadata, by = "pid", suffix = c("_sample", "_meta")) |>
  left_join(qpcr, by = "sample_id") |>
  left_join(luminex, by = "sample_id")

luminex_total <- full_data |> 
  select(sample_id, arm_sample, time_point, cytokine, conc) |> 
  pivot_wider(names_from = cytokine, values_from = conc)

# ---- Build cytokine data for plotting ----
cytokine_data <- luminex_total |>
  left_join(sample_ids |> select(sample_id, pid), by = "sample_id") |>
  select(pid, time_point, arm_sample, `IL-1a`, `IL-6`, `IL-8`, `IP-10`, `MIG`, `MIP-3a`) |>
  mutate(time_point = factor(time_point, levels = c("baseline", "after_antibiotic"))) |>
  pivot_longer(cols = `IL-1a`:`MIP-3a`, names_to = "cytokine", values_to = "conc")

# ---- Create the facet plot ----
pval_table <- cytokine_data |>
  group_by(cytokine, arm_sample) |>
  group_modify(~ {
    paired <- .x |>
      select(pid, time_point, conc) |>
      pivot_wider(names_from = time_point, values_from = conc)
    tibble(p_value = suppressWarnings(
      wilcox.test(paired$baseline, paired$after_antibiotic,
                  paired = TRUE)$p.value
    ))
  }) |>
  mutate(
    arm_label = recode(arm_sample,
      "unchanged_diet" = "Unchanged Diet",
      "yogurt" = "Yogurt"
    ),
    label = paste0(arm_label, ": p = ", signif(p_value, 2))
  ) |>
  group_by(cytokine) |>
  summarise(
    label = paste(label, collapse = "\n"),
    .groups = "drop"
  )

cytokine_plot <- cytokine_data |>
  ggplot(aes(x = time_point, y = conc, colour = arm_sample)) +
  geom_line(aes(group = pid), colour = "grey50", linewidth = 0.3) +
  geom_point(size = 1.5, position = position_dodge(width = 0.1)) +
  facet_wrap(~ cytokine, scales = "free_y", labeller = label_value) +
  labs(x = "", y = "Concentration (pg/mL)", colour = "Arm") +
  scale_x_discrete(labels = c("Baseline", "After Antibiotics")) +
  scale_colour_discrete(labels = c("Unchanged Diet", "Yogurt")) +
  geom_text(data = pval_table,
            aes(label = label),
            x = 1.5, y = Inf, vjust = 2, hjust = 0.5,
            size = 3, inherit.aes = FALSE) +
  theme_minimal() +
  theme(
    legend.position = "right", legend.title.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.background = element_rect(fill = "grey95", colour = NA)
  )

# ============================================================
# Build the PowerPoint
# ============================================================

# Helper: add a slide with a title and body content
add_content_slide <- function(pptx, title, body_text = NULL, 
                               table_obj = NULL, plot_obj = NULL,
                               body_size = 14) {
  pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
  
  # Set title
  pptx <- ph_with(pptx, value = title, location = ph_location_type("title"))
  
  # Place body text if provided
  if (!is.null(body_text)) {
    pptx <- ph_with(pptx, value = body_text, 
                    location = ph_location_type("body"))
  }
  
  # Place table if provided (replaces body)
  if (!is.null(table_obj)) {
    pptx <- ph_with(pptx, value = table_obj,
                    location = ph_location_type("body"))
  }
  
  # Place plot if provided (replaces body)
  if (!is.null(plot_obj)) {
    pptx <- ph_with(pptx, value = plot_obj,
                    location = ph_location_type("body"))
  }
  
  pptx
}

# Helper: make a nice flextable from a data frame
make_ft <- function(df, font_size = 11) {
  df |>
    flextable() |>
    theme_vanilla() |>
    fontsize(size = font_size, part = "all") |>
    autofit()
}

# ---- Start PowerPoint ----
pptx <- read_pptx()

# ---- Slide 1: Title ----
pptx <- add_slide(pptx, layout = "Title Slide", master = "Office Theme")
pptx <- ph_with(pptx, value = "Group A — Yogurt Study Data Dictionary",
                location = ph_location_type("ctrTitle"))
pptx <- ph_with(pptx, 
                value = "What each dataset contains and what every column means",
                location = ph_location_type("subTitle"))

# ---- Slide 2: Data Sources Overview ----
data_source_text <- paste0(
  "This study examined 51 participants across two time points ",
  "(baseline and after antibiotics) in two study arms ",
  "(yogurt and unchanged diet).\n\n",
  "Data is stored in 4 CSV files:\n",
  "• 00_sample_ids_yogurt.csv — 102 samples, links participants to samples\n",
  "• 01_participant_metadata_yogurt.csv — 51 participants, demographics\n",
  "• 02_qpcr_results_yogurt.csv — 102 samples, bacterial quantification\n",
  "• 03_luminex_results_yogurt.csv — 1020 rows, 10 cytokine measurements per sample"
)

pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "Data Sources", location = ph_location_type("title"))
pptx <- ph_with(pptx, value = data_source_text, location = ph_location_type("body"))

# ---- Slide 3: Sample IDs ----
pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "File 1: Sample IDs", location = ph_location_type("title"))

sample_id_cols <- data.frame(
  Column = c("pid", "time_point", "arm", "sample_id"),
  Type = c("character", "character", "character", "character"),
  Meaning = c(
    "Participant ID (links to metadata)",
    "baseline = before antibiotics, after_antibiotic = after antibiotics",
    "Study group: yogurt or unchanged_diet",
    "Unique sample ID (UNCH / YOG prefix)"
  )
)
pptx <- ph_with(pptx, value = make_ft(sample_id_cols),
                location = ph_location_type("body"))

# ---- Slide 4: Participant Metadata ----
metadata_cols <- data.frame(
  Column = c("pid", "arm", "days_since_last_sex", "birth_control",
             "age", "education", "sex"),
  Type = c("character", "character", "double", "character",
           "double", "character", "character"),
  Meaning = c(
    "Participant ID",
    "yogurt or unchanged_diet",
    "Days since last sexual intercourse at enrolment",
    "no hormonal birth control or Depoprovera",
    "Age in years",
    "Highest education level (4 categories)",
    "All participants: female"
  )
)
pptx <- ph_with(pptx, value = "File 2: Participant Metadata",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = make_ft(metadata_cols),
                location = ph_location_type("body"))

# ---- Slide 5: Demographics Summary ----
demo_summary <- metadata |>
  group_by(arm) |>
  summarise(
    n = n(),
    mean_age = round(mean(age, na.rm = TRUE), 1),
    mean_days_since_sex = round(mean(days_since_last_sex, na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  rename(
    Arm = arm,
    Participants = n,
    `Mean Age` = mean_age,
    `Mean Days Since Sex` = mean_days_since_sex
  )

pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "Demographics by Study Arm",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = make_ft(demo_summary),
                location = ph_location_type("body"))

# ---- Slide 6: qPCR Results ----
qpcr_cols <- data.frame(
  Column = c("sample_id", "qpcr_bacteria", "qpcr_crispatus", "qpcr_iners"),
  Type = c("character", "double", "double", "double"),
  Meaning = c(
    "Unique sample ID",
    "Total bacterial load",
    "Lactobacillus crispatus (good bacterium)",
    "Lactobacillus iners (less protective)"
  )
)
pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "File 3: qPCR Results",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = make_ft(qpcr_cols),
                location = ph_location_type("body"))

# ---- Slide 7: qPCR Distribution ----
qpcr_dist <- qpcr |>
  pivot_longer(-sample_id, names_to = "measure", values_to = "value") |>
  group_by(measure) |>
  summarise(
    Min = round(min(value, na.rm = TRUE), 0),
    Median = round(median(value, na.rm = TRUE), 0),
    Mean = round(mean(value, na.rm = TRUE), 0),
    Max = round(max(value, na.rm = TRUE), 0),
    `% Zero` = round(mean(value == 0, na.rm = TRUE) * 100, 1),
    .groups = "drop"
  ) |>
  rename(Measure = measure)

pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "qPCR Bacterial Distribution",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = make_ft(qpcr_dist),
                location = ph_location_type("body"))

# ---- Slide 8: Luminex Results ----
luminex_cols <- data.frame(
  Column = c("sample_id", "cytokine", "conc", "limits"),
  Type = c("character", "character", "double", "character"),
  Meaning = c(
    "Unique sample ID",
    "Cytokine name (10 measured)",
    "Concentration in pg/mL",
    "within limits or out of range"
  )
)
pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "File 4: Luminex Results",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = make_ft(luminex_cols),
                location = ph_location_type("body"))

# ---- Slide 9: Cytokine Range Summary ----
cytokine_ranges <- luminex |>
  count(cytokine, limits) |>
  pivot_wider(names_from = limits, values_from = n, values_fill = 0) |>
  rename(Cytokine = cytokine)

pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "Cytokine Measurements — Within vs Out of Range",
                location = ph_location_type("title"))

# Make it a nice flextable with a header label
cytokine_ft <- cytokine_ranges |>
  flextable() |>
  theme_vanilla() |>
  fontsize(size = 11, part = "all") |>
  autofit()
pptx <- ph_with(pptx, value = cytokine_ft, location = ph_location_type("body"))

# ---- Slide 10: How Tables Connect ----
connection_text <- paste0(
  "The four tables connect through two key IDs:\n\n",
  "1. pid — joins sample_ids ↔ participant_metadata (participant info)\n\n",
  "2. sample_id — joins sample_ids ↔ qpcr_results ↔ luminex_results\n",
  "   (lab results for each sample)\n\n",
  "This is a many-to-many relationship at the cytokine level: ",
  "one sample has many cytokine rows, so when you join everything together, ",
  "each pid × time_point × cytokine combination gets its own row."
)

pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "How the Tables Connect",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = connection_text, location = ph_location_type("body"))

# ---- Slide 11: Participant Characteristics Table ----
# This one is tricky - gtsummary tables need to be converted to flextable
char_table <- metadata |>
  select(-pid, -sex) |>
  tbl_summary(by = arm,
    statistic = list(
      age ~ "{mean}({sd})",
      days_since_last_sex ~ "{mean}({sd})"),
    digits = list(age ~ 1, days_since_last_sex ~ 1),
    label = list(
      days_since_last_sex ~ "Days Since Last Sex",
      birth_control ~ "Birth Control",
      age ~ "Age",
      education ~ "Education"
    )
  ) |>
  add_p(test = list(age ~ "t.test", days_since_last_sex ~ "t.test")) |>
  add_overall() |>
  bold_labels() |>
  modify_header(
    stat_1 ~ "**Unchanged Diet**",
    stat_2 ~ "**Yogurt**",
    label ~ "**Characteristics**"
  )

# Convert gtsummary to flextable for PowerPoint
char_ft <- char_table |> 
  as_flex_table() |>
  fontsize(size = 11, part = "all") |>
  autofit()

pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "Participant Characteristics by Arm",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = char_ft, location = ph_location_type("body"))

# ---- Slide 12: Cytokine Facet Plot ----
pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
pptx <- ph_with(pptx, value = "Cytokine Levels by Time Point and Arm",
                location = ph_location_type("title"))
pptx <- ph_with(pptx, value = cytokine_plot, location = ph_location_type("body"))

# ---- Save the PowerPoint ----
output_path <- file.path("group_project", "yogurt_study_presentation.pptx")
print(pptx, target = output_path)

cat("PowerPoint saved to:", output_path, "\n")