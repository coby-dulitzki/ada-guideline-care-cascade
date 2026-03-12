# ==============================================================================
# Diabetes Guideline Concordance Analysis - Sankey Visualizations
# NHANES 2017-2018 Data
# Coby Dulitzki, MS
#
# Compares observed diabetes prescribing patterns against both 2017 and 2025
# ADA Standards of Care using alluvial/Sankey diagrams to visualize treatment
# gaps across patient risk profiles.
# ==============================================================================

library(haven)
library(tidyverse)
library(ggalluvial)

# ==============================================================================
# 1. Load NHANES 2017-2018 Datasets
# ==============================================================================
# Download data from: https://wwwn.cdc.gov/nchs/nhanes/continuousnhanes/default.aspx?BeginYear=2017
# Place .xpt files in the data/ directory

demo    <- read_xpt("data/DEMO_J.xpt")
diabetes <- read_xpt("data/DIQ_J.xpt")
medical <- read_xpt("data/MCQ_J.xpt")
meds    <- read_xpt("data/RXQ_RX_J.xpt")
bmi     <- read_xpt("data/BMX_J.xpt")
lab     <- read_xpt("data/BIOPRO_J.xpt")
a1c     <- read_xpt("data/GHB_J.xpt")
urine   <- read_xpt("data/ALB_CR_J.xpt")

# ==============================================================================
# 2. Create Diabetes Cohort
# ==============================================================================

t2d_cohort <- diabetes %>%
  filter(DIQ010 == 1) %>%
  select(SEQN, DIQ010, DIQ050)

# ==============================================================================
# 3. Classify Medications
# ==============================================================================
# NHANES provides drug names as text strings; we use pattern matching to
# identify medication classes relevant to ADA guideline evaluation.

metformin_drugs <- c("metformin", "glucophage", "fortamet", "glumetza", "riomet")
sglt2_drugs <- c("empagliflozin", "dapagliflozin", "canagliflozin", "ertugliflozin",
                 "jardiance", "farxiga", "invokana", "steglatro")
glp1_drugs <- c("semaglutide", "liraglutide", "dulaglutide", "exenatide", "lixisenatide",
                "ozempic", "victoza", "trulicity", "byetta", "adlyxin", "wegovy", "saxenda")
insulin_drugs <- c("insulin", "glargine", "degludec", "detemir", "lispro", "aspart",
                   "glulisine", "lantus", "levemir", "humalog", "novolog", "apidra")

diabetes_meds <- meds %>%
  filter(!is.na(RXDDRUG), RXDDRUG != "") %>%
  filter(str_detect(str_to_lower(RXDDRUG),
                    paste(c(metformin_drugs, sglt2_drugs, glp1_drugs, insulin_drugs),
                          collapse = "|"))) %>%
  select(SEQN, RXDDRUG)

# ==============================================================================
# 4. Merge Datasets and Create Medication Flags
# ==============================================================================

analysis_data <- t2d_cohort %>%
  left_join(demo %>% select(SEQN, RIDAGEYR, RIAGENDR, WTMEC2YR, SDMVPSU, SDMVSTRA), by = "SEQN") %>%
  left_join(medical %>% select(SEQN, MCQ160B, MCQ160C, MCQ160D, MCQ160E, MCQ160F), by = "SEQN") %>%
  left_join(bmi %>% select(SEQN, BMXBMI), by = "SEQN") %>%
  left_join(lab %>% select(SEQN, LBXSCR), by = "SEQN") %>%
  left_join(a1c %>% select(SEQN, LBXGH), by = "SEQN") %>%
  left_join(urine %>% select(SEQN, URXUMA, URXUCR), by = "SEQN")

med_flags <- analysis_data %>%
  select(SEQN) %>%
  left_join(
    diabetes_meds %>%
      mutate(
        has_metformin = str_detect(str_to_lower(RXDDRUG), paste(metformin_drugs, collapse = "|")),
        has_sglt2 = str_detect(str_to_lower(RXDDRUG), paste(sglt2_drugs, collapse = "|")),
        has_glp1 = str_detect(str_to_lower(RXDDRUG), paste(glp1_drugs, collapse = "|")),
        has_insulin = str_detect(str_to_lower(RXDDRUG), paste(insulin_drugs, collapse = "|"))
      ) %>%
      group_by(SEQN) %>%
      summarise(
        on_metformin = any(has_metformin),
        on_sglt2 = any(has_sglt2),
        on_glp1 = any(has_glp1),
        on_insulin = any(has_insulin),
        .groups = "drop"
      ),
    by = "SEQN"
  ) %>%
  replace_na(list(on_metformin = FALSE, on_sglt2 = FALSE, on_glp1 = FALSE, on_insulin = FALSE))

analysis_data <- analysis_data %>%
  left_join(med_flags, by = "SEQN")

# ==============================================================================
# 5. Calculate Clinical Variables
# ==============================================================================

analysis_data <- analysis_data %>%
  mutate(
    # eGFR using CKD-EPI equation (sex-specific)
    egfr = case_when(
      RIAGENDR == 1 & !is.na(LBXSCR) ~
        141 * pmin(LBXSCR/0.9, 1)^(-0.411) * pmax(LBXSCR/0.9, 1)^(-1.209) * 0.993^RIDAGEYR,
      RIAGENDR == 2 & !is.na(LBXSCR) ~
        144 * pmin(LBXSCR/0.7, 1)^(-0.329) * pmax(LBXSCR/0.7, 1)^(-1.209) * 0.993^RIDAGEYR,
      TRUE ~ NA_real_
    ),
    # Urine albumin-to-creatinine ratio
    uacr = case_when(
      !is.na(URXUMA) & !is.na(URXUCR) & URXUCR > 0 ~ (URXUMA / URXUCR) * 1000 / 10,
      TRUE ~ NA_real_
    ),
    # Comorbidity flags
    has_ascvd    = (MCQ160E == 1 | MCQ160C == 1 | MCQ160F == 1 | MCQ160D == 1),
    has_hf       = (MCQ160B == 1),
    has_ckd      = (egfr < 60 | uacr >= 30),
    has_obesity  = (BMXBMI >= 30),
    has_high_a1c = (LBXGH >= 10)
  )

# ==============================================================================
# 6. Prepare Sankey Data with Dual Guideline Classification
# ==============================================================================

sankey_data_both <- analysis_data %>%
  filter(!is.na(has_ascvd), !is.na(has_hf), !is.na(BMXBMI)) %>%
  mutate(
    # 2025 ADA guidelines — hierarchical classification
    condition_2025 = case_when(
      has_hf                                       ~ "Heart Failure",
      has_ckd & !has_hf                            ~ "CKD",
      has_ascvd & !has_ckd & !has_hf               ~ "ASCVD",
      has_obesity & !has_ascvd & !has_ckd & !has_hf ~ "Obesity",
      TRUE                                         ~ "No Major\nComorbidities"
    ),
    # 2017 ADA guidelines — fewer specific indications
    condition_2017 = case_when(
      has_ascvd   ~ "ASCVD",
      has_high_a1c ~ "Marked\nHyperglycemia",
      TRUE         ~ "No Major\nComorbidities"
    ),
    # Observed treatment group
    treatment_group = case_when(
      (on_sglt2 | on_glp1)                                  ~ "GLP-1/SGLT2",
      on_insulin                                             ~ "Insulin",
      on_metformin & !on_insulin & !on_sglt2 & !on_glp1     ~ "Metformin\nOnly",
      !on_metformin & !on_insulin & !on_sglt2 & !on_glp1    ~ "No Diabetes\nTherapy",
      TRUE                                                   ~ "Other Oral\nOnly"
    ),
    # 2025 guideline concordance
    concordant_2025 = case_when(
      str_detect(condition_2025, "Heart Failure|CKD") & on_sglt2        ~ "Guideline Concordant",
      str_detect(condition_2025, "ASCVD") & (on_sglt2 | on_glp1)       ~ "Guideline Concordant",
      str_detect(condition_2025, "Obesity") & on_glp1                   ~ "Guideline Concordant",
      has_high_a1c & on_insulin                                         ~ "Guideline Concordant",
      str_detect(condition_2025, "No Major")                            ~ "Not Applicable",
      TRUE                                                              ~ "Treatment Gap"
    ),
    # 2017 guideline concordance
    concordant_2017 = case_when(
      str_detect(condition_2017, "ASCVD") & (on_sglt2 | on_glp1)                         ~ "Guideline Concordant",
      str_detect(condition_2017, "Marked") & on_insulin                                   ~ "Guideline Concordant",
      str_detect(condition_2017, "No Major") & treatment_group == "Metformin\nOnly"       ~ "Guideline Concordant",
      str_detect(condition_2017, "No Major") & treatment_group == "Other Oral\nOnly"      ~ "Not Applicable",
      treatment_group == "No Diabetes\nTherapy"                                           ~ "Treatment Gap",
      str_detect(condition_2017, "No Major") & treatment_group == "Insulin"               ~ "Treatment Gap",
      TRUE                                                                                ~ "Treatment Gap"
    )
  )

# ==============================================================================
# 7. Shared Theme and Color Scale
# ==============================================================================

concordance_colors <- c(
  "Guideline Concordant" = "#2E8B57",
  "Treatment Gap"        = "#DC143C",
  "Not Applicable"       = "#708090"
)

sankey_theme <- theme_minimal(base_size = 13) +
  theme(
    axis.text.x.top = element_text(size = 14, face = "bold", margin = margin(b = 12)),
    axis.text.y     = element_blank(),
    axis.ticks       = element_blank(),
    panel.grid       = element_blank(),
    plot.title       = element_text(size = 15, face = "bold", hjust = 0, margin = margin(b = 5)),
    plot.subtitle    = element_text(size = 12, hjust = 0, margin = margin(b = 15)),
    plot.caption     = element_text(size = 9, hjust = 0, color = "gray40",
                                    margin = margin(t = 12), lineheight = 1.3),
    legend.position  = "bottom",
    legend.title     = element_text(face = "bold", size = 11),
    legend.text      = element_text(size = 10),
    plot.margin      = margin(20, 35, 15, 35)
  )

# ==============================================================================
# 8. Create 2025 Guidelines Sankey
# ==============================================================================

sankey_2025 <- sankey_data_both %>%
  group_by(condition_2025, treatment_group, concordant_2025) %>%
  summarise(flow_count = n(), .groups = "drop") %>%
  filter(flow_count >= 5) %>%
  ggplot(aes(axis1 = condition_2025, axis2 = treatment_group, y = flow_count)) +
  geom_alluvium(aes(fill = concordant_2025), alpha = 0.8, width = 1/12) +
  geom_stratum(width = 1/12, fill = "gray95", color = "white") +
  geom_text(
    stat = "stratum",
    aes(label = after_stat(stratum)),
    hjust = "inward",
    nudge_x = 0.06,
    size = 3.5,
    lineheight = 0.85,
    fontface = "bold"
  ) +
  scale_fill_manual(values = concordance_colors) +
  scale_x_discrete(
    limits = c("Patient Risk Profile", "Observed Treatment"),
    position = "top",
    expand = c(0.18, 0.18)
  ) +
  scale_y_continuous(name = NULL) +
  labs(
    title = "2025 ADA Guidelines Applied to 2017-2018 Practice",
    subtitle = "Current evidence-based recommendations show significant treatment gaps",
    caption = "Analysis: C. Dulitzki, 2025 | Data: NHANES 2017-2018\nHierarchical classification: Heart Failure > CKD > ASCVD > Obesity > No major comorbidities\nModern guidelines emphasize SGLT2i/GLP-1 for specific conditions",
    fill = "2025 Guideline Adherence"
  ) +
  sankey_theme

# ==============================================================================
# 9. Create 2017 Guidelines Sankey
# ==============================================================================

sankey_2017 <- sankey_data_both %>%
  group_by(condition_2017, treatment_group, concordant_2017) %>%
  summarise(flow_count = n(), .groups = "drop") %>%
  filter(flow_count >= 5) %>%
  ggplot(aes(axis1 = condition_2017, axis2 = treatment_group, y = flow_count)) +
  geom_alluvium(aes(fill = concordant_2017), alpha = 0.8, width = 1/12) +
  geom_stratum(width = 1/12, fill = "gray95", color = "white") +
  geom_text(
    stat = "stratum",
    aes(label = after_stat(stratum)),
    hjust = "inward",
    nudge_x = 0.06,
    size = 3.5,
    lineheight = 0.85,
    fontface = "bold"
  ) +
  scale_fill_manual(values = concordance_colors) +
  scale_x_discrete(
    limits = c("Patient Risk Profile", "Observed Treatment"),
    position = "top",
    expand = c(0.18, 0.18)
  ) +
  scale_y_continuous(name = NULL) +
  labs(
    title = "2017 Guidelines Applied to 2017-2018 Practice",
    subtitle = "Contemporary practices were somewhat better aligned with guidelines of the time, but still demonstrate a significant gap",
    caption = "Analysis: C. Dulitzki, 2025 | Data: NHANES 2017-2018\n2017 guidelines had fewer specific drug class recommendations",
    fill = "2017 Guideline Adherence"
  ) +
  sankey_theme

# ==============================================================================
# 10. Save Figures
# ==============================================================================

ggsave("figures/sankey_2025_guidelines.png", sankey_2025,
       width = 14, height = 8.5, dpi = 300, bg = "white")
ggsave("figures/sankey_2017_guidelines.png", sankey_2017,
       width = 14, height = 8.5, dpi = 300, bg = "white")

# ==============================================================================
# 11. Summary Statistics
# ==============================================================================

cat("\n=== ANALYSIS SUMMARY ===\n")
cat("Total patients analyzed:", nrow(sankey_data_both), "\n")
cat("2025 Guidelines concordance:",
    round(mean(sankey_data_both$concordant_2025 == "Guideline Concordant", na.rm = TRUE) * 100, 1), "%\n")
cat("2017 Guidelines concordance:",
    round(mean(sankey_data_both$concordant_2017 == "Guideline Concordant", na.rm = TRUE) * 100, 1), "%\n\n")

cat("Figures saved to figures/\n")
