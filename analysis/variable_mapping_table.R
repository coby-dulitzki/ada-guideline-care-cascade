# ==============================================================================
# NHANES Variable Mapping Table for Diabetes Guideline Concordance Analysis
# Coby Dulitzki, MS
# ==============================================================================

library(tidyverse)
library(gt)
library(gtExtras)

# Create data mapping table ----
data_mapping <- tibble(
  `Clinical Classification` = c(
    "ASCVD",
    "Heart Failure",
    "CKD",
    "Obesity",
    "Marked Hyperglycemia",
    "No Major Comorbidities",
    "",
    "Metformin Use",
    "SGLT2 Inhibitor Use",
    "GLP-1 Agonist Use",
    "Insulin Use"
  ),
  `NHANES Variables` = c(
    "MCQ160C, MCQ160D, MCQ160E, MCQ160F",
    "MCQ160B",
    "LBXSCR, URXUMA, URXUCR",
    "BMXBMI",
    "LBXGH",
    "\u2014",
    "",
    "RXDDRUG",
    "RXDDRUG",
    "RXDDRUG",
    "RXDDRUG"
  ),
  `Operational Definition` = c(
    "Self-reported CHD, angina, heart attack, or stroke",
    "Self-reported congestive heart failure",
    "eGFR <60 mL/min/1.73m\u00B2 OR urine albumin-to-creatinine ratio \u226530 mg/g",
    "BMI \u226530 kg/m\u00B2",
    "Glycohemoglobin (A1c) \u226510%",
    "Absence of ASCVD, heart failure, CKD, obesity, or marked hyperglycemia",
    "",
    "String matching for metformin and brand names",
    "String matching for empagliflozin, dapagliflozin, canagliflozin, ertugliflozin",
    "String matching for semaglutide, liraglutide, dulaglutide, exenatide, lixisenatide",
    "String matching for insulin and specific formulations"
  )
)

# Create formatted table ----
mapping_table <- data_mapping %>%
  gt() %>%
  tab_header(
    title = md("**NHANES 2017-2018 Variable Mapping**"),
    subtitle = "Operational definitions for diabetes medication concordance analysis"
  ) %>%
  tab_style(
    style = list(cell_fill(color = "#f8f9fa"), cell_text(weight = "bold")),
    locations = cells_body(rows = 1:6)
  ) %>%
  tab_style(
    style = cell_fill(color = "#ffffff"),
    locations = cells_body(rows = 8:11)
  ) %>%
  tab_style(
    style = list(
      cell_fill(color = "#e9ecef"),
      cell_borders(sides = "top", weight = px(2), color = "#495057")
    ),
    locations = cells_body(rows = 7)
  ) %>%
  tab_style(
    style = cell_text(weight = "bold", size = px(13)),
    locations = cells_column_labels()
  ) %>%
  cols_width(
    `Clinical Classification` ~ px(220),
    `NHANES Variables` ~ px(280),
    `Operational Definition` ~ px(420)
  ) %>%
  tab_options(
    table.font.size = px(11),
    heading.title.font.size = px(18),
    heading.subtitle.font.size = px(13),
    heading.align = "left",
    column_labels.background.color = "#495057",
    table.border.top.style = "solid",
    table.border.top.width = px(3),
    table.border.top.color = "#495057",
    table.border.bottom.style = "solid",
    table.border.bottom.width = px(3),
    table.border.bottom.color = "#495057"
  ) %>%
  tab_footnote(
    footnote = "eGFR calculated using CKD-EPI equation: sex-specific formula based on serum creatinine",
    locations = cells_body(columns = `Operational Definition`, rows = 3)
  ) %>%
  tab_footnote(
    footnote = "Hierarchical classification prevents double-counting: Heart Failure > CKD > ASCVD > Obesity > Marked Hyperglycemia > No major comorbidities",
    locations = cells_column_labels(columns = `Clinical Classification`)
  ) %>%
  tab_footnote(
    footnote = "Brand names included: empagliflozin (Jardiance), dapagliflozin (Farxiga), canagliflozin (Invokana), ertugliflozin (Steglatro)",
    locations = cells_body(columns = `Clinical Classification`, rows = 9)
  ) %>%
  tab_footnote(
    footnote = "Brand names included: semaglutide (Ozempic/Wegovy), liraglutide (Victoza/Saxenda), dulaglutide (Trulicity), exenatide (Byetta), lixisenatide (Adlyxin)",
    locations = cells_body(columns = `Clinical Classification`, rows = 10)
  ) %>%
  tab_source_note(
    source_note = md("**Analysis:** C. Dulitzki, 2025  \n**Data Source:** National Health and Nutrition Examination Survey (NHANES) 2017-2018  \n**Sample:** 815 adults with diagnosed diabetes after exclusions for missing data")
  )

# Save outputs ----
gtsave(mapping_table, "figures/nhanes_variable_mapping.png",
       vwidth = 1100, vheight = 750)

cat("\nVariable mapping table saved to figures/nhanes_variable_mapping.png\n")
