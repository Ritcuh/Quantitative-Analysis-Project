# ───────────────────────────────────────────────────────────────
#  BOVID Assigned‑Data – Project Analysis
# ───────────────────────────────────────────────────────────────
library(tidyverse)   # readr, dplyr, ggplot2, …
library(scales)      # for percent labels

# 1) LOAD ASSIGNED DATA ------------------------------------------
infect <- read_csv(
  "infections.csv",
  col_types = cols(
    .default   = col_character(),
    cases_jan  = col_double(),
    cases_feb  = col_double(),
    cases_mar  = col_double()
  )
)

mitigate <- read_csv(
  "mitigation.csv",
  col_types = cols(
    region_id  = col_character(),
    mitigation = readr::col_factor(
      levels = c("none", "hands", "face", "both"))
  )
)

# 2) MERGE & CLEAN ----------------------------------------------
bovid <- infect |>
  left_join(mitigate, by = "region_id") |>
  mutate(across(starts_with("cases_"),
                \(x) replace_na(x, 0)))

# 3) Q‑1‑A — National Growth Rates ------------------------------
nation <- bovid |>
  summarise(across(cases_jan:cases_mar, sum))

growth_feb_vs_jan <- nation$cases_feb / nation$cases_jan
growth_mar_vs_feb <- nation$cases_mar / nation$cases_feb

cat("\nQ1‑A (How fast is BOVID spreading?)\n",
    "-------------------------------------\n",
    "• Nationwide growth Feb / Jan :", round(growth_feb_vs_jan, 3), "\n",
    "• Nationwide growth Mar / Feb :", round(growth_mar_vs_feb, 3), "\n\n")

# 4) Q‑1‑B — Growth by Mitigation Type --------------------------
growth_by_mit <- bovid |>
  group_by(mitigation) |>
  summarise(
    cases_feb = sum(cases_feb),
    cases_mar = sum(cases_mar),
    growth_mar_vs_feb = cases_mar / pmax(cases_feb, 1),
    .groups = "drop"
  )

cat("Q1‑B (Growth Mar / Feb by mitigation)\n",
    "--------------------------------------\n")
print(growth_by_mit)

# 5) Q‑1‑C — April Projections ----------------------------------
# Scenario 1: mitigation continues
m4_keep <- bovid |>
  mutate(pred_apr_keep = cases_mar * (cases_mar / pmax(cases_feb, 1))) |>
  summarise(total_apr_keep = sum(pred_apr_keep)) |>
  pull(total_apr_keep)

# Scenario 2: mitigation ends (return to Feb/Jan growth)
m4_stop <- nation$cases_mar * growth_feb_vs_jan

cat("\nQ1‑C (Projected nationwide cases in April)\n",
    "-------------------------------------------\n",
    "• If current measures stay :", round(m4_keep), "\n",
    "• If all measures stop     :", round(m4_stop), "\n\n")

# 6) Q‑2 — Visualizations for Mechanism of Spread --------------
county_growth <- bovid |>
  mutate(growth_mar_vs_feb = cases_mar / pmax(cases_feb, 1))

# (a) Boxplot — Growth by Mitigation (Log Scale)
ggplot(county_growth,
       aes(mitigation, growth_mar_vs_feb, fill = mitigation)) +
  geom_boxplot(alpha = 0.8, show.legend = FALSE) +
  scale_y_continuous(trans = "log10",
                     labels = number_format(accuracy = 0.01)) +
  labs(title = "Mar / Feb Growth by Mitigation",
       x = NULL, y = "Growth Factor (log‑scale)") +
  theme_minimal(base_size = 14)

# (b) Bar Chart — Mean Growth by Mitigation
growth_by_mit |>
  ggplot(aes(mitigation, growth_mar_vs_feb, fill = mitigation)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = percent(growth_mar_vs_feb - 1, accuracy = 0.1)),
            vjust = -0.4, size = 4) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Average Growth (Mar vs Feb) by Mitigation",
       x = NULL, y = "Growth Factor") +
  theme_minimal(base_size = 14)

cat("Q2  (Plots generated)\n",
    "----------------------\n",
    "Use the boxplot and bar chart to determine whether BOVID is spread\n",
    "through airborne particles, fomites, or both, based on how growth varies\n",
    "by mitigation measure.\n")

