# =============================================================================
# 05_cost_effectiveness.R
# Cash_Cost_Efficiency | Step 5 of 6: cost-effectiveness
#
# What this script does
#   Moves from cost per output (step 2) to cost per OUTCOME:
#     1. Calculates the Food Consumption Score (FCS) for every surveyed
#        household and classifies it as poor, borderline or acceptable
#        (WFP thresholds 21 / 35).
#     2. Estimates each programme's effect as a difference-in-differences in
#        the share of households with acceptable food consumption:
#          (recipient endline - recipient baseline)
#          - (comparison endline - comparison baseline)
#        with a bootstrap 95% interval (households resampled within cells).
#     3. Repeats the estimate for female- and male-headed households (equity).
#     4. Divides total programme cost by the number of additional households
#        with acceptable food consumption attributable to the programme:
#          cost per additional household = total cost / (DiD x households reached)
#
#   Assumption to state in any write-up: comparison households would have
#   followed the same trend as recipients without the programme (parallel
#   trends). Where the effect interval includes zero, the cost per outcome is
#   reported as not bounded rather than as a number.
# =============================================================================

# ---- EDIT BLOCK --------------------------------------------------------------
pdm_file    <- "data/pdm_households.csv"
costs_file  <- "outputs/02_costing/programme_costs.csv"
out_dir     <- "outputs/05_cost_effectiveness"
n_boot      <- 1000
seed        <- 2026
fcs_poor_max       <- 21   # FCS <= 21 poor
fcs_borderline_max <- 35   # 21 < FCS <= 35 borderline; above is acceptable
# ------------------------------------------------------------------------------

source("R/helpers.R")
check_project_root()
if (!file.exists(costs_file)) stop("Run 02_ingredients_costing.R first.", call. = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
set.seed(seed)

pdm   <- read_csv(pdm_file, show_col_types = FALSE)
costs <- read_csv(costs_file, show_col_types = FALSE)

# ---- 1. Food Consumption Score ------------------------------------------------------
fcs_weights <- c(fcs_cereals = 2, fcs_pulses = 3, fcs_vegetables = 1, fcs_fruit = 1,
                 fcs_meat_fish = 4, fcs_dairy = 4, fcs_sugar = 0.5, fcs_oil = 0.5)

day_cols <- names(fcs_weights)
bad_days <- pdm %>% filter(if_any(all_of(day_cols), ~ .x < 0 | .x > 7))
if (nrow(bad_days) > 0) stop("Food group days outside 0 to 7 in ", nrow(bad_days), " households.", call. = FALSE)

pdm <- pdm %>%
  mutate(
    fcs_score = as.numeric(as.matrix(pick(all_of(day_cols))) %*% fcs_weights),
    fcs_cat = case_when(
      fcs_score <= fcs_poor_max ~ "Poor",
      fcs_score <= fcs_borderline_max ~ "Borderline",
      TRUE ~ "Acceptable"
    ),
    acceptable = as.integer(fcs_cat == "Acceptable")
  )

# ---- 2. Shares by cell -----------------------------------------------------------------
fcs_by_cell <- pdm %>%
  group_by(programme_id, group, round) %>%
  summarise(n = n(), mean_fcs = mean(fcs_score),
            pct_poor = mean(fcs_cat == "Poor"), pct_borderline = mean(fcs_cat == "Borderline"),
            pct_acceptable = mean(acceptable), .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 4)))

# ---- 3. Difference-in-differences with bootstrap -------------------------------------------
did_point <- function(d) {
  m <- tapply(d$acceptable, list(d$group, d$round), mean)
  (m["Recipient", "Endline"] - m["Recipient", "Baseline"]) -
    (m["Comparison", "Endline"] - m["Comparison", "Baseline"])
}
did_boot <- function(d) {
  cells <- split(d$acceptable, list(d$group, d$round))
  vapply(seq_len(n_boot), function(b) {
    m <- vapply(cells, function(x) mean(sample(x, replace = TRUE)), numeric(1))
    (m[["Recipient.Endline"]] - m[["Recipient.Baseline"]]) -
      (m[["Comparison.Endline"]] - m[["Comparison.Baseline"]])
  }, numeric(1))
}

estimate <- function(d) {
  bt <- did_boot(d)
  tibble(did = did_point(d), did_low = quantile(bt, 0.025), did_high = quantile(bt, 0.975),
         n_households = nrow(d), boot = list(bt))
}

did_results <- pdm %>%
  group_by(programme_id) %>%
  group_modify(~ estimate(.x)) %>%
  ungroup()

equity_results <- pdm %>%
  group_by(programme_id, hoh_gender) %>%
  group_modify(~ estimate(.x)) %>%
  ungroup() %>%
  select(-boot) %>%
  pivot_wider(names_from = hoh_gender, values_from = c(did, did_low, did_high, n_households)) %>%
  mutate(equity_ratio_female_to_male = did_Female / did_Male) %>%
  mutate(across(where(is.double), ~ round(.x, 4)))

# ---- 4. Cost per additional household with acceptable food consumption -------------------------
cost_effectiveness <- did_results %>%
  left_join(costs %>% select(programme_id, country, mechanism, households_reached, transfer_per_hh_usd,
                             total_cost_usd, ctr, cost_per_hh_usd), by = "programme_id") %>%
  mutate(
    effect_significant = did_low > 0,
    additional_hh_acceptable = did * households_reached,
    cost_per_additional_hh = if_else(did > 0, total_cost_usd / additional_hh_acceptable, NA_real_),
    cpa_low  = NA_real_,
    cpa_high = NA_real_
  )
for (i in seq_len(nrow(cost_effectiveness))) {
  bt <- cost_effectiveness$boot[[i]]
  if (cost_effectiveness$effect_significant[i]) {
    cpa <- cost_effectiveness$total_cost_usd[i] / (bt[bt > 0] * cost_effectiveness$households_reached[i])
    cost_effectiveness$cpa_low[i]  <- quantile(cpa, 0.025)
    cost_effectiveness$cpa_high[i] <- quantile(cpa, 0.975)
  }
}
cost_effectiveness <- cost_effectiveness %>%
  select(-boot) %>%
  mutate(reading = case_when(
    !effect_significant ~ "Effect interval includes zero: cost per outcome not bounded",
    TRUE ~ paste0(fmt_usd(cost_per_additional_hh), " per additional household with acceptable FCS (95% ",
                  fmt_usd(cpa_low), " to ", fmt_usd(cpa_high), ")")
  )) %>%
  arrange(cost_per_additional_hh) %>%
  mutate(across(where(is.double), ~ round(.x, 4)))
did_results <- did_results %>% select(-boot) %>% mutate(across(where(is.double), ~ round(.x, 4)))

# ---- 5. Sampling information -----------------------------------------------------------------
sampling_info <- tibble(
  item = c("Design", "Sampling", "Sample size", "Weights", "Effect estimator", "Uncertainty",
           "Key assumption", "Outcome"),
  detail = c(
    "Baseline and endline household surveys of recipient and comparison households, per programme",
    "Simple random sample of households in each programme x group x round cell",
    paste0(n_distinct(pdm$programme_id), " programmes; ", nrow(pdm), " households; about ",
           round(median(fcs_by_cell$n)), " per cell"),
    "None applied: each cell is a self-weighting simple random sample and estimates are made within programme",
    "Difference-in-differences in the share of households with acceptable FCS",
    paste0("Bootstrap, ", n_boot, " replicates, households resampled within cells; percentile 95% intervals"),
    "Parallel trends: without the programme, recipients would have followed the comparison group's trend",
    paste0("FCS weights 2, 3, 1, 1, 4, 4, 0.5, 0.5; poor <= ", fcs_poor_max, ", borderline <= ",
           fcs_borderline_max, ", acceptable above")
  )
)

# ---- 6. Figure ----------------------------------------------------------------------------------
fig_data <- cost_effectiveness %>% filter(effect_significant)
p <- ggplot(fig_data, aes(x = reorder(programme_id, -cost_per_additional_hh), y = cost_per_additional_hh)) +
  geom_errorbar(aes(ymin = cpa_low, ymax = cpa_high), width = 0.25, colour = "grey55") +
  geom_point(colour = cce_single, size = 2.8) +
  scale_y_continuous(labels = scales::dollar_format()) +
  coord_flip() +
  labs(title = "Cost per additional household with acceptable food consumption",
       subtitle = "Total programme cost / (difference-in-differences x households reached); 95% bootstrap interval",
       x = NULL, y = "USD per additional household",
       caption = "SYNTHETIC DATA: methods demonstration only") +
  theme_cce()
ggsave(file.path(out_dir, "fig_cost_per_outcome.png"), p, width = 8.5, height = 4.8, dpi = 150, bg = "white")

# ---- 7. Save ------------------------------------------------------------------------------------
write_csv(cost_effectiveness, file.path(out_dir, "cost_effectiveness.csv"))
write_csv(equity_results,     file.path(out_dir, "equity_results.csv"))

sheets <- tribble(
  ~sheet,               ~description,
  "README",             "This overview",
  "pdm_composite",      "Household data with FCS score and category added",
  "sampling_info",      "Survey design, weights and estimation approach",
  "fcs_by_cell",        "FCS indicators by programme, group and round",
  "did_results",        "Difference-in-differences in % acceptable FCS, bootstrap 95% interval",
  "equity_results",     "Effect for female- and male-headed households and their ratio",
  "cost_effectiveness", "Cost per additional household with acceptable food consumption"
)
wb <- house_style_workbook()
add_data_sheet(wb, "README", readme_sheet("Cash_Cost_Efficiency | Step 5 cost-effectiveness",
  "Estimate programme effects on food consumption and the cost per additional household reaching acceptable FCS",
  sheets), wrap_cols = 2)
add_data_sheet(wb, "pdm_composite", pdm)
add_data_sheet(wb, "sampling_info", sampling_info, wrap_cols = 2)
add_data_sheet(wb, "fcs_by_cell", fcs_by_cell)
add_data_sheet(wb, "did_results", did_results)
add_data_sheet(wb, "equity_results", equity_results)
add_data_sheet(wb, "cost_effectiveness", cost_effectiveness)
save_house_workbook(wb, file.path(out_dir, "CCE_Cost_Effectiveness_Workbook.xlsx"), sheets$sheet)

cat("\nStep 5 complete\n",
    "  programmes with a bounded cost per outcome: ", sum(cost_effectiveness$effect_significant), " of ",
    nrow(cost_effectiveness), "\n",
    "  median cost per additional household with acceptable FCS: ",
    fmt_usd(median(fig_data$cost_per_additional_hh)), "\n", sep = "")
