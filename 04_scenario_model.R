# =============================================================================
# 04_scenario_model.R
# Cash_Cost_Efficiency | Step 4 of 6: scenario modelling for programme design
#
# What this script does
#   Uses the step 3 model to answer the questions asked at proposal stage:
#     "If we reach X households with USD Y each through mechanism Z,
#      what will it cost to deliver, and how sure are we?"
#     "With a budget of B, how many households can we reach?"
#   It produces
#     a scenario grid (scale x transfer size x mechanism x setting) with
#       median predicted cost per USD 1 and 80% / 95% prediction intervals
#     budget scenarios (households reachable for a fixed budget)
#     the model bundle used by the Shiny app in app/
#   Designs outside the range of the programmes in the evidence base are
#   flagged rather than silently extrapolated.
# =============================================================================

# ---- EDIT BLOCK --------------------------------------------------------------
model_file  <- "outputs/03_drivers/ctr_model.rds"
costs_file  <- "outputs/02_costing/programme_costs.csv"
out_dir     <- "outputs/04_scenario"
grid_households <- c(1000, 2500, 5000, 10000, 20000, 40000)
grid_transfer   <- c(100, 250, 500)          # total USD per household over the programme
budgets         <- c(250000, 1000000, 5000000)
budget_transfer <- 300                        # USD per household for the budget scenarios
# ------------------------------------------------------------------------------

source("R/helpers.R")
source("app/scenario_functions.R")
check_project_root()
if (!file.exists(model_file)) stop("Run 03_drivers_model.R first.", call. = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

fit <- readRDS(model_file)
pc  <- read_csv(costs_file, show_col_types = FALSE)

# ---- 1. Model bundle for the app -------------------------------------------------
bundle <- list(
  model          = fit,
  mechanisms     = fit$xlevels$mechanism,
  settings       = fit$xlevels$conflict_setting,
  hh_range       = range(pc$households_reached),
  transfer_range = range(pc$transfer_per_hh_usd),
  n_programmes   = nrow(pc),
  built          = format(Sys.Date(), "%d %b %Y"),
  note           = "Fitted on SYNTHETIC data for methods demonstration"
)
saveRDS(bundle, "app/ctr_model_bundle.rds")
saveRDS(bundle, file.path(out_dir, "ctr_model_bundle.rds"))

# ---- 2. Scenario grid ----------------------------------------------------------------
grid <- expand_grid(households = grid_households, transfer = grid_transfer,
                    mechanism = bundle$mechanisms, setting = bundle$settings)
scenario_grid <- design_budget(bundle, grid$households, grid$transfer, grid$mechanism, grid$setting) %>%
  as_tibble() %>%
  mutate(across(where(is.double), ~ round(.x, 4)))

# ---- 3. Budget scenarios ---------------------------------------------------------------
bgrid <- expand_grid(budget_usd = budgets, mechanism = bundle$mechanisms, setting = bundle$settings)
bgrid$households_reachable <- mapply(function(b, m, s) households_for_budget(bundle, b, budget_transfer, m, s),
                                     bgrid$budget_usd, bgrid$mechanism, bgrid$setting)
budget_scenarios <- bgrid %>%
  mutate(transfer_per_hh_usd = budget_transfer)
chk <- design_budget(bundle, budget_scenarios$households_reachable, budget_transfer,
                     budget_scenarios$mechanism, budget_scenarios$setting)
budget_scenarios <- budget_scenarios %>%
  mutate(ctr_median = chk$ctr_median,
         share_reaching_households = 1 / (1 + ctr_median),
         check_total_budget = chk$total_budget_usd,
         outside_evidence_range = chk$outside_evidence_range) %>%
  mutate(across(where(is.double), ~ round(.x, 4)))

# households are rounded down, so the implied budget must sit just under the
# budget given, within the cost of one more household
gap <- budget_scenarios$budget_usd - budget_scenarios$check_total_budget
one_more_hh <- budget_transfer * (1 + budget_scenarios$ctr_median) * 1.5
if (any(gap < -1 | gap > one_more_hh)) stop("Budget solver check failed.", call. = FALSE)

# ---- 4. Figure: predicted cost per USD 1 across scale, by mechanism ----------------------
curve <- expand_grid(households = exp(seq(log(bundle$hh_range[1]), log(bundle$hh_range[2]), length.out = 80)),
                     mechanism = bundle$mechanisms)
cp <- predict_ctr(bundle, curve$households, 250, curve$mechanism, bundle$settings[1]) %>% as_tibble()
pal <- setNames(cce_palette[seq_along(bundle$mechanisms)], bundle$mechanisms)
p <- ggplot(cp, aes(households_reached, ctr_median, colour = mechanism, fill = mechanism)) +
  geom_ribbon(aes(ymin = ctr_pi80_low, ymax = ctr_pi80_high), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 0.8) +
  scale_x_log10(labels = scales::comma) +
  scale_y_continuous(labels = scales::dollar_format(accuracy = 0.01)) +
  scale_colour_manual(values = pal) + scale_fill_manual(values = pal) +
  facet_wrap(~ mechanism, nrow = 1) +
  labs(title = "Predicted cost to deliver USD 1, by scale and mechanism",
       subtitle = paste0("USD 250 per household, ", bundle$settings[1], "; band = 80% prediction interval"),
       x = "Households reached (log scale)", y = "Cost per USD 1 transferred",
       caption = "SYNTHETIC DATA: methods demonstration only") +
  theme_cce() + theme(legend.position = "none")
ggsave(file.path(out_dir, "fig_scenarios.png"), p, width = 10, height = 4, dpi = 150, bg = "white")

# ---- 5. Workbook -------------------------------------------------------------------------
sheets <- tribble(
  ~sheet,             ~description,
  "README",           "This overview",
  "scenario_grid",    "Predicted cost per USD 1 and budget for each design, with prediction intervals",
  "budget_scenarios", "Households reachable for a fixed budget",
  "evidence_range",   "Range of the programmes behind the model; designs outside it are flagged"
)
evidence_range <- tibble(
  parameter = c("Programmes in model", "Households reached (min)", "Households reached (max)",
                "Transfer per household USD (min)", "Transfer per household USD (max)", "Model built"),
  value = c(bundle$n_programmes, bundle$hh_range, round(bundle$transfer_range, 2), bundle$built)
)
wb <- house_style_workbook()
add_data_sheet(wb, "README", readme_sheet("Cash_Cost_Efficiency | Step 4 scenario modelling",
  "Predict delivery cost and budget for new cash programme designs, with uncertainty", sheets), wrap_cols = 2)
add_data_sheet(wb, "scenario_grid", scenario_grid)
add_data_sheet(wb, "budget_scenarios", budget_scenarios)
add_data_sheet(wb, "evidence_range", evidence_range %>% mutate(value = as.character(value)))
save_house_workbook(wb, file.path(out_dir, "CCE_Scenario_Model_Workbook.xlsx"), sheets$sheet)

ex <- scenario_grid %>% filter(households_reached == 10000, transfer_per_hh_usd == 250,
                               mechanism == bundle$mechanisms[1], setting == bundle$settings[1])
cat("\nStep 4 complete\n",
    "  example: 10,000 HH x USD 250 via ", ex$mechanism, ": USD ", round(ex$ctr_median, 3),
    " per USD 1 (80% PI ", round(ex$ctr_pi80_low, 3), " to ", round(ex$ctr_pi80_high, 3), "), budget ",
    fmt_usd(ex$total_budget_usd), "\n",
    "  app bundle saved to app/ctr_model_bundle.rds; launch with shiny::runApp(\"app\")\n", sep = "")
