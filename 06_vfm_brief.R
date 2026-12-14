# =============================================================================
# 06_vfm_brief.R
# Cash_Cost_Efficiency | Step 6 of 6: Value for Money brief (5Es)
#
# What this script does
#   Scores one programme against the five Value for Money dimensions used in
#   UK aid (DFID, 2011; now FCDO): Economy, Efficiency, Effectiveness,
#   Cost-effectiveness and Equity, using the outputs of steps 2 to 5 as
#   evidence and the rest of the portfolio as the benchmark.
#     Economy            price paid for key inputs (transfer fee rate, share of
#                        cost going to shared support)
#     Efficiency         cost to deliver USD 1, against the portfolio and
#                        against what the step 3 model predicts for a programme
#                        of the same size, transfer and mechanism
#     Effectiveness      effect on acceptable food consumption (step 5)
#     Cost-effectiveness cost per additional household with acceptable FCS
#     Equity             whether female-headed households benefit as much
#   Writes a short brief (markdown and HTML) and a scorecard workbook.
#   Ratings follow the rubric in the edit block, which should be agreed with
#   the programme team before use.
# =============================================================================

# ---- EDIT BLOCK --------------------------------------------------------------
vfm_programme <- "auto"   # a programme_id from the PDM set, or "auto" for the
                          # programme closest to the median cost per outcome
costs_file  <- "outputs/02_costing/programme_costs.csv"
model_file  <- "outputs/03_drivers/ctr_model.rds"
ce_file     <- "outputs/05_cost_effectiveness/cost_effectiveness.csv"
eq_file     <- "outputs/05_cost_effectiveness/equity_results.csv"
out_dir     <- "outputs/06_vfm"
# rubric
strong_pct    <- 1 / 3   # best third of the benchmark group = Strong
weak_pct      <- 2 / 3   # worst third = Weak; between = Adequate
model_band    <- 0.10    # efficiency vs model: within +/-10% of predicted = Adequate
equity_ratio_ok <- 0.80  # female effect at least 80% of male effect = Strong
# ------------------------------------------------------------------------------

source("R/helpers.R")
check_project_root()
for (f in c(costs_file, model_file, ce_file, eq_file)) {
  if (!file.exists(f)) stop("Missing ", f, ": run steps 2 to 5 first.", call. = FALSE)
}
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

costs <- read_csv(costs_file, show_col_types = FALSE)
fit   <- readRDS(model_file)
ce    <- read_csv(ce_file, show_col_types = FALSE)
eq    <- read_csv(eq_file, show_col_types = FALSE)

# ---- 1. Choose the programme --------------------------------------------------------
if (vfm_programme == "auto") {
  bounded <- ce %>% filter(effect_significant)
  target  <- median(bounded$cost_per_additional_hh)
  vfm_programme <- bounded$programme_id[which.min(abs(bounded$cost_per_additional_hh - target))]
}
if (!vfm_programme %in% ce$programme_id) stop(vfm_programme, " has no survey data (step 5).", call. = FALSE)

pr <- costs %>% filter(programme_id == vfm_programme)
pce <- ce %>% filter(programme_id == vfm_programme)
peq <- eq %>% filter(programme_id == vfm_programme)

# ---- 2. Rating helpers ------------------------------------------------------------------
# share of benchmark programmes doing better (lower is better for costs)
rank_share <- function(value, benchmark, lower_is_better = TRUE) {
  if (lower_is_better) mean(benchmark < value) else mean(benchmark > value)
}
rate_rank <- function(share) {
  case_when(share < strong_pct ~ "Strong", share >= weak_pct ~ "Weak", TRUE ~ "Adequate")
}

# ---- 3. Indicators -------------------------------------------------------------------------
same_mech <- costs %>% filter(mechanism == pr$mechanism)
fee_bench <- same_mech$fee_share_of_transfer
fee_share <- rank_share(pr$fee_share_of_transfer, fee_bench)

shared_share_all <- costs$shared_usd / costs$non_transfer_cost_usd
shared_share     <- pr$shared_usd / pr$non_transfer_cost_usd

ctr_share <- rank_share(pr$ctr, costs$ctr)

nd <- pr %>% mutate(log_hh = log(households_reached), log_transfer = log(transfer_per_hh_usd))
ctr_pred <- exp(predict(fit, newdata = nd))
ctr_vs_model <- pr$ctr / ctr_pred - 1
rate_model <- case_when(ctr_vs_model < -model_band ~ "Strong",
                        ctr_vs_model >  model_band ~ "Weak",
                        TRUE ~ "Adequate")

eff_share <- rank_share(pce$did, ce$did, lower_is_better = FALSE)
rate_eff  <- if_else(pce$effect_significant, rate_rank(eff_share), "Weak")

bounded   <- ce %>% filter(effect_significant)
cpa_share <- rank_share(pce$cost_per_additional_hh, bounded$cost_per_additional_hh)
rate_cpa  <- if_else(pce$effect_significant, rate_rank(cpa_share), "Not rated")

female_sig <- peq$did_low_Female > 0
rate_equity <- case_when(
  !female_sig ~ "Weak",
  peq$equity_ratio_female_to_male >= equity_ratio_ok ~ "Strong",
  TRUE ~ "Adequate"
)

scorecard <- tribble(
  ~dimension,           ~indicator,                                       ~value,                                  ~benchmark,                                                         ~rating,
  "Economy",            "Transfer fee as % of value transferred",        fmt_pct(pr$fee_share_of_transfer, 2),    paste0("Median for ", pr$mechanism, ": ", fmt_pct(median(fee_bench), 2)), rate_rank(fee_share),
  "Economy",            "Shared support as % of non-transfer cost",      fmt_pct(shared_share),                   paste0("Portfolio median: ", fmt_pct(median(shared_share_all))),         rate_rank(rank_share(shared_share, shared_share_all)),
  "Efficiency",         "Cost to deliver USD 1 (CTR)",                   fmt_usd(pr$ctr, 3),                      paste0("Portfolio median: ", fmt_usd(median(costs$ctr), 3)),             rate_rank(ctr_share),
  "Efficiency",         "CTR vs model prediction for its design",        fmt_pct(ctr_vs_model),                   paste0("Predicted CTR: ", fmt_usd(ctr_pred, 3)),                          rate_model,
  "Effectiveness",      "Change in % households with acceptable FCS (DiD)", paste0(round(100 * pce$did, 1), " pts (95% ", round(100 * pce$did_low, 1), " to ", round(100 * pce$did_high, 1), ")"),
                                                                                                                  paste0("Median across surveyed programmes: ", round(100 * median(ce$did), 1), " pts"), rate_eff,
  "Cost-effectiveness", "Cost per additional household with acceptable FCS", fmt_usd(pce$cost_per_additional_hh), paste0("Median: ", fmt_usd(median(bounded$cost_per_additional_hh))),       rate_cpa,
  "Equity",             "Effect for female- vs male-headed households",  paste0(round(100 * peq$did_Female, 1), " vs ", round(100 * peq$did_Male, 1), " pts"),
                                                                                                                  paste0("Strong if female effect is significant and at least ", fmt_pct(equity_ratio_ok, 0), " of male"), rate_equity
)

# ---- 4. Rule-based recommendations --------------------------------------------------------------
recs <- character(0)
if (rate_rank(fee_share) == "Weak") recs <- c(recs, paste0(
  "Renegotiate or retender the financial service provider: fees of ", fmt_pct(pr$fee_share_of_transfer, 2),
  " are above the median for ", pr$mechanism, " programmes."))
if (rate_model == "Weak") recs <- c(recs,
  "Delivery costs are higher than expected for a programme of this size and design; review fixed costs (staff time, targeting) before the next phase.")
if (pr$households_reached < median(costs$households_reached)) recs <- c(recs, paste0(
  "Scale is the main lever: the step 3 model associates doubling households reached with a ",
  "lower cost per dollar delivered. Consider consolidating caseloads or adding rounds rather than new small programmes."))
if (rate_equity != "Strong") recs <- c(recs,
  "Female-headed households gained less; review registration, transfer timing and access to the delivery mechanism for them.")
if (length(recs) == 0) recs <- "The programme performs at or above the portfolio benchmark on all five dimensions; document its delivery model for replication."

# ---- 5. Figure: the programme against the portfolio ------------------------------------------------
p <- ggplot(costs, aes(households_reached, ctr)) +
  geom_point(colour = "grey70", size = 2.2) +
  geom_point(data = pr, colour = cce_palette[2], size = 4.5) +
  annotate("text", x = pr$households_reached, y = pr$ctr, label = paste0("  ", vfm_programme),
           hjust = 0, vjust = -0.6, fontface = "bold", size = 3.8) +
  scale_x_log10(labels = scales::comma) +
  scale_y_log10(labels = scales::dollar_format(accuracy = 0.01)) +
  labs(title = paste0(vfm_programme, " against the portfolio"),
       x = "Households reached (log scale)", y = "Cost per USD 1 transferred (log scale)",
       caption = "SYNTHETIC DATA: methods demonstration only") +
  theme_cce()
fig_file <- paste0("fig_vfm_", vfm_programme, ".png")
ggsave(file.path(out_dir, fig_file), p, width = 7.5, height = 4.5, dpi = 150, bg = "white")

# ---- 6. Brief -------------------------------------------------------------------------------------------
md_table <- c("| Dimension | Indicator | Value | Benchmark | Rating |",
              "|---|---|---|---|---|",
              sprintf("| %s | %s | %s | %s | **%s** |", scorecard$dimension, scorecard$indicator,
                      scorecard$value, scorecard$benchmark, scorecard$rating))

brief <- c(
  paste0("# Value for Money brief: ", vfm_programme),
  "",
  "> **Synthetic data.** This brief demonstrates the method on a fictional programme. No real programme, partner or donor is represented.",
  "",
  "## Programme",
  "",
  paste0("- Type and mechanism: ", pr$programme_type, " delivered by ", tolower(pr$mechanism), " in ", pr$country,
         " (", tolower(pr$conflict_setting), ")"),
  paste0("- Households reached: ", formatC(pr$households_reached, format = "d", big.mark = ","),
         "; ", pr$n_transfers, " transfers of ", fmt_usd(pr$transfer_value_usd), " each"),
  paste0("- Total cost: ", fmt_usd(pr$total_cost_usd), ", of which ", fmt_usd(pr$transfers_usd),
         " (", fmt_pct(pr$transfers_usd / pr$total_cost_usd), ") reached households as cash"),
  "",
  "## Summary",
  "",
  paste0("It cost ", fmt_usd(pr$ctr, 2), " to deliver each USD 1 of cash, against a portfolio median of ",
         fmt_usd(median(costs$ctr), 2), ". The programme raised the share of households with acceptable food consumption by ",
         round(100 * pce$did, 1), " percentage points relative to comparison households, at ",
         fmt_usd(pce$cost_per_additional_hh), " per additional household reaching acceptable consumption."),
  "",
  "## 5Es scorecard",
  "",
  md_table,
  "",
  paste0("![Programme against the portfolio](", fig_file, ")"),
  "",
  "## Recommendations",
  "",
  paste0("1. ", recs),
  "",
  "## Method",
  "",
  "- Costs: ingredients approach with shared country-office costs allocated by share of direct costs (step 2).",
  "- Efficiency benchmark: log-log model of cost per USD 1 on scale, transfer size, mechanism and setting (step 3).",
  "- Effect: difference-in-differences in acceptable Food Consumption Score with bootstrap intervals (step 5); assumes parallel trends.",
  "- Rubric: Strong = best third of the benchmark group, Weak = worst third; thresholds set in the edit block of 06_vfm_brief.R.",
  ""
)
md_file <- file.path(out_dir, paste0("VfM_brief_", vfm_programme, ".md"))
writeLines(brief, md_file)

html_file <- sub("\\.md$", ".html", md_file)
if (nzchar(Sys.which("pandoc"))) {
  old <- setwd(out_dir)
  system2("pandoc", c(shQuote(basename(md_file)), "--standalone", "--embed-resources",
                      "--metadata", shQuote(paste0("pagetitle=VfM brief ", vfm_programme)),
                      "-o", shQuote(basename(html_file))), stdout = FALSE, stderr = FALSE)
  setwd(old)
}
if (!file.exists(html_file)) message("HTML version not written (pandoc missing); the markdown brief is complete.")

# ---- 7. Workbook ------------------------------------------------------------------------------------------
sheets <- tribble(
  ~sheet,            ~description,
  "README",          "This overview",
  "vfm_scorecard",   "5Es indicators, benchmark and rating",
  "recommendations", "Rule-based recommendations from the scorecard",
  "rubric",          "Thresholds used for the ratings"
)
rubric <- tibble(
  rule = c("Strong (ranked)", "Weak (ranked)", "Efficiency vs model", "Equity", "Effectiveness"),
  threshold = c(paste0("Fewer than ", fmt_pct(strong_pct, 0), " of benchmark programmes do better"),
                paste0("At least ", fmt_pct(weak_pct, 0), " of benchmark programmes do better"),
                paste0("Adequate within +/-", fmt_pct(model_band, 0), " of predicted CTR"),
                paste0("Strong if female effect significant and >= ", fmt_pct(equity_ratio_ok, 0), " of male effect"),
                "Weak if the effect interval includes zero")
)
wb <- house_style_workbook()
add_data_sheet(wb, "README", readme_sheet(paste0("Cash_Cost_Efficiency | Step 6 VfM brief: ", vfm_programme),
  "Score one programme on the 5Es against the portfolio", sheets), wrap_cols = 2)
add_data_sheet(wb, "vfm_scorecard", scorecard)
add_data_sheet(wb, "recommendations", tibble(number = seq_along(recs), recommendation = recs), wrap_cols = 2)
add_data_sheet(wb, "rubric", rubric)
save_house_workbook(wb, file.path(out_dir, paste0("CCE_VfM_Scorecard_", vfm_programme, ".xlsx")), sheets$sheet)

cat("\nStep 6 complete\n",
    "  programme: ", vfm_programme, "\n",
    paste0("  ", scorecard$dimension, " | ", scorecard$indicator, ": ", scorecard$rating, "\n"),
    "  brief: ", md_file, "\n", sep = "")
