# =============================================================================
# 03_drivers_model.R
# Cash_Cost_Efficiency | Step 3 of 6: what drives cost-efficiency?
#
# What this script does
#   Fits a log-log regression of the cost-transfer ratio (CTR) on programme
#   scale and design:
#       log(CTR) = b0 + b1 log(households reached) + b2 log(transfer per HH)
#                  + delivery mechanism + setting
#   b1 and b2 are elasticities: doubling households reached changes the CTR
#   by (2^b1 - 1) x 100 percent, holding the other factors constant.
#
#   Uncertainty is reported three ways:
#     model-based 95% confidence intervals
#     case-resampling bootstrap 95% intervals (no normality assumption)
#     leave-one-out cross-validation error (how well it predicts a new programme)
#
#   The question mirrors published cash cost-efficiency evidence, which finds
#   that programmes reaching more households and transferring more per
#   household deliver each dollar at lower cost. On this synthetic portfolio
#   the relationship is present by construction; the script shows how to
#   test it, not a new finding.
# =============================================================================

# ---- EDIT BLOCK --------------------------------------------------------------
in_file     <- "outputs/02_costing/programme_costs.csv"
out_dir     <- "outputs/03_drivers"
n_boot      <- 2000   # bootstrap replicates
seed        <- 2026
ref_mechanism <- "Mobile money"   # reference level for the mechanism effects
# ------------------------------------------------------------------------------

source("R/helpers.R")
check_project_root()
if (!file.exists(in_file)) stop("Run 02_ingredients_costing.R first.", call. = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
set.seed(seed)

pc <- read_csv(in_file, show_col_types = FALSE) %>%
  mutate(
    mechanism        = relevel(factor(mechanism), ref = ref_mechanism),
    conflict_setting = factor(conflict_setting),
    log_ctr          = log(ctr),
    log_hh           = log(households_reached),
    log_transfer     = log(transfer_per_hh_usd)
  )

model_formula <- log_ctr ~ log_hh + log_transfer + mechanism + conflict_setting

# ---- 1. Fit -----------------------------------------------------------------------
fit <- lm(model_formula, data = pc)
ci  <- confint(fit)

# ---- 2. Bootstrap ------------------------------------------------------------------
boot_coefs <- matrix(NA_real_, nrow = n_boot, ncol = length(coef(fit)),
                     dimnames = list(NULL, names(coef(fit))))
for (b in seq_len(n_boot)) {
  idx <- sample(nrow(pc), replace = TRUE)
  fb  <- lm(model_formula, data = pc[idx, ])
  cf  <- coef(fb)
  boot_coefs[b, names(cf)] <- cf
}
boot_ci <- apply(boot_coefs, 2, quantile, probs = c(0.025, 0.975), na.rm = TRUE)

coefficients <- tibble(
  term         = names(coef(fit)),
  estimate     = coef(fit),
  std_error    = summary(fit)$coefficients[, "Std. Error"],
  ci95_low     = ci[, 1],
  ci95_high    = ci[, 2],
  boot95_low   = boot_ci[1, ],
  boot95_high  = boot_ci[2, ],
  p_value      = summary(fit)$coefficients[, "Pr(>|t|)"]
) %>%
  mutate(
    plain_reading = case_when(
      term == "log_hh"       ~ "Elasticity of CTR to households reached",
      term == "log_transfer" ~ "Elasticity of CTR to transfer value per household",
      grepl("^mechanism", term) ~ paste0("CTR ratio vs ", ref_mechanism, " = exp(estimate)"),
      grepl("^conflict", term)  ~ "CTR ratio vs reference setting = exp(estimate)",
      TRUE ~ "Intercept (log scale)"
    ),
    across(where(is.double), ~ round(.x, 4))
  )

# ---- 3. Plain-language scale effects -------------------------------------------------
doubling <- function(term) {
  est <- coef(fit)[[term]]
  bt  <- boot_ci[, term]
  tibble(term = term,
         effect_of_doubling   = 2^est - 1,
         boot95_low           = 2^bt[1] - 1,
         boot95_high          = 2^bt[2] - 1)
}
scale_effects <- bind_rows(doubling("log_hh"), doubling("log_transfer")) %>%
  mutate(
    reading = paste0("Doubling ", if_else(term == "log_hh", "households reached", "transfer per household"),
                     " changes the CTR by ", fmt_pct(effect_of_doubling),
                     " (95% bootstrap interval ", fmt_pct(boot95_low), " to ", fmt_pct(boot95_high), ")"),
    across(where(is.double), ~ round(.x, 4))
  )

# ---- 4. Leave-one-out cross-validation -------------------------------------------------
loo_pred <- vapply(seq_len(nrow(pc)), function(i) {
  f <- lm(model_formula, data = pc[-i, ])
  exp(predict(f, newdata = pc[i, ]))
}, numeric(1))
loocv <- pc %>%
  transmute(programme_id, mechanism, households_reached, ctr_observed = ctr,
            ctr_predicted_loo = loo_pred,
            abs_pct_error = abs(ctr_predicted_loo - ctr_observed) / ctr_observed) %>%
  mutate(across(where(is.double), ~ round(.x, 4)))
fit_stats <- tibble(
  statistic = c("n programmes", "R-squared", "Adjusted R-squared", "Residual SE (log scale)",
                "LOOCV median absolute % error", "LOOCV mean absolute % error"),
  value = round(c(nrow(pc), summary(fit)$r.squared, summary(fit)$adj.r.squared, sigma(fit),
                  median(loocv$abs_pct_error), mean(loocv$abs_pct_error)), 4)
)

# ---- 5. Descriptive tables ---------------------------------------------------------------
ctr_by_group <- bind_rows(
  pc %>% group_by(group = as.character(mechanism)) %>% mutate(dimension = "Delivery mechanism"),
  pc %>% group_by(group = programme_type) %>% mutate(dimension = "Programme type"),
  pc %>% group_by(group = as.character(conflict_setting)) %>% mutate(dimension = "Setting")
) %>%
  group_by(dimension, group) %>%
  summarise(n = n(), median_ctr = median(ctr), min_ctr = min(ctr), max_ctr = max(ctr),
            median_cost_per_hh = median(cost_per_hh_usd), .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 4)))

# ---- 6. Figures -----------------------------------------------------------------------------
mech_levels <- levels(pc$mechanism)
pal <- setNames(cce_palette[seq_along(mech_levels)], mech_levels)
shp <- setNames(cce_shapes[seq_along(mech_levels)], mech_levels)

curve <- expand_grid(households_reached = exp(seq(log(min(pc$households_reached)),
                                                  log(max(pc$households_reached)), length.out = 100))) %>%
  mutate(log_hh = log(households_reached),
         log_transfer = median(pc$log_transfer),
         mechanism = factor(ref_mechanism, levels = mech_levels),
         conflict_setting = factor(levels(pc$conflict_setting)[1], levels = levels(pc$conflict_setting)))
pred <- predict(fit, newdata = curve, interval = "confidence")
curve <- curve %>% mutate(fit = exp(pred[, "fit"]), lwr = exp(pred[, "lwr"]), upr = exp(pred[, "upr"]))

p1 <- ggplot(pc, aes(households_reached, ctr)) +
  geom_ribbon(data = curve, aes(y = fit, ymin = lwr, ymax = upr), fill = "grey85") +
  geom_line(data = curve, aes(y = fit), colour = "grey30", linewidth = 0.7) +
  geom_point(aes(colour = mechanism, shape = mechanism), size = 2.6) +
  scale_x_log10(labels = scales::comma) +
  scale_y_log10(labels = scales::dollar_format(accuracy = 0.01)) +
  scale_colour_manual(values = pal) + scale_shape_manual(values = shp) +
  labs(title = "Larger programmes deliver each dollar at lower cost",
       subtitle = paste0("Cost to deliver USD 1 vs households reached (log scales)\nLine: model fit for ",
                         ref_mechanism, " at the median transfer, with 95% confidence band"),
       x = "Households reached", y = "Cost per USD 1 transferred", colour = NULL, shape = NULL,
       caption = "SYNTHETIC DATA: methods demonstration only") +
  theme_cce()
ggsave(file.path(out_dir, "fig_ctr_vs_households.png"), p1, width = 8, height = 5.2, dpi = 150, bg = "white")

p2 <- ggplot(pc, aes(x = reorder(as.character(mechanism), ctr, FUN = median), y = ctr)) +
  geom_boxplot(width = 0.5, outlier.shape = NA, colour = "grey40") +
  geom_jitter(aes(colour = mechanism, shape = mechanism), width = 0.12, size = 2.2, show.legend = FALSE) +
  scale_colour_manual(values = pal) + scale_shape_manual(values = shp) +
  scale_y_continuous(labels = scales::dollar_format(accuracy = 0.01)) +
  coord_flip() +
  labs(title = "Cost per USD 1 transferred by delivery mechanism", x = NULL, y = "Cost per USD 1 transferred",
       caption = "SYNTHETIC DATA: unadjusted; see coefficients for effects holding scale constant") +
  theme_cce()
ggsave(file.path(out_dir, "fig_ctr_by_mechanism.png"), p2, width = 8, height = 4.2, dpi = 150, bg = "white")

# ---- 7. Save -----------------------------------------------------------------------------------
saveRDS(fit, file.path(out_dir, "ctr_model.rds"))

sheets <- tribble(
  ~sheet,          ~description,
  "README",        "This overview",
  "model_data",    "Programme-level data used in the model",
  "coefficients",  "Estimates with model-based and bootstrap 95% intervals",
  "scale_effects", "Effect of doubling scale or transfer size, in plain language",
  "fit_stats",     "Fit and leave-one-out prediction error",
  "loocv",         "Leave-one-out predicted vs observed CTR per programme",
  "ctr_by_group",  "Unadjusted CTR by mechanism, programme type and setting"
)
wb <- house_style_workbook()
add_data_sheet(wb, "README", readme_sheet("Cash_Cost_Efficiency | Step 3 drivers of cost-efficiency",
  "Test how scale, transfer size, delivery mechanism and setting relate to cost per USD 1 transferred",
  sheets), wrap_cols = 2)
add_data_sheet(wb, "model_data", pc %>% select(programme_id, country, programme_type, mechanism,
  conflict_setting, households_reached, transfer_per_hh_usd, ctr, cost_per_hh_usd) %>%
  mutate(across(where(is.factor), as.character)))
add_data_sheet(wb, "coefficients", coefficients)
add_data_sheet(wb, "scale_effects", scale_effects, wrap_cols = 5)
add_data_sheet(wb, "fit_stats", fit_stats)
add_data_sheet(wb, "loocv", loocv %>% mutate(mechanism = as.character(mechanism)))
add_data_sheet(wb, "ctr_by_group", ctr_by_group)
save_house_workbook(wb, file.path(out_dir, "CCE_Drivers_Model_Workbook.xlsx"), sheets$sheet)

cat("\nStep 3 complete\n")
cat(paste0("  ", scale_effects$reading, "\n"), sep = "")
cat("  LOOCV median absolute error: ", fmt_pct(median(loocv$abs_pct_error)), "\n", sep = "")
cat("  model saved: ", file.path(out_dir, "ctr_model.rds"), "\n", sep = "")
