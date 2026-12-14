# =============================================================================
# 01_simulate_data.R
# Cash_Cost_Efficiency | Step 1 of 6: build the synthetic input data
#
# What this script does
#   Creates three SYNTHETIC files that stand in for what a cost analyst
#   receives from a country programme:
#     data/programmes.csv     one row per cash programme (design and scale)
#     data/ledger_raw.csv     expenditure ledger at line-item level, with the
#                             usual problems of a real finance export (label
#                             variants, local currencies, duplicate postings,
#                             zero lines, refunds, missing allocation shares)
#     data/pdm_households.csv household survey (baseline and endline, recipient
#                             and comparison households) for a subset of
#                             programmes, used for cost-effectiveness in step 5
#
#   All programmes, figures and exchange rates are invented. The cost
#   structure (fixed set-up costs plus per-household and per-transfer costs)
#   is built to resemble published cash cost-efficiency evidence, so the
#   pipeline can be demonstrated end to end. Replace these files with real
#   exports to run the same analysis on real programmes.
#
# Run order: 01 -> 02 -> 03 -> 04 -> 05 -> 06, one script at a time.
# =============================================================================

# ---- EDIT BLOCK --------------------------------------------------------------
seed          <- 2026   # change to draw a different synthetic portfolio
n_programmes  <- 48     # number of cash programmes in the portfolio
n_pdm_progs   <- 12     # programmes that also have a baseline/endline survey
hh_per_cell   <- 250    # households per programme x group x round
data_dir      <- "data"
# ------------------------------------------------------------------------------

source("R/helpers.R")
check_project_root()
set.seed(seed)
dir.create(data_dir, showWarnings = FALSE)

# ---- 1. Country parameters (illustrative only) -------------------------------
countries <- tibble(
  country     = c("Nigeria", "Kenya", "Uganda", "South Sudan", "Somalia",
                  "DR Congo", "Niger", "Ethiopia"),
  iso3        = c("NGA", "KEN", "UGA", "SSD", "SOM", "COD", "NER", "ETH"),
  currency    = c("NGN", "KES", "UGX", "SSP", "USD", "CDF", "XOF", "ETB"),
  fx_per_usd  = c(1550, 129, 3700, 4500, 1, 2850, 605, 125),
  staff_index = c(1.00, 1.20, 0.90, 1.30, 1.20, 1.00, 0.85, 0.80),
  conflict    = c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE)
)

# ---- 2. Programme design table -----------------------------------------------
programme_types <- c("MPCA", "Anticipatory cash", "Livelihoods cash grant")
mechanisms      <- c("Mobile money", "Cash in envelope", "E-voucher", "Bank/agent card")

programmes <- tibble(
  programme_id   = sprintf("CASH_%03d", seq_len(n_programmes)),
  country        = sample(countries$country, n_programmes, replace = TRUE),
  programme_type = sample(programme_types, n_programmes, replace = TRUE, prob = c(0.6, 0.2, 0.2)),
  mechanism      = sample(mechanisms, n_programmes, replace = TRUE, prob = c(0.45, 0.2, 0.2, 0.15)),
  households_reached = round(exp(runif(n_programmes, log(800), log(40000))))
) %>%
  left_join(countries %>% select(country, iso3, conflict), by = "country") %>%
  mutate(
    conflict_setting = if_else(conflict, "Conflict-affected", "Climate or economic shock"),
    transfer_value_usd = case_when(
      programme_type == "MPCA" ~ round(runif(n(), 60, 120)),
      programme_type == "Anticipatory cash" ~ round(runif(n(), 50, 100)),
      TRUE ~ round(runif(n(), 150, 400))
    ),
    n_transfers = case_when(
      programme_type == "MPCA" ~ sample(3:6, n(), replace = TRUE),
      TRUE ~ sample(1:2, n(), replace = TRUE)
    ),
    duration_months = case_when(
      programme_type == "Anticipatory cash" ~ 3L,
      TRUE ~ as.integer(n_transfers + 3L)
    ),
    start_date = as.Date("2024-01-01") + sample(0:540, n(), replace = TRUE)
  ) %>%
  select(-conflict)

# ---- 3. Raw label variants (as they appear in finance exports) --------------
label_variants <- list(
  transfer            = c("Cash transfer", "Cash transfers to HH", "MPCA transfer", "cash grant", "CASH TRANSFER "),
  transfer_fee        = c("Transfer fee", "FSP fees", "Mobile money fee", "MM charges"),
  staff_national      = c("National staff salary", "Salaries - national", "Staff cost"),
  staff_international = c("International staff", "Intl staff salary"),
  targeting           = c("Targeting and registration", "Registration", "Beneficiary registration"),
  community           = c("Community engagement / AAP", "Hotline and CFM", "AAP"),
  meal                = c("PDM survey", "M&E", "MEAL activities"),
  travel              = c("Vehicle running", "Travel and transport", "Fuel and vehicle hire"),
  supplies            = c("SIM cards / ID cards", "Supplies", "Beneficiary cards"),
  security            = c("Distribution security", "Security escorts"),
  icr                 = c("ICR", "Indirect cost recovery"),
  shared_office       = c("Office rent", "Country office rent and utilities"),
  shared_support      = c("Country support staff", "Support staff (finance/HR/log)")
)
pick_label <- function(key) sample(label_variants[[key]], 1)

fee_rate <- c("Mobile money" = 0.032, "Cash in envelope" = 0.011,
              "E-voucher" = 0.040, "Bank/agent card" = 0.022)

# ---- 4. Build the ledger, programme by programme ------------------------------
ledger_lines <- list()
for (i in seq_len(nrow(programmes))) {
  pr  <- programmes[i, ]
  cty <- countries %>% filter(country == pr$country)
  fx  <- cty$fx_per_usd
  hh  <- pr$households_reached
  m   <- pr$duration_months
  transfers_usd <- hh * pr$transfer_value_usd * pr$n_transfers

  # each line: key, description, quantity, unit_cost_usd, pct_allocated, in_usd
  lines <- tribble(
    ~key,                  ~qty,                                ~unit_usd,                          ~pct, ~in_usd,
    "transfer",            hh * pr$n_transfers,                 pr$transfer_value_usd,               100,  FALSE,
    "transfer_fee",        1,                                   transfers_usd * fee_rate[[pr$mechanism]] * runif(1, 0.8, 1.2), 100, FALSE,
    "staff_national",      m,                                   1800 * cty$staff_index,              runif(1, 40, 100), FALSE,
    "staff_national",      m * ceiling(hh / 3000),              900 * cty$staff_index,               100,  FALSE,
    "staff_national",      m,                                   1000 * cty$staff_index,              30,   FALSE,
    "staff_national",      m,                                   1000 * cty$staff_index,              50,   FALSE,
    "staff_international", m,                                   9500,                                runif(1, 8, 20), TRUE,
    "targeting",           1,                                   runif(1, 2000, 6000),                100,  FALSE,
    "targeting",           hh,                                  runif(1, 1.5, 4),                    100,  FALSE,
    "community",           1,                                   runif(1, 1500, 3500),                100,  FALSE,
    "community",           hh,                                  0.3,                                 100,  FALSE,
    "meal",                2,                                   runif(1, 4000, 9000),                100,  FALSE,
    "travel",              m,                                   runif(1, 800, 2500),                 100,  FALSE
  )
  if (pr$mechanism %in% c("Mobile money", "E-voucher", "Bank/agent card")) {
    lines <- bind_rows(lines, tibble(key = "supplies", qty = hh, unit_usd = runif(1, 1, 2.2),
                                     pct = 100, in_usd = FALSE))
  }
  if (pr$mechanism == "Cash in envelope" || pr$conflict_setting == "Conflict-affected") {
    lines <- bind_rows(lines, tibble(key = "security", qty = pr$n_transfers * ceiling(hh / 2500),
                                     unit_usd = runif(1, 400, 900), pct = 100, in_usd = FALSE))
  }

  lines <- lines %>%
    mutate(amount_usd = qty * unit_usd * pct / 100)

  # indirect cost recovery on total direct cost, posted in USD
  icr_usd <- 0.065 * sum(lines$amount_usd)
  lines <- bind_rows(lines, tibble(key = "icr", qty = 1, unit_usd = icr_usd, pct = 100,
                                   in_usd = TRUE, amount_usd = icr_usd))

  # local-currency postings carry the gross amount before allocation share
  use_usd <- lines$in_usd | cty$currency == "USD"
  lines <- lines %>%
    mutate(
      programme_id  = pr$programme_id,
      description   = vapply(key, pick_label, character(1)),
      currency      = if_else(use_usd, "USD", cty$currency),
      fx_rate       = if_else(use_usd, 1, fx),
      amount_local  = round(qty * unit_usd * fx_rate, 2),
      pct_allocated = round(pct, 1),
      posting_date  = pr$start_date + sample(0:(30 * m), n(), replace = TRUE)
    )
  # the ICR line is already a computed amount
  lines$amount_local[lines$key == "icr"] <- round(icr_usd, 2)

  # refunds of unclaimed transfers for about a quarter of programmes
  if (runif(1) < 0.25) {
    refund <- lines %>% filter(key == "transfer") %>% slice(1) %>%
      mutate(description = "Refund of unclaimed transfers",
             amount_local = -round(amount_local * runif(1, 0.01, 0.04), 2),
             posting_date = pr$start_date + 30 * m)
    lines <- bind_rows(lines, refund)
  }
  ledger_lines[[i]] <- lines
}

ledger <- bind_rows(ledger_lines)

# ---- 5. Shared country-office cost pools -------------------------------------
shared <- programmes %>%
  count(country, name = "n_prog") %>%
  left_join(countries, by = "country") %>%
  rowwise() %>%
  reframe(
    programme_id = paste0("SHARED-", iso3),
    key          = c("shared_office", "shared_support"),
    amount_usd   = c(n_prog * runif(1, 15000, 35000), n_prog * runif(1, 25000, 60000)),
    currency     = currency,
    fx_rate      = fx_per_usd
  ) %>%
  mutate(
    description   = vapply(key, pick_label, character(1)),
    amount_local  = round(amount_usd * fx_rate, 2),
    pct_allocated = 100,
    posting_date  = as.Date("2024-12-31")
  )

ledger <- bind_rows(ledger, shared)

# ---- 6. Introduce the usual finance-export problems ---------------------------
n_l <- nrow(ledger)
# duplicate postings (system re-posts)
dup_rows <- sample(which(!grepl("^SHARED", ledger$programme_id)), round(0.02 * n_l))
ledger <- bind_rows(ledger, ledger[dup_rows, ])
# zero-value lines
zero_rows <- sample(which(ledger$key %in% c("travel", "community")), 5)
ledger$amount_local[zero_rows] <- 0
# missing allocation share on some direct lines
na_rows <- sample(which(ledger$key %in% c("targeting", "meal", "travel")), 8)
ledger$pct_allocated[na_rows] <- NA
# inconsistent programme codes
code_rows <- sample(which(!grepl("^SHARED", ledger$programme_id)), 12)
ledger$programme_id[code_rows] <- paste0(tolower(ledger$programme_id[code_rows]), " ")

ledger_raw <- ledger %>%
  slice_sample(prop = 1) %>%
  arrange(posting_date) %>%
  mutate(line_id = sprintf("L%05d", row_number())) %>%
  select(line_id, programme_id, posting_date, description, currency,
         amount_local, fx_rate, pct_allocated)

# ---- 7. Household survey for cost-effectiveness -------------------------------
# Food groups in the order used for the Food Consumption Score (WFP, 2008)
food_groups <- c("cereals", "pulses", "vegetables", "fruit", "meat_fish", "dairy", "sugar", "oil")
alpha <- c(2.5, -0.3, 0.3, -1.2, -1.0, -1.3, 0.5, 0.8)

pdm_ids <- programmes %>%
  filter(programme_type == "MPCA") %>%
  slice_sample(n = n_pdm_progs) %>%
  pull(programme_id)

pdm <- list()
for (pid in pdm_ids) {
  pr <- programmes %>% filter(programme_id == pid)
  base_level   <- rnorm(1, -0.6, 0.3)
  effect       <- rnorm(1, 0.9, 0.35) * pr$transfer_value_usd / 90
  trend        <- rnorm(1, -0.15, 0.15)
  female_ratio <- runif(1, 0.5, 1.1)   # how much of the effect reaches female-headed HH

  cells <- expand_grid(group = c("Recipient", "Comparison"), round = c("Baseline", "Endline"))
  for (k in seq_len(nrow(cells))) {
    n <- hh_per_cell
    female <- rbinom(n, 1, 0.35)
    treat  <- as.integer(cells$group[k] == "Recipient")
    endl   <- as.integer(cells$round[k] == "Endline")
    eff_i  <- effect * if_else(female == 1, female_ratio, 1)
    latent <- base_level + rnorm(n, 0, 0.8) + treat * endl * eff_i + endl * trend - 0.25 * female
    days <- sapply(seq_along(food_groups), function(g) rbinom(n, 7, plogis(alpha[g] + latent)))
    colnames(days) <- paste0("fcs_", food_groups)
    pdm[[length(pdm) + 1]] <- tibble(
      programme_id = pid,
      group = cells$group[k],
      round = cells$round[k],
      hoh_gender = if_else(female == 1, "Female", "Male"),
      hh_size = pmax(1, rpois(n, 6))
    ) %>% bind_cols(as_tibble(days))
  }
}
pdm_households <- bind_rows(pdm) %>%
  mutate(uuid = sprintf("hh_%06d", row_number()), .before = 1)

# ---- 8. Save -------------------------------------------------------------------
write_csv(programmes,     file.path(data_dir, "programmes.csv"))
write_csv(ledger_raw,     file.path(data_dir, "ledger_raw.csv"))
write_csv(pdm_households, file.path(data_dir, "pdm_households.csv"))

cat("\nStep 1 complete (synthetic data)\n",
    "  programmes:     ", nrow(programmes), "\n",
    "  ledger lines:   ", nrow(ledger_raw), "\n",
    "  PDM households: ", nrow(pdm_households), " across ", length(pdm_ids), " programmes\n",
    "  files written to ", data_dir, "/\n", sep = "")
