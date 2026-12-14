# =============================================================================
# 02_ingredients_costing.R
# Cash_Cost_Efficiency | Step 2 of 6: clean the ledger and cost each programme
#
# What this script does
#   1. Cleans the raw expenditure ledger and logs every change and deletion
#      (programme codes, zero lines, duplicate postings, missing allocation %).
#   2. Maps each raw line description to an ingredient category, a cost class
#      (Transfer / Direct / Shared / Indirect) and an activity.
#   3. Converts to USD and applies each line's allocation share.
#   4. Allocates country-office shared costs to programmes in proportion to
#      their direct costs (the base is set in the edit block).
#   5. Calculates, for every programme:
#        cost-transfer ratio (CTR) = non-transfer cost / value transferred
#        i.e. the cost of delivering each USD 1 that reaches households
#        total cost per household reached, delivery cost per household
#   6. Replays raw + cleaning log - deletion log and stops if the result does
#      not equal the clean ledger in every cell.
#   7. Writes the costing workbook and the CSVs used by steps 3 to 6.
#
# Method: ingredients approach (Levin and McEwan, 2001), as used for
# humanitarian cost-efficiency analysis by the IRC and the Dioptra consortium.
# =============================================================================

# ---- EDIT BLOCK --------------------------------------------------------------
data_dir          <- "data"
out_dir           <- "outputs/02_costing"
# base for allocating shared country-office costs:
#   "direct_excl_transfers" (default) or "direct_incl_transfers"
shared_alloc_base <- "direct_excl_transfers"
# ------------------------------------------------------------------------------

source("R/helpers.R")
check_project_root()
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

programmes <- read_csv(file.path(data_dir, "programmes.csv"), show_col_types = FALSE)
ledger_raw <- read_csv(file.path(data_dir, "ledger_raw.csv"), show_col_types = FALSE,
                       col_types = cols(.default = col_character()))

raw_cols <- names(ledger_raw)
cleaning_log <- tibble(line_id = character(), variable = character(), old_value = character(),
                       new_value = character(), change_type = character(), reason = character())
deletion_log <- tibble(line_id = character(), programme_id = character(), description = character(),
                       amount_local = character(), reason = character())

ledger <- ledger_raw

# ---- 1. Programme codes ------------------------------------------------------
fixed_code <- toupper(trimws(ledger$programme_id))
code_changed <- fixed_code != ledger$programme_id
cleaning_log <- bind_rows(cleaning_log, tibble(
  line_id = ledger$line_id[code_changed], variable = "programme_id",
  old_value = ledger$programme_id[code_changed], new_value = fixed_code[code_changed],
  change_type = "change_response",
  reason = "Programme code standardised to upper case without spaces to match the programme list"
))
ledger$programme_id <- fixed_code

known_codes <- c(programmes$programme_id, paste0("SHARED-", unique(programmes$iso3)))
unknown <- setdiff(unique(ledger$programme_id), known_codes)
if (length(unknown) > 0) stop("Ledger has programme codes not in programmes.csv: ",
                              paste(unknown, collapse = ", "), call. = FALSE)

# ---- 2. Zero-value lines -----------------------------------------------------
zero <- as.numeric(ledger$amount_local) == 0
deletion_log <- bind_rows(deletion_log, ledger[zero, ] %>%
  transmute(line_id, programme_id, description, amount_local,
            reason = "Zero-value posting carries no cost"))
ledger <- ledger[!zero, ]

# ---- 3. Duplicate postings ---------------------------------------------------
ledger <- ledger %>%
  group_by(programme_id, posting_date, description, currency, amount_local) %>%
  mutate(first_line = first(line_id), dup_rank = row_number()) %>%
  ungroup()
dups <- ledger %>% filter(dup_rank > 1)
deletion_log <- bind_rows(deletion_log, dups %>%
  transmute(line_id, programme_id, description, amount_local,
            reason = paste0("Duplicate posting: same programme, date, description, currency and amount as ",
                            first_line)))
ledger <- ledger %>% filter(dup_rank == 1) %>% select(all_of(raw_cols))

# ---- 4. Category lookup ------------------------------------------------------
category_lookup <- tribble(
  ~description_key,                      ~ingredient,                           ~cost_class, ~activity,
  "cash transfer",                       "Cash transfer value",                 "Transfer",  "Transfer",
  "cash transfers to hh",                "Cash transfer value",                 "Transfer",  "Transfer",
  "mpca transfer",                       "Cash transfer value",                 "Transfer",  "Transfer",
  "cash grant",                          "Cash transfer value",                 "Transfer",  "Transfer",
  "refund of unclaimed transfers",       "Cash transfer value",                 "Transfer",  "Transfer",
  "transfer fee",                        "Transfer fees",                       "Direct",    "Delivery",
  "fsp fees",                            "Transfer fees",                       "Direct",    "Delivery",
  "mobile money fee",                    "Transfer fees",                       "Direct",    "Delivery",
  "mm charges",                          "Transfer fees",                       "Direct",    "Delivery",
  "national staff salary",               "National staff",                      "Direct",    "Programme management",
  "salaries - national",                 "National staff",                      "Direct",    "Programme management",
  "staff cost",                          "National staff",                      "Direct",    "Programme management",
  "international staff",                 "International staff",                 "Direct",    "Programme management",
  "intl staff salary",                   "International staff",                 "Direct",    "Programme management",
  "targeting and registration",          "Targeting and registration",          "Direct",    "Targeting and accountability",
  "registration",                        "Targeting and registration",          "Direct",    "Targeting and accountability",
  "beneficiary registration",            "Targeting and registration",          "Direct",    "Targeting and accountability",
  "community engagement / aap",          "Community engagement and AAP",        "Direct",    "Targeting and accountability",
  "hotline and cfm",                     "Community engagement and AAP",        "Direct",    "Targeting and accountability",
  "aap",                                 "Community engagement and AAP",        "Direct",    "Targeting and accountability",
  "pdm survey",                          "Monitoring, evaluation and learning", "Direct",    "Monitoring",
  "m&e",                                 "Monitoring, evaluation and learning", "Direct",    "Monitoring",
  "meal activities",                     "Monitoring, evaluation and learning", "Direct",    "Monitoring",
  "vehicle running",                     "Vehicles and travel",                 "Direct",    "Programme management",
  "travel and transport",                "Vehicles and travel",                 "Direct",    "Programme management",
  "fuel and vehicle hire",               "Vehicles and travel",                 "Direct",    "Programme management",
  "sim cards / id cards",                "Beneficiary supplies",                "Direct",    "Delivery",
  "supplies",                            "Beneficiary supplies",                "Direct",    "Delivery",
  "beneficiary cards",                   "Beneficiary supplies",                "Direct",    "Delivery",
  "distribution security",               "Security",                            "Direct",    "Delivery",
  "security escorts",                    "Security",                            "Direct",    "Delivery",
  "icr",                                 "Indirect cost recovery",              "Indirect",  "Indirect",
  "indirect cost recovery",              "Indirect cost recovery",              "Indirect",  "Indirect",
  "office rent",                         "Country office premises",             "Shared",    "Shared support",
  "country office rent and utilities",   "Country office premises",             "Shared",    "Shared support",
  "country support staff",               "Country support staff",               "Shared",    "Shared support",
  "support staff (finance/hr/log)",      "Country support staff",               "Shared",    "Shared support"
)

ledger <- ledger %>%
  mutate(description_key = tolower(trimws(description))) %>%
  left_join(category_lookup, by = "description_key")
unmapped <- ledger %>% filter(is.na(ingredient)) %>% distinct(description)
if (nrow(unmapped) > 0) stop("Unmapped ledger descriptions, add them to category_lookup: ",
                             paste(unmapped$description, collapse = "; "), call. = FALSE)

# ---- 5. Missing allocation shares --------------------------------------------
miss_pct <- is.na(ledger$pct_allocated) & ledger$cost_class == "Direct"
cleaning_log <- bind_rows(cleaning_log, tibble(
  line_id = ledger$line_id[miss_pct], variable = "pct_allocated",
  old_value = NA_character_, new_value = "100", change_type = "change_response",
  reason = "Direct line charged wholly to this programme code; missing allocation share set to 100"
))
ledger$pct_allocated[miss_pct] <- "100"
if (any(is.na(ledger$pct_allocated))) stop("Allocation share still missing on non-direct lines.",
                                           call. = FALSE)

ledger_clean <- ledger %>% select(all_of(raw_cols))

# ---- 6. Replay check: raw + cleaning log - deletion log = clean ---------------
replay <- ledger_raw %>% filter(!line_id %in% deletion_log$line_id)
for (r in seq_len(nrow(cleaning_log))) {
  idx <- which(replay$line_id == cleaning_log$line_id[r])
  replay[[cleaning_log$variable[r]]][idx] <- cleaning_log$new_value[r]
}
replay <- replay %>% arrange(line_id)
check  <- ledger_clean %>% arrange(line_id)
same <- identical(dim(replay), dim(check)) &&
  all(mapply(function(a, b) identical(a, b), replay, check))
if (!same) stop("Replay check failed: raw + cleaning log - deletion log does not equal the clean ledger.",
                call. = FALSE)
cat("Replay check passed: ", nrow(check), " lines x ", ncol(check), " columns identical\n", sep = "")

# ---- 7. Cost in USD -------------------------------------------------------------
costed <- ledger %>%
  mutate(
    amount_local  = as.numeric(amount_local),
    fx_rate       = as.numeric(fx_rate),
    pct_allocated = as.numeric(pct_allocated),
    amount_usd    = amount_local / fx_rate * pct_allocated / 100
  )

direct <- costed %>% filter(!grepl("^SHARED", programme_id))
shared <- costed %>% filter(grepl("^SHARED", programme_id)) %>%
  mutate(iso3 = sub("SHARED-", "", programme_id))

# ---- 8. Shared cost allocation ---------------------------------------------------
alloc_base <- direct %>%
  filter(cost_class %in% c("Transfer", "Direct")) %>%
  group_by(programme_id) %>%
  summarise(direct_excl_transfers = sum(amount_usd[cost_class == "Direct"]),
            direct_incl_transfers = sum(amount_usd), .groups = "drop") %>%
  left_join(programmes %>% select(programme_id, iso3), by = "programme_id")

shared_pool <- shared %>%
  group_by(iso3, ingredient) %>%
  summarise(pool_usd = sum(amount_usd), .groups = "drop")

allocate_shared <- function(base_col) {
  alloc_base %>%
    group_by(iso3) %>%
    mutate(share = .data[[base_col]] / sum(.data[[base_col]])) %>%
    ungroup() %>%
    inner_join(shared_pool, by = "iso3", relationship = "many-to-many") %>%
    mutate(allocated_usd = share * pool_usd)
}

shared_allocation <- allocate_shared(shared_alloc_base) %>%
  select(programme_id, iso3, ingredient, base = all_of(shared_alloc_base), share, pool_usd, allocated_usd)

alt_base <- setdiff(c("direct_excl_transfers", "direct_incl_transfers"), shared_alloc_base)
shared_alt <- allocate_shared(alt_base) %>%
  group_by(programme_id) %>% summarise(shared_alt_usd = sum(allocated_usd), .groups = "drop")

# ---- 9. Programme cost summary -----------------------------------------------------
by_class <- direct %>%
  group_by(programme_id) %>%
  summarise(
    transfers_usd   = sum(amount_usd[cost_class == "Transfer"]),
    direct_usd      = sum(amount_usd[cost_class == "Direct"]),
    indirect_usd    = sum(amount_usd[cost_class == "Indirect"]),
    fees_usd        = sum(amount_usd[ingredient == "Transfer fees"]),
    staff_usd       = sum(amount_usd[ingredient %in% c("National staff", "International staff")]),
    .groups = "drop"
  )

programme_costs <- programmes %>%
  left_join(by_class, by = "programme_id") %>%
  left_join(shared_allocation %>% group_by(programme_id) %>%
              summarise(shared_usd = sum(allocated_usd), .groups = "drop"), by = "programme_id") %>%
  left_join(shared_alt, by = "programme_id") %>%
  mutate(
    total_cost_usd        = transfers_usd + direct_usd + indirect_usd + shared_usd,
    non_transfer_cost_usd = total_cost_usd - transfers_usd,
    ctr                   = non_transfer_cost_usd / transfers_usd,
    ctr_alt_shared_base   = (direct_usd + indirect_usd + shared_alt_usd) / transfers_usd,
    cost_per_hh_usd       = total_cost_usd / households_reached,
    delivery_cost_per_hh  = non_transfer_cost_usd / households_reached,
    transfer_per_hh_usd   = transfers_usd / households_reached,
    fee_share_of_transfer = fees_usd / transfers_usd
  ) %>%
  mutate(across(where(is.double), ~ round(.x, 4)))

stopifnot(all(programme_costs$transfers_usd > 0), !any(is.na(programme_costs$ctr)))

# portfolio summary by ingredient and by activity (share of non-transfer cost)
ingredient_summary <- bind_rows(
  direct %>% select(programme_id, ingredient, activity, cost_class, amount_usd),
  shared_allocation %>% transmute(programme_id, ingredient, activity = "Shared support",
                                  cost_class = "Shared", amount_usd = allocated_usd)
) %>%
  filter(cost_class != "Transfer") %>%
  group_by(activity, ingredient) %>%
  summarise(total_usd = round(sum(amount_usd), 0), .groups = "drop") %>%
  mutate(share_of_non_transfer_cost = round(total_usd / sum(total_usd), 4)) %>%
  arrange(desc(total_usd))

# ---- 10. Outputs ------------------------------------------------------------------
write_csv(programme_costs, file.path(out_dir, "programme_costs.csv"))
write_csv(costed,          file.path(out_dir, "ledger_costed.csv"))

sheets <- tribble(
  ~sheet,              ~description,
  "README",            "This overview",
  "ledger_raw",        "Ledger exactly as received",
  "cleaning_log",      "Every value changed, with the reason",
  "deletion_log",      "Every line removed, with the reason",
  "ledger_clean",      "Ledger after cleaning (raw + cleaning log - deletion log, replay verified)",
  "category_lookup",   "Raw description to ingredient, cost class and activity",
  "shared_allocation", paste0("Shared country-office costs allocated by ", shared_alloc_base),
  "programme_costs",   "Cost per programme: CTR, cost per household, sensitivity to the shared-cost base",
  "ingredient_summary","Portfolio non-transfer cost by activity and ingredient"
)

wb <- house_style_workbook()
add_data_sheet(wb, "README", readme_sheet(
  "Cash_Cost_Efficiency | Step 2 ingredients costing",
  "Clean the expenditure ledger and calculate cost-efficiency metrics per cash programme",
  sheets), wrap_cols = 2)
add_data_sheet(wb, "ledger_raw", ledger_raw)
add_data_sheet(wb, "cleaning_log", cleaning_log)
add_data_sheet(wb, "deletion_log", deletion_log)
add_data_sheet(wb, "ledger_clean", ledger_clean)
add_data_sheet(wb, "category_lookup", category_lookup)
add_data_sheet(wb, "shared_allocation", shared_allocation %>% mutate(across(where(is.double), ~ round(.x, 4))))
add_data_sheet(wb, "programme_costs", programme_costs)
add_data_sheet(wb, "ingredient_summary", ingredient_summary)
save_house_workbook(wb, file.path(out_dir, "CCE_Ingredients_Costing_Workbook.xlsx"), sheets$sheet)

cat("\nStep 2 complete\n",
    "  lines cleaned: ", nrow(cleaning_log), " changes, ", nrow(deletion_log), " deletions\n",
    "  median CTR:    ", round(median(programme_costs$ctr), 3),
    " (USD ", round(median(programme_costs$ctr), 2), " to deliver each USD 1)\n",
    "  CTR range:     ", round(min(programme_costs$ctr), 3), " to ", round(max(programme_costs$ctr), 3), "\n",
    "  workbook:      ", file.path(out_dir, "CCE_Ingredients_Costing_Workbook.xlsx"), "\n", sep = "")
