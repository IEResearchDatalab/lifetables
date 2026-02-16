#!/usr/bin/env Rscript
# generate_target_tables.R
# Generate two LaTeX tables as described in target.tex

library(data.table)

# Load project config (city_name_lower, adaptation_labels, etc.)
source("config.R")

# Input file
lt_file <- sprintf("results_csv/%s_cohort_lifetable_climate.csv", city_name_lower)
if (!file.exists(lt_file)) stop(paste("Missing lifetable file:", lt_file))
lt <- fread(lt_file)

# Basic checks
req_cols <- c("age","year","rcp","adaptation","qx_base","qx_clim")
if (!all(req_cols %in% names(lt))) stop("Input lifetable missing required columns")

# EPV helpers
annuity_due_epv <- function(qx_vec, i) {
  # drop trailing or internal NA values (stop at first NA)
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1]-1)]
  if (length(qx_vec) == 0) return(NA_real_)
  px <- 1 - qx_vec
  n <- length(qx_vec)
  kpx <- cumprod(c(1, px[-n]))
  v <- 1 / (1 + i)
  ks <- 0:(n-1)
  sum(v^ks * kpx)
}

insurance_epv <- function(qx_vec, i) {
  # drop trailing or internal NA values (stop at first NA)
  if (any(is.na(qx_vec))) qx_vec <- qx_vec[1:(which(is.na(qx_vec))[1]-1)]
  if (length(qx_vec) == 0) return(NA_real_)
  px <- 1 - qx_vec
  n <- length(qx_vec)
  kpx <- cumprod(c(1, px[-n]))
  ks <- 0:(n-1)
  v <- 1 / (1 + i)
  sum(v^(ks + 1) * kpx * qx_vec)
}

# Helper to extract qx sequence for age x at year t
get_qx_sequence <- function(age0, year0, scenario = "Base", adapt = NULL) {
  qx_seq <- numeric(0)
  k <- 0
  repeat {
    a <- age0 + k
    y <- year0 + k
    if (scenario == "Base") {
      row <- lt[age == a & year == y][1]
      if (nrow(row) == 0) break
      qx_seq <- c(qx_seq, row$qx_base)
    } else {
      row <- lt[age == a & year == y & rcp == scenario & adaptation == adapt][1]
      if (nrow(row) == 0) break
      qx_seq <- c(qx_seq, row$qx_clim)
    }
    k <- k + 1
    if (k > 200) break
  }
  qx_seq
}

# Choose adaptation label (use first defined; target tables use no adaptation)
adapt0 <- if (exists("adaptation_labels") && length(adaptation_labels) >= 1) adaptation_labels[1] else "0%"

# Map expected RCP numeric headers to what exists in the data
rcp_available <- sort(unique(lt$rcp))
find_rcp_label <- function(x) {
  m <- rcp_available[grepl(x, rcp_available)]
  if (length(m)) m[1] else NA_character_
}
rcp_map <- c("2.6" = find_rcp_label("2.6"),
             "4.5" = find_rcp_label("4.5"),
             "7.0" = find_rcp_label("7.0"),
             "8.5" = find_rcp_label("8.5"))

# Table 1: cohort age 60 at 2025, rates 0%,2%,4%
age0 <- 60
year0 <- 2025
rates <- c(0.00, 0.02, 0.04)

tbl1 <- data.table()
for (i in rates) {
  vals <- list()
  qx_base_seq <- get_qx_sequence(age0, year0, scenario = "Base")
  vals$Base_annuity <- if (length(qx_base_seq)) annuity_due_epv(qx_base_seq, i) else NA_real_
  vals$Base_insurance <- if (length(qx_base_seq)) insurance_epv(qx_base_seq, i) else NA_real_
  for (r in names(rcp_map)) {
    lab <- rcp_map[[r]]
    if (is.na(lab)) {
      vals[[paste0(r, "_ann")]] <- NA_real_
      vals[[paste0(r, "_ins")]] <- NA_real_
    } else {
      qx_seq <- get_qx_sequence(age0, year0, scenario = lab, adapt = adapt0)
      vals[[paste0(r, "_ann")]] <- if (length(qx_seq)) annuity_due_epv(qx_seq, i) else NA_real_
      vals[[paste0(r, "_ins")]] <- if (length(qx_seq)) insurance_epv(qx_seq, i) else NA_real_
    }
  }
  tbl1 <- rbindlist(list(tbl1, as.data.table(vals)), fill = TRUE)
}

# Prepare CSV outputs instead of LaTeX

if (!dir.exists("tables")) dir.create("tables")

# Helper to safely round numeric or return NA
val_round <- function(x, digits = 3) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  if (is.na(x)) return(NA_real_)
  round(as.numeric(x), digits)
}

# Table 1 CSV: Quantity, i, Base, 2.6, 4.5, 7.0, 8.5
csv1 <- data.table()
for (ri in seq_len(nrow(tbl1))) {
  i_val <- rates[ri]
  # annuity row
  row_ann <- data.table(
    Quantity = "ddot_a_60_2025",
    i = paste0(format(i_val * 100, trim = TRUE), "%"),
    Base = val_round(tbl1$Base_annuity[ri]),
    `2.6` = val_round(tbl1$`2.6_ann`[ri]),
    `4.5` = val_round(tbl1$`4.5_ann`[ri]),
    `7.0` = val_round(tbl1$`7.0_ann`[ri]),
    `8.5` = val_round(tbl1$`8.5_ann`[ri])
  )
  # insurance row
  row_ins <- data.table(
    Quantity = "A_60_2025",
    i = paste0(format(i_val * 100, trim = TRUE), "%"),
    Base = val_round(tbl1$Base_insurance[ri]),
    `2.6` = val_round(tbl1$`2.6_ins`[ri]),
    `4.5` = val_round(tbl1$`4.5_ins`[ri]),
    `7.0` = val_round(tbl1$`7.0_ins`[ri]),
    `8.5` = val_round(tbl1$`8.5_ins`[ri])
  )
  csv1 <- rbindlist(list(csv1, row_ann, row_ins), use.names = TRUE, fill = TRUE)
}

fwrite(csv1, file.path("tables", "financial_table1.csv"))
cat("Wrote: tables/financial_table1.csv\n")

# Table 2 CSV: Quantity, x, t, Base, 2.6, 4.5, 7.0, 8.5 (i = 0%)
ages <- c(20, 40, 60)
years <- c(2025, 2050)
i0 <- 0.0

csv2 <- data.table()
## For arbitrary age x at valuation year t we need qx by age/year from Eurostat projections
mort_file <- sprintf("data/%s_mortality_projections.csv", city_name_lower)
if (!file.exists(mort_file)) mort_file <- "data/bucharest_mortality_projections.csv"
if (!file.exists(mort_file)) stop("Missing mortality projections file")
mort_proj <- fread(mort_file)

# Load multipliers (by year, age, rcp, adaptation)
mult_file <- "results_csv/bucharest_mortality_multipliers_cohort.csv"
if (!file.exists(mult_file)) stop("Missing multipliers file: results_csv/bucharest_mortality_multipliers_cohort.csv")
mults <- fread(mult_file)

# Function to build qx sequence from projections (optionally applying multiplier)
get_qx_sequence_from_proj <- function(age0, year0, rcp_label = NA_character_, adapt_label = NA_character_, max_steps = 200) {
  qx_seq <- numeric(0)
  for (k in 0:(max_steps-1)) {
    a <- age0 + k
    y <- year0 + k
    tmp <- mort_proj[age == a & year == y]
    if (nrow(tmp) == 0) break
    qx_base <- tmp$qx[1]
    if (!is.na(rcp_label)) {
      mtmp <- mults[age == a & year == y & rcp == rcp_label & adaptation == adapt_label]
      if (nrow(mtmp) == 0 || is.na(mtmp$multiplier[1])) {
        # no multiplier available -> stop sequence
        break
      } else {
        qx_seq <- c(qx_seq, qx_base * mtmp$multiplier[1])
      }
    } else {
      qx_seq <- c(qx_seq, qx_base)
    }
  }
  qx_seq
}

for (qty in c("annuity", "insurance")) {
  for (a in ages) {
    for (y in years) {
      q_base_seq <- get_qx_sequence_from_proj(a, y, NA_character_, NA_character_)
      base_val <- if (length(q_base_seq)) if (qty == "annuity") annuity_due_epv(q_base_seq, i0) else insurance_epv(q_base_seq, i0) else NA_real_
      vals <- sapply(names(rcp_map), function(r) {
        lab <- rcp_map[[r]]
        if (is.na(lab)) return(NA_real_)
        qx_seq <- get_qx_sequence_from_proj(a, y, lab, adapt0)
        if (!length(qx_seq)) return(NA_real_)
        if (qty == "annuity") annuity_due_epv(qx_seq, i0) else insurance_epv(qx_seq, i0)
      })
      row <- data.table(
        Quantity = ifelse(qty == "annuity", "ddot_a_x_t", "A_x_t"),
        x = a,
        t = y,
        Base = val_round(base_val),
        `2.6` = val_round(vals["2.6"]),
        `4.5` = val_round(vals["4.5"]),
        `7.0` = val_round(vals["7.0"]),
        `8.5` = val_round(vals["8.5"])
      )
      csv2 <- rbindlist(list(csv2, row), use.names = TRUE, fill = TRUE)
    }
  }
}

fwrite(csv2, file.path("tables", "financial_table2.csv"))
cat("Wrote: tables/financial_table2.csv\n")

cat("Done. CSV tables written to tables/\n")
