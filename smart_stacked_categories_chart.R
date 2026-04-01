# ==============================================================================
# AUTOMATED TRADE BRIEFING: REPORTER - UKRAINE
# PART 2: SMART AGGREGATION (STRICTLY SEPARATED FLOWS)
# ==============================================================================

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(stringr)
  library(tidyr)
  library(openxlsx)
})

# ==============================================================================
# 1. CONFIGURATION
# ==============================================================================
args <- commandArgs(trailingOnly = TRUE)
REPORTER <- if (length(args) > 0) args[1] else "FR"
OUT_DIR <- if (length(args) > 1) args[2] else "."

PARTNER <- "UA"
START_YEAR <- "2003"
END_YEAR <- "2025"

# Logic Thresholds
DOMINANCE_THRESHOLD <- 0.85
CUTOFF_PERCENTAGE <- 0.01
TOP_N_CATEGORIES <- 10

BASE_URL <- "https://ec.europa.eu/eurostat/api/comext/dissemination/sdmx/2.1/data/DS-045409/"

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================
fetch_eurostat <- function(reporter, partner, product_code, start, end) {
  key <- paste0("A.", reporter, ".", partner, ".", product_code, ".1+2.VALUE_IN_EUROS")
  url <- paste0(BASE_URL, key)

  req <- request(url) |>
    req_url_query(format = "SDMX-CSV", startPeriod = start, endPeriod = end) |>
    req_timeout(300) |>
    req_retry(max_tries = 3)

  resp <- req_perform(req)
  raw <- resp_body_string(resp)

  # Base R used to prevent readr C++ Windows Segfaults
  df <- read.csv(text = raw, stringsAsFactors = FALSE)
  names(df) <- toupper(names(df))

  if (nrow(df) == 0) {
    return(data.frame())
  }

  df |>
    mutate(
      time = as.numeric(TIME_PERIOD),
      flow_label = ifelse(FLOW == "1", "Import", "Export"),
      value_eur = OBS_VALUE,
      PRODUCT = as.character(PRODUCT) # <-- FIX: Force to text so left_join doesn't crash
    ) |>
    select(time, reporter = REPORTER, partner = PARTNER, product = PRODUCT, flow = flow_label, value_eur)
}

get_hs_dictionary <- function() {
  tryCatch(
    {
      url_main <- "https://raw.githubusercontent.com/datasets/harmonized-system/main/data/harmonized-system.csv"
      read.csv(url_main, stringsAsFactors = FALSE, colClasses = "character") |>
        select(code = hscode, description)
    },
    error = function(e) {
      return(data.frame(code = character(), description = character()))
    }
  )
}

# ==============================================================================
# MAIN LOGIC
# ==============================================================================

message("Step 1: Fetching Totals...")
df_totals <- fetch_eurostat(REPORTER, PARTNER, "TOTAL", START_YEAR, END_YEAR)

message("Step 2: Analyzing Structure...")
df_latest <- fetch_eurostat(REPORTER, PARTNER, "", END_YEAR, END_YEAR)

# Auto-fallback if a country hasn't reported data for the current END_YEAR yet
if (nrow(df_latest) == 0) {
  message("No data found for the latest year. Falling back to previous year for structure analysis...")
  prev_year <- as.character(as.numeric(END_YEAR) - 1)
  df_latest <- fetch_eurostat(REPORTER, PARTNER, "", prev_year, prev_year)
}

# Build Hierarchy Tree
df_hierarchy <- df_latest |>
  filter(product != "TOTAL", str_length(product) >= 6) |>
  mutate(
    hs6 = str_sub(product, 1, 6),
    hs4 = str_sub(product, 1, 4),
    hs2 = str_sub(product, 1, 2)
  )

flows <- c("Import", "Export")
selection_map <- list()
all_selected_codes <- c()

for (f in flows) {
  df_f <- df_hierarchy |> filter(flow == f)
  if (nrow(df_f) == 0) next

  total_val <- sum(df_f$value_eur, na.rm = TRUE)

  hs4_stats <- df_f |>
    group_by(hs4) |>
    summarise(hs4_val = sum(value_eur, na.rm = TRUE), .groups = "drop")
  hs6_stats <- df_f |>
    group_by(hs4, hs6) |>
    summarise(hs6_val = sum(value_eur, na.rm = TRUE), .groups = "drop")

  winners <- hs6_stats |>
    left_join(hs4_stats, by = "hs4") |>
    group_by(hs4) |>
    filter(hs6_val == max(hs6_val)) |>
    slice(1) |>
    mutate(
      ratio = hs6_val / hs4_val,
      final_code = ifelse(ratio >= DOMINANCE_THRESHOLD, hs6, hs4),
      final_val = ifelse(ratio >= DOMINANCE_THRESHOLD, hs6_val, hs4_val)
    ) |>
    ungroup() |>
    filter(final_val > (total_val * CUTOFF_PERCENTAGE)) |>
    arrange(desc(final_val)) |>
    slice_head(n = TOP_N_CATEGORIES)

  selection_map[[f]] <- winners$final_code
  all_selected_codes <- c(all_selected_codes, winners$final_code)
}

all_selected_codes <- unique(all_selected_codes)
message(paste("Identified", length(all_selected_codes), "unique categories to fetch."))

df_labeled <- data.frame()
if (length(all_selected_codes) > 0) {
  query_codes <- paste(all_selected_codes, collapse = "+")
  df_history_raw <- fetch_eurostat(REPORTER, PARTNER, query_codes, START_YEAR, END_YEAR)

  dict <- get_hs_dictionary()

  if (nrow(df_history_raw) > 0) {
    df_labeled <- df_history_raw |>
      left_join(dict, by = c("product" = "code")) |>
      mutate(
        desc_clean = ifelse(is.na(description), "Unknown", description),
        short_desc = str_trunc(desc_clean, 60, "right"),
        label = paste0(product, ": ", short_desc)
      )
  }
}

build_flow_table <- function(target_flow) {
  if (nrow(df_labeled) == 0) {
    return(data.frame())
  }

  df_flow_data <- df_labeled |> filter(flow == target_flow)
  valid_products <- selection_map[[target_flow]]

  if (length(valid_products) == 0 || nrow(df_flow_data) == 0) {
    return(data.frame())
  }

  df_flow_data <- df_flow_data |> filter(product %in% valid_products)

  df_pivot <- df_flow_data |>
    select(time, label, value_eur) |>
    pivot_wider(names_from = label, values_from = value_eur, values_fill = 0)

  df_flow_total <- df_totals |>
    filter(flow == target_flow) |>
    select(time, Total_Trade = value_eur)

  if (ncol(df_pivot) < 2) {
    return(df_flow_total |> mutate(Other = Total_Trade))
  }

  final_df <- df_flow_total |>
    left_join(df_pivot, by = "time") |>
    mutate(
      Selected_Sum = rowSums(across(-c(time, Total_Trade)), na.rm = TRUE),
      Other = Total_Trade - Selected_Sum
    ) |>
    select(time, Total_Trade, everything(), -Selected_Sum)

  latest_avail_year <- max(final_df$time, na.rm = TRUE)
  row_latest <- final_df |> filter(time == latest_avail_year)
  val_cols <- setdiff(names(final_df), c("time", "Total_Trade", "Other"))
  vals <- as.numeric(row_latest[val_cols])
  names(vals) <- val_cols
  sorted_cols <- names(sort(vals, decreasing = TRUE))

  final_df |> select(time, Total_Trade, all_of(sorted_cols), Other)
}

message("Building Import Table...")
df_chart_import <- build_flow_table("Import")

message("Building Export Table...")
df_chart_export <- build_flow_table("Export")

message("Writing Excel...")
wb <- createWorkbook()
style_header <- createStyle(fontSize = 10, fontColour = "white", fgFill = "#4F81BD", textDecoration = "bold")
style_num <- createStyle(numFmt = "#,##0")

write_sheet <- function(wb, name, data) {
  if (nrow(data) == 0) {
    return(invisible())
  }
  addWorksheet(wb, name)
  writeData(wb, name, data, headerStyle = style_header)

  if (ncol(data) > 1) {
    addStyle(wb, name, style_num, rows = 2:(nrow(data) + 1), cols = 2:ncol(data), gridExpand = TRUE)
  }

  setColWidths(wb, name, cols = 1, widths = 10)
  setColWidths(wb, name, cols = 2:ncol(data), widths = 25)
  return(invisible())
}

write_sheet(wb, "Chart_Import", df_chart_import)
write_sheet(wb, "Chart_Export", df_chart_export)

file_name <- file.path(OUT_DIR, paste0("Trade_Chart_Data_", REPORTER, "_", PARTNER, ".xlsx"))
saveWorkbook(wb, file_name, overwrite = TRUE)

message(paste("Success! Saved:", file_name))