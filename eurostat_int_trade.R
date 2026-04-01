# ==============================================================================
# UNIFIED TRADE ANALYSIS: FRANCE - UKRAINE vs WORLD (WITH TOC)
# Data Source: Eurostat (DS-045409)
# Categorization: WCO Harmonized System 2022
# ==============================================================================

suppressPackageStartupMessages({
  library(httr2)
  library(readr)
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
OUT_DIR  <- if (length(args) > 1) args[2] else "."

PARTNER <- "UA" # Ukraine
START_YEAR <- "2002"
END_YEAR <- "2025"
RECENT_YEARS <- c("2021", "2022", "2023", "2024", "2025")

# Smart Aggregation Settings
DOMINANCE_THRESHOLD <- 0.85
CUTOFF_PERCENTAGE <- 0.01
TOP_N_CATEGORIES <- 10

BASE_URL <- "https://ec.europa.eu/eurostat/api/comext/dissemination/sdmx/2.1/data/DS-045409/"

# ==============================================================================
# 2. HELPER FUNCTIONS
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

  df <- readr::read_csv(I(raw), show_col_types = FALSE)
  names(df) <- toupper(names(df))

  if (nrow(df) == 0) {
    return(data.frame())
  }

  df |>
    mutate(
      time = as.numeric(TIME_PERIOD),
      flow_label = ifelse(FLOW == "1", "Import", "Export"),
      value_eur = OBS_VALUE,
      product = as.character(PRODUCT)
    ) |>
    select(time, reporter = REPORTER, partner = PARTNER, product, flow = flow_label, value_eur)
}

# --- METADATA ---
get_hs_metadata <- function() {
  message("Fetching HS descriptions...")

  section_meta <- data.frame(
    id = 1:21,
    roman = c(
      "I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX", "X",
      "XI", "XII", "XIII", "XIV", "XV", "XVI", "XVII", "XVIII", "XIX", "XX", "XXI"
    ),
    name = c(
      "Live Animals; Animal Products", "Vegetable Products", "Fats & Oils",
      "Prepared Foodstuffs; Beverages, Tobacco", "Mineral Products", "Chemicals",
      "Plastics & Rubber", "Hides, Skins, Leather", "Wood, Cork, Straw",
      "Pulp of Wood, Paper", "Textiles", "Footwear, Headgear", "Stone, Glass, Ceramics",
      "Pearls, Precious Metals", "Base Metals", "Machinery & Electrical",
      "Vehicles & Transport", "Optical, Medical, Clocks", "Arms & Ammunition",
      "Misc. Manufactured Articles", "Works of Art"
    ),
    stringsAsFactors = FALSE
  )

  sections_list <- list(
    "I" = sprintf("%02d", 1:5), "II" = sprintf("%02d", 6:14), "III" = sprintf("%02d", 15:15),
    "IV" = sprintf("%02d", 16:24), "V" = sprintf("%02d", 25:27), "VI" = sprintf("%02d", 28:38),
    "VII" = sprintf("%02d", 39:40), "VIII" = sprintf("%02d", 41:43), "IX" = sprintf("%02d", 44:46),
    "X" = sprintf("%02d", 47:49), "XI" = sprintf("%02d", 50:63), "XII" = sprintf("%02d", 64:67),
    "XIII" = sprintf("%02d", 68:70), "XIV" = sprintf("%02d", 71:71), "XV" = sprintf("%02d", 72:83),
    "XVI" = sprintf("%02d", 84:85), "XVII" = sprintf("%02d", 86:89), "XVIII" = sprintf("%02d", 90:92),
    "XIX" = sprintf("%02d", 93:93), "XX" = sprintf("%02d", 94:96), "XXI" = sprintf("%02d", 97:97)
  )

  hs_map <- stack(sections_list) |>
    rename(hs2 = values, section_roman = ind) |>
    mutate(hs2 = as.character(hs2)) |>
    left_join(section_meta, by = c("section_roman" = "roman"))

  df_desc <- tryCatch(
    {
      url_main <- "https://raw.githubusercontent.com/datasets/harmonized-system/main/data/harmonized-system.csv"
      read_csv(url_main, show_col_types = FALSE, col_types = cols(.default = "c")) |>
        select(code = hscode, description)
    },
    error = function(e) data.frame(code = character(), description = character())
  )

  return(list(sections = hs_map, descriptions = df_desc))
}

# --- PIVOT & SORT HELPERS ---
pivot_matrix <- function(df, id_cols, value_col, value_fill = NA) {
  cols_to_keep <- c("time", "flow", id_cols, value_col)
  cols_to_keep <- intersect(cols_to_keep, names(df))

  df |>
    select(all_of(cols_to_keep)) |>
    pivot_wider(
      names_from = time,
      values_from = all_of(value_col),
      values_fill = value_fill
    )
}

sort_by_latest <- function(df) {
  if (nrow(df) == 0) {
    return(df)
  }
  year_cols <- names(df)[grepl("^20[0-9]{2}$", names(df))]
  if (length(year_cols) == 0) {
    return(df)
  }

  latest_year <- max(year_cols)
  df |> arrange(desc(across(all_of(latest_year))))
}

align_order <- function(df_to_sort, df_target, key_col) {
  if (nrow(df_target) == 0) {
    return(df_to_sort)
  }

  id_cols <- intersect(names(df_target), c("flow", key_col, "label", "section_label", "product"))
  year_cols_target <- names(df_target)[grepl("^20[0-9]{2}$", names(df_target))]

  if (nrow(df_to_sort) == 0) {
    res <- df_target |> select(all_of(id_cols))
    for (y in year_cols_target) res[[y]] <- NA_real_
    return(res)
  }

  join_cols <- intersect(names(df_to_sort), id_cols)
  year_cols_sort <- names(df_to_sort)[grepl("^20[0-9]{2}$", names(df_to_sort))]

  df_to_sort_subset <- df_to_sort |> select(all_of(c(join_cols, year_cols_sort)))

  res <- df_target |>
    select(all_of(id_cols)) |>
    left_join(df_to_sort_subset, by = join_cols)

  for (y in year_cols_target) {
    if (!y %in% names(res)) res[[y]] <- NA_real_
  }

  res |> select(all_of(id_cols), all_of(sort(year_cols_target)))
}

# ==============================================================================
# MAIN EXECUTION
# ==============================================================================

meta <- get_hs_metadata()
df_sections_map <- meta$sections
df_titles <- meta$descriptions

# ------------------------------------------------------------------------------
# STEP 1-3: DATA FETCHING
# ------------------------------------------------------------------------------
message("Fetching Trend...")
df_trend <- fetch_eurostat(REPORTER, PARTNER, "TOTAL", START_YEAR, END_YEAR)
df_trend_pivot <- df_trend |>
  select(time, flow, value_eur) |>
  pivot_wider(names_from = flow, values_from = value_eur, values_fill = NA) |>
  mutate(Balance = Export - Import, Total = Export + Import) |>
  arrange(time)

message("Fetching HS2 Data...")
all_hs2_codes <- setdiff(sprintf("%02d", c(1:97, 99)), "77")
hs2_chunks <- split(all_hs2_codes, ceiling(seq_along(all_hs2_codes) / 15))

fetch_chunks <- function(partner_code) {
  res_list <- list()
  for (i in seq_along(hs2_chunks)) {
    tryCatch(
      {
        res_list[[i]] <- fetch_eurostat(REPORTER, partner_code, paste(hs2_chunks[[i]], collapse = "+"), START_YEAR, END_YEAR)
      },
      error = function(e) NULL
    )
  }
  bind_rows(res_list) |> mutate(hs2 = str_sub(product, 1, 2))
}

df_ua_hs2 <- fetch_chunks(PARTNER)
message("Fetching World Data...")
df_world_hs2 <- fetch_chunks("WORLD")

message("Fetching HS6 Data...")
target_hs6 <- df_titles |>
  filter(str_length(code) == 6) |>
  pull(code)
if (length(target_hs6) == 0) target_hs6 <- sprintf("%06d", 10101:979999)

hs6_chunks <- split(target_hs6, ceiling(seq_along(target_hs6) / 50))
df_hs6_list <- list()

for (i in seq_along(hs6_chunks)) {
  if (i %% 20 == 0) message(sprintf("  HS6 Batch %d/%d...", i, length(hs6_chunks)))
  tryCatch(
    {
      # EDITED: Switched min(RECENT_YEARS) to START_YEAR to fetch the full historical period
      batch <- fetch_eurostat(REPORTER, PARTNER, paste(hs6_chunks[[i]], collapse = "+"), START_YEAR, END_YEAR)
      if (nrow(batch) > 0) df_hs6_list[[i]] <- batch
    },
    error = function(e) NULL
  )
}

df_processed <- bind_rows(df_hs6_list) |>
  mutate(product = as.character(product), hs6 = product, hs4 = str_sub(hs6, 1, 4), hs2 = str_sub(hs6, 1, 2))

# ------------------------------------------------------------------------------
# STEP 4: SECTIONS & HS2 (SORTED & WRLD EQUIVALENTS)
# ------------------------------------------------------------------------------
message("Calculating Standard Aggregations...")

# --- A. SECTIONS ---
df_agg_sections_ua <- df_ua_hs2 |>
  left_join(df_sections_map, by = "hs2") |>
  mutate(section_label = ifelse(is.na(section_roman), "Unclassified", paste(section_roman, name, sep = " - "))) |>
  group_by(time, flow, section_label) |>
  summarise(value_eur = sum(value_eur, na.rm = TRUE), .groups = "drop")

df_sheet_sections_val <- pivot_matrix(df_agg_sections_ua, "section_label", "value_eur", NA) |>
  group_by(flow) |>
  group_split() |>
  lapply(sort_by_latest) |>
  bind_rows()

df_agg_sections_world <- df_world_hs2 |>
  left_join(df_sections_map, by = "hs2") |>
  mutate(section_label = ifelse(is.na(section_roman), "Unclassified", paste(section_roman, name, sep = " - "))) |>
  group_by(time, flow, section_label) |>
  summarise(value_eur = sum(value_eur, na.rm = TRUE), .groups = "drop")

df_sheet_sections_val_wrld <- pivot_matrix(df_agg_sections_world, "section_label", "value_eur", NA) |>
  align_order(df_sheet_sections_val, "section_label")

# --- B. HS2 ---
df_agg_hs2_ua <- df_ua_hs2 |>
  group_by(time, flow, hs2) |>
  summarise(value_eur = sum(value_eur, na.rm = TRUE), .groups = "drop") |>
  left_join(df_titles, by = c("hs2" = "code")) |>
  mutate(label = ifelse(is.na(description), hs2, paste(hs2, description, sep = " - ")))

df_sheet_hs2_val <- pivot_matrix(df_agg_hs2_ua, c("hs2", "label"), "value_eur", NA) |>
  group_by(flow) |>
  group_split() |>
  lapply(sort_by_latest) |>
  bind_rows()

df_agg_hs2_world <- df_world_hs2 |>
  group_by(time, flow, hs2) |>
  summarise(value_eur = sum(value_eur, na.rm = TRUE), .groups = "drop") |>
  left_join(df_titles, by = c("hs2" = "code")) |>
  mutate(label = ifelse(is.na(description), hs2, paste(hs2, description, sep = " - ")))

df_sheet_hs2_val_wrld <- pivot_matrix(df_agg_hs2_world, c("hs2", "label"), "value_eur", NA) |>
  align_order(df_sheet_hs2_val, "hs2")

# --- C. EXACT TOP 50 HS6 ---
df_sheet_top50_ua <- data.frame()
df_sheet_top50_wrld <- data.frame()

if (nrow(df_processed) > 0) {
  latest_year_avail <- max(df_processed$time, na.rm = TRUE)

  top_hs6_selection <- df_processed |>
    filter(time == latest_year_avail) |>
    group_by(flow) |>
    slice_max(order_by = value_eur, n = 50, with_ties = FALSE) |>
    select(flow, hs6) |>
    ungroup()

  df_top_hs6_ua_raw <- df_processed |>
    inner_join(top_hs6_selection, by = c("flow", "hs6")) |>
    left_join(df_titles, by = c("hs6" = "code")) |>
    mutate(label = paste(hs6, str_trunc(ifelse(is.na(description), "Unknown", description), 75), sep = ": "))

  df_sheet_top50_ua <- pivot_matrix(df_top_hs6_ua_raw, c("hs6", "label"), "value_eur", NA) |>
    group_by(flow) |>
    group_split() |>
    lapply(sort_by_latest) |>
    bind_rows()

  top_50_hs6_codes <- unique(top_hs6_selection$hs6)
  message("Fetching World Data for exactly these Top 50 HS6 Categories...")

  df_top_hs6_wrld_list <- list()
  chunks_top50 <- split(top_50_hs6_codes, ceiling(seq_along(top_50_hs6_codes) / 20))

  for (i in seq_along(chunks_top50)) {
    tryCatch(
      {
        # EDITED: Switched min(RECENT_YEARS) to START_YEAR to fetch the full historical period
        batch <- fetch_eurostat(REPORTER, "WORLD", paste(chunks_top50[[i]], collapse = "+"), START_YEAR, END_YEAR)
        if (nrow(batch) > 0) df_top_hs6_wrld_list[[i]] <- batch
      },
      error = function(e) NULL
    )
  }

  if (length(df_top_hs6_wrld_list) > 0) {
    df_top_hs6_wrld_raw <- bind_rows(df_top_hs6_wrld_list) |>
      mutate(product = as.character(product), hs6 = product) |>
      inner_join(top_hs6_selection, by = c("flow", "hs6")) |>
      left_join(df_titles, by = c("hs6" = "code")) |>
      mutate(label = paste(hs6, str_trunc(ifelse(is.na(description), "Unknown", description), 75), sep = ": "))

    df_sheet_top50_wrld_unaligned <- pivot_matrix(df_top_hs6_wrld_raw, c("hs6", "label"), "value_eur", NA)
    df_sheet_top50_wrld <- align_order(df_sheet_top50_wrld_unaligned, df_sheet_top50_ua, "hs6")
  }
}

# ------------------------------------------------------------------------------
# STEP 5: SMART AGGREGATION
# ------------------------------------------------------------------------------
message("Step 5: Smart Aggregation...")

df_hierarchy <- df_processed |> filter(time == as.numeric(END_YEAR))
if (nrow(df_hierarchy) == 0) df_hierarchy <- df_processed |> filter(time == (as.numeric(END_YEAR) - 1))

selection_map <- list()
all_selected_codes <- c()
flows <- c("Import", "Export")

for (f in flows) {
  df_f <- df_hierarchy |> filter(flow == f)
  if (nrow(df_f) == 0) next

  total_val <- sum(df_f$value_eur, na.rm = TRUE)
  hs4_stats <- df_f |>
    group_by(hs4) |>
    summarise(hs4_val = sum(value_eur), .groups = "drop")
  hs6_stats <- df_f |>
    group_by(hs4, hs6) |>
    summarise(hs6_val = sum(value_eur), .groups = "drop")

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
df_chart_labeled <- data.frame()
df_world_smart <- data.frame()

if (length(all_selected_codes) > 0) {
  df_chart_raw <- fetch_eurostat(REPORTER, PARTNER, paste(all_selected_codes, collapse = "+"), START_YEAR, END_YEAR)
  df_chart_labeled <- df_chart_raw |>
    left_join(df_titles, by = c("product" = "code")) |>
    mutate(label = paste0(product, ": ", str_trunc(ifelse(is.na(description), "Unknown", description), 60)))

  tryCatch(
    {
      df_world_smart <- fetch_eurostat(REPORTER, "WORLD", paste(all_selected_codes, collapse = "+"), START_YEAR, END_YEAR)
    },
    error = function(e) NULL
  )
}

build_sorted_smart_tables <- function(target_flow) {
  valid <- selection_map[[target_flow]]
  if (is.null(valid) || nrow(df_chart_labeled) == 0) {
    return(list(val_ua = data.frame(), val_wrld = data.frame()))
  }

  df_val_raw <- df_chart_labeled |> filter(flow == target_flow, product %in% valid)
  df_val_final <- pivot_matrix(df_val_raw, c("product", "label"), "value_eur", NA) |> sort_by_latest()

  df_val_wrld_final <- data.frame()
  if (nrow(df_world_smart) > 0) {
    df_wrld_raw <- df_world_smart |>
      filter(flow == target_flow, product %in% valid) |>
      left_join(df_titles, by = c("product" = "code")) |>
      mutate(label = paste0(product, ": ", str_trunc(ifelse(is.na(description), "Unknown", description), 60)))

    df_wrld_pivoted <- pivot_matrix(df_wrld_raw, c("product", "label"), "value_eur", NA)
    df_val_wrld_final <- align_order(df_wrld_pivoted, df_val_final, "product")
  }

  return(list(val_ua = df_val_final, val_wrld = df_val_wrld_final))
}

res_imp <- build_sorted_smart_tables("Import")
res_exp <- build_sorted_smart_tables("Export")

# ------------------------------------------------------------------------------
# STEP 6: EXCEL EXPORT & ToC CREATION
# ------------------------------------------------------------------------------
message("Writing Excel...")
wb <- createWorkbook()

# Standard Styles
style_header <- createStyle(fontSize = 10, fontColour = "white", fgFill = "#4F81BD", halign = "center", textDecoration = "bold")
style_num <- createStyle(numFmt = "#,##0")
style_link <- createStyle(fontColour = "blue", textDecoration = "underline") # Link styling

write_sheet <- function(wb, name, data) {
  if (nrow(data) == 0) {
    return()
  }
  addWorksheet(wb, name)
  writeData(wb, name, data, headerStyle = style_header)

  num_cols <- which(sapply(data, is.numeric))
  if (length(num_cols) > 0) {
    addStyle(wb, name, style_num, rows = 2:(nrow(data) + 1), cols = num_cols, gridExpand = TRUE)
  }
  setColWidths(wb, name, cols = 1:2, widths = 25)
}

# 1. Write Data Sheets first
write_sheet(wb, "1_Trend_Balance", df_trend_pivot)
write_sheet(wb, "2.1_Sections_Value", df_sheet_sections_val)
write_sheet(wb, "2.1_Sections_WRLD", df_sheet_sections_val_wrld)
write_sheet(wb, "2.2_HS2_Value", df_sheet_hs2_val)
write_sheet(wb, "2.2_HS2_WRLD", df_sheet_hs2_val_wrld)
write_sheet(wb, "3_Top50_HS6_Products", df_sheet_top50_ua)
write_sheet(wb, "3_Top50_HS6_WRLD", df_sheet_top50_wrld)
write_sheet(wb, "4.1_Smart_Import_Value", res_imp$val_ua)
write_sheet(wb, "4.2_Smart_Export_Value", res_exp$val_ua)
write_sheet(wb, "4.3_Smart_Import_WRLD", res_imp$val_wrld)
write_sheet(wb, "4.4_Smart_Export_WRLD", res_exp$val_wrld)

# 2. Build the dynamic Table of Contents (ToC)
message("Building Table of Contents...")
existing_sheets <- names(wb)

master_toc <- data.frame(
  Sheet = c(
    "1_Trend_Balance",
    "2.1_Sections_Value", "2.1_Sections_WRLD",
    "2.2_HS2_Value", "2.2_HS2_WRLD",
    "3_Top50_HS6_Products", "3_Top50_HS6_WRLD",
    "4.1_Smart_Import_Value", "4.2_Smart_Export_Value",
    "4.3_Smart_Import_WRLD", "4.4_Smart_Export_WRLD"
  ),
  Description = c(
    "Historical overall trade trend and balance (Total Imports/Exports) between Reporter and Partner",
    "Trade values aggregated by Harmonized System (HS) Sections (Reporter vs Partner)",
    "Trade values aggregated by HS Sections (Reporter vs World)",
    "Trade values aggregated by HS2 Chapters (Reporter vs Partner)",
    "Trade values aggregated by HS2 Chapters (Reporter vs World)",
    sprintf("Top 50 imported and exported HS6 products (100 rows total) based on the latest year for Reporter vs Partner"),
    "Corresponding World trade values for the exact same Top 50 HS6 products",
    "Dominant import categories (HS4 or HS6) using smart aggregation (Reporter vs Partner)",
    "Dominant export categories (HS4 or HS6) using smart aggregation (Reporter vs Partner)",
    "Corresponding World trade values for the dominant import categories",
    "Corresponding World trade values for the dominant export categories"
  ),
  stringsAsFactors = FALSE
)

# Filter ToC down to only sheets that successfully generated data
actual_toc <- master_toc[master_toc$Sheet %in% existing_sheets, ]

# Create native internal Excel links pointing to A1 of each sheet
links <- paste0("#'", actual_toc$Sheet, "'!A1")
names(links) <- actual_toc$Sheet # Sets the text that shows up in the cell
class(links) <- "hyperlink"

df_toc <- data.frame(
  `Sheet Name` = links,
  `Contents Description` = actual_toc$Description,
  check.names = FALSE
)

# 3. Add the ToC Sheet
addWorksheet(wb, "0_Table_of_Contents")
writeData(wb, "0_Table_of_Contents", df_toc, headerStyle = style_header)

# Style ToC Sheet
addStyle(wb, "0_Table_of_Contents", style = style_link, rows = 2:(nrow(df_toc) + 1), cols = 1)
setColWidths(wb, "0_Table_of_Contents", cols = 1, widths = 28)
setColWidths(wb, "0_Table_of_Contents", cols = 2, widths = 110)

# 4. Reorder worksheets so '0_Table_of_Contents' becomes the very first tab
total_sheets <- length(names(wb))
worksheetOrder(wb) <- c(total_sheets, 1:(total_sheets - 1))

# 5. Save Workbook
file_name <- file.path(OUT_DIR, paste0("Unified_Trade_Report_", REPORTER, "_", PARTNER, "_", END_YEAR, ".xlsx"))
saveWorkbook(wb, file_name, overwrite = TRUE)
message(paste("Done:", file_name))