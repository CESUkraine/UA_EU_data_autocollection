# ==============================================================================
# UNIFIED TRADE ANALYSIS: FRANCE - UKRAINE vs WORLD (SERVICES WITH TOC)
# Data Source: Eurostat (bop_its6_det)
# Categorization: BPM6 / EBOPS 2010
# ==============================================================================

suppressPackageStartupMessages({
    library(eurostat)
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
WORLD_PARTNER <- "WRL_REST" # Standard Eurostat BOP code for "Rest of the World"
START_YEAR <- "2010"
END_YEAR <- format(Sys.Date(), "%Y")

# Smart Aggregation Settings
DOMINANCE_THRESHOLD <- 0.85
CUTOFF_PERCENTAGE <- 0.01
TOP_N_CATEGORIES <- 10

# ==============================================================================
# 2. HELPER FUNCTIONS
# ==============================================================================

fetch_eurostat_services <- function(reporter, partner, start_year, end_year) {
    message(sprintf("Fetching bop_its6_det for Reporter: %s, Partner: %s...", reporter, partner))

    df_raw <- tryCatch(
        {
            get_eurostat(
                id = "bop_its6_det",
                filters = list(
                    geo = reporter,
                    partner = partner,
                    stk_flow = c("CRE", "DEB"),
                    freq = "A",
                    currency = "MIO_EUR"
                ),
                time_format = "num",
                type = "code"
            )
        },
        error = function(e) {
            message("  Error fetching data: ", e$message)
            return(data.frame())
        }
    )

    if (nrow(df_raw) == 0) {
        return(data.frame())
    }

    cnames <- names(df_raw)
    time_col <- if ("time_period" %in% tolower(cnames)) "time_period" else "time"
    val_col <- if ("obs_value" %in% tolower(cnames)) "obs_value" else "values"

    df_raw |>
        rename_with(tolower) |>
        rename(time = all_of(time_col), val = all_of(val_col)) |>
        mutate(
            time = as.numeric(time),
            # FIXED: Case insensitivity for "CRE" to correctly catch Exports
            flow_label = ifelse(toupper(stk_flow) == "CRE", "Export", "Import"),
            value_eur = val * 1e6,
            product = as.character(bop_item)
        ) |>
        filter(time >= as.numeric(start_year), time <= as.numeric(end_year)) |>
        select(time, reporter = geo, partner, product, flow = flow_label, value_eur) |>
        drop_na(value_eur)
}

# --- METADATA ---
get_ebops_metadata <- function() {
    message("Fetching EBOPS descriptions from Eurostat Dictionary...")

    df_desc <- tryCatch(
        {
            dict <- eurostat::get_eurostat_dic("bop_item")
            data.frame(
                code = as.character(dict$code_name),
                description = as.character(dict$full_name),
                stringsAsFactors = FALSE
            )
        },
        error = function(e) {
            data.frame(code = character(), description = character())
        }
    )

    main_codes <- c("SA", "SB", "SC", "SD", "SE", "SF", "SG", "SH", "SI", "SJ", "SK", "SL", "SN")

    return(list(main_categories = main_codes, descriptions = df_desc))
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
            values_fill = value_fill,
            values_fn = sum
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

    id_cols <- intersect(names(df_target), c("flow", key_col, "label", "product"))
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

meta <- get_ebops_metadata()
df_titles <- meta$descriptions
main_categories <- meta$main_categories

# ------------------------------------------------------------------------------
# STEP 1: DATA FETCHING
# ------------------------------------------------------------------------------
df_ua_all <- fetch_eurostat_services(REPORTER, PARTNER, START_YEAR, END_YEAR)
df_world_all <- fetch_eurostat_services(REPORTER, WORLD_PARTNER, START_YEAR, END_YEAR)

# ------------------------------------------------------------------------------
# STEP 2: OVERALL TREND & BALANCE
# ------------------------------------------------------------------------------
message("Calculating Trend...")
df_trend <- df_ua_all |> filter(product == "S")

df_trend_pivot <- df_trend |>
    select(time, flow, value_eur) |>
    pivot_wider(
        names_from = flow,
        values_from = value_eur,
        values_fill = 0, # FIXED: Fill with 0 instead of NA so math works cleanly
        values_fn = sum
    )

if (!"Export" %in% names(df_trend_pivot)) df_trend_pivot$Export <- 0
if (!"Import" %in% names(df_trend_pivot)) df_trend_pivot$Import <- 0

df_trend_pivot <- df_trend_pivot |>
    mutate(Balance = Export - Import, Total = Export + Import) |>
    arrange(time)

# ------------------------------------------------------------------------------
# STEP 3: MAIN CATEGORIES
# ------------------------------------------------------------------------------
message("Calculating Main Categories Aggregation...")

df_agg_main_ua <- df_ua_all |>
    filter(product %in% main_categories) |>
    left_join(df_titles, by = c("product" = "code")) |>
    mutate(label = ifelse(is.na(description), product, paste(product, description, sep = " - ")))

df_sheet_main_val <- pivot_matrix(df_agg_main_ua, c("product", "label"), "value_eur", NA) |>
    group_by(flow) |>
    group_split() |>
    lapply(sort_by_latest) |>
    bind_rows()

df_agg_main_wrld <- df_world_all |>
    filter(product %in% main_categories) |>
    left_join(df_titles, by = c("product" = "code")) |>
    mutate(label = ifelse(is.na(description), product, paste(product, description, sep = " - ")))

df_sheet_main_val_wrld <- pivot_matrix(df_agg_main_wrld, c("product", "label"), "value_eur", NA) |>
    align_order(df_sheet_main_val, "product")

# ------------------------------------------------------------------------------
# STEP 4: TOP 50 DETAILED SUBCATEGORIES
# ------------------------------------------------------------------------------
message("Calculating Top 50 Detailed Subcategories...")
df_sheet_top50_ua <- data.frame()
df_sheet_top50_wrld <- data.frame()

df_detailed_ua <- df_ua_all |> filter(nchar(product) >= 3)

if (nrow(df_detailed_ua) > 0) {
    latest_year_avail <- max(df_detailed_ua$time, na.rm = TRUE)

    top_detailed_selection <- df_detailed_ua |>
        filter(time == latest_year_avail) |>
        group_by(flow) |>
        slice_max(order_by = value_eur, n = 50, with_ties = FALSE) |>
        select(flow, product) |>
        ungroup()

    df_top_ua_raw <- df_detailed_ua |>
        inner_join(top_detailed_selection, by = c("flow", "product")) |>
        left_join(df_titles, by = c("product" = "code")) |>
        mutate(label = paste(product, str_trunc(ifelse(is.na(description), "Unknown", description), 75), sep = ": "))

    df_sheet_top50_ua <- pivot_matrix(df_top_ua_raw, c("product", "label"), "value_eur", NA) |>
        group_by(flow) |>
        group_split() |>
        lapply(sort_by_latest) |>
        bind_rows()

    if (nrow(df_world_all) > 0) {
        df_top_wrld_raw <- df_world_all |>
            inner_join(top_detailed_selection, by = c("flow", "product")) |>
            left_join(df_titles, by = c("product" = "code")) |>
            mutate(label = paste(product, str_trunc(ifelse(is.na(description), "Unknown", description), 75), sep = ": "))

        df_sheet_top50_wrld_unaligned <- pivot_matrix(df_top_wrld_raw, c("product", "label"), "value_eur", NA)
        df_sheet_top50_wrld <- align_order(df_sheet_top50_wrld_unaligned, df_sheet_top50_ua, "product")
    }
}

# ------------------------------------------------------------------------------
# STEP 5: SMART AGGREGATION
# ------------------------------------------------------------------------------
message("Step 5: Smart Aggregation...")

latest_year_smart <- if (nrow(df_ua_all) > 0) max(df_ua_all$time, na.rm = TRUE) else as.numeric(END_YEAR)
df_hierarchy <- df_ua_all |> filter(time == latest_year_smart)

selection_map <- list()
flows <- c("Import", "Export")

for (f in flows) {
    df_f <- df_hierarchy |> filter(flow == f)
    if (nrow(df_f) == 0) next

    total_val <- sum(df_f |> filter(product == "S") |> pull(value_eur), na.rm = TRUE)
    if (total_val == 0) total_val <- sum(df_f |> filter(product %in% main_categories) |> pull(value_eur), na.rm = TRUE)

    lvl1_stats <- df_f |>
        filter(nchar(product) == 2, product %in% main_categories) |>
        select(product, lvl1_val = value_eur)

    lvl2_stats <- df_f |>
        filter(nchar(product) == 3) |>
        mutate(parent = str_sub(product, 1, 2)) |>
        select(parent, product, lvl2_val = value_eur)

    winners <- lvl2_stats |>
        group_by(parent) |>
        # FIXED: Replaced filter(lvl2_val == max) with slice_max to prevent the -Inf warnings
        slice_max(order_by = lvl2_val, n = 1, with_ties = FALSE) |>
        ungroup() |>
        left_join(lvl1_stats, by = c("parent" = "product")) |>
        mutate(
            ratio = lvl2_val / lvl1_val,
            final_code = ifelse(!is.na(ratio) & ratio >= DOMINANCE_THRESHOLD, product, parent),
            final_val = ifelse(!is.na(ratio) & ratio >= DOMINANCE_THRESHOLD, lvl2_val, lvl1_val)
        ) |>
        filter(final_val > (total_val * CUTOFF_PERCENTAGE)) |>
        arrange(desc(final_val)) |>
        slice_head(n = TOP_N_CATEGORIES)

    selection_map[[f]] <- winners$final_code
}

build_sorted_smart_tables <- function(target_flow) {
    valid <- selection_map[[target_flow]]
    if (is.null(valid) || length(valid) == 0 || nrow(df_ua_all) == 0) {
        return(list(val_ua = data.frame(), val_wrld = data.frame()))
    }

    df_val_raw <- df_ua_all |>
        filter(flow == target_flow, product %in% valid) |>
        left_join(df_titles, by = c("product" = "code")) |>
        mutate(label = paste0(product, ": ", str_trunc(ifelse(is.na(description), "Unknown", description), 60)))

    df_val_final <- pivot_matrix(df_val_raw, c("product", "label"), "value_eur", NA) |> sort_by_latest()

    df_val_wrld_final <- data.frame()
    if (nrow(df_world_all) > 0) {
        df_wrld_raw <- df_world_all |>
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

style_header <- createStyle(fontSize = 10, fontColour = "white", fgFill = "#4F81BD", halign = "center", textDecoration = "bold")
style_num <- createStyle(numFmt = "#,##0")
style_link <- createStyle(fontColour = "blue", textDecoration = "underline")

write_sheet <- function(wb, name, data) {
    if (nrow(data) == 0) {
        return()
    }
    addWorksheet(wb, name)
    writeData(wb, name, data, headerStyle = style_header)

    # FIXED: Ensures 'time' column doesn't get formatted with thousands separators (like 2,011)
    num_cols <- which(sapply(data, is.numeric) & names(data) != "time")
    if (length(num_cols) > 0) {
        addStyle(wb, name, style_num, rows = 2:(nrow(data) + 1), cols = num_cols, gridExpand = TRUE)
    }
    setColWidths(wb, name, cols = 1:2, widths = 25)
}

write_sheet(wb, "1_Trend_Balance", df_trend_pivot)
write_sheet(wb, "2.1_Main_Categories_Value", df_sheet_main_val)
write_sheet(wb, "2.1_Main_Categories_WRLD", df_sheet_main_val_wrld)
write_sheet(wb, "3_Top50_Detailed_Services", df_sheet_top50_ua)
write_sheet(wb, "3_Top50_Detailed_WRLD", df_sheet_top50_wrld)
write_sheet(wb, "4.1_Smart_Import_Value", res_imp$val_ua)
write_sheet(wb, "4.2_Smart_Export_Value", res_exp$val_ua)
write_sheet(wb, "4.3_Smart_Import_WRLD", res_imp$val_wrld)
write_sheet(wb, "4.4_Smart_Export_WRLD", res_exp$val_wrld)

message("Building Table of Contents...")
existing_sheets <- names(wb)

master_toc <- data.frame(
    Sheet = c(
        "1_Trend_Balance",
        "2.1_Main_Categories_Value", "2.1_Main_Categories_WRLD",
        "3_Top50_Detailed_Services", "3_Top50_Detailed_WRLD",
        "4.1_Smart_Import_Value", "4.2_Smart_Export_Value",
        "4.3_Smart_Import_WRLD", "4.4_Smart_Export_WRLD"
    ),
    Description = c(
        "Historical overall trade trend and balance (Total Services) between Reporter and Partner",
        "Trade values aggregated by Top-level BPM6/EBOPS Main Categories (Reporter vs Partner)",
        "Trade values aggregated by Top-level BPM6/EBOPS Main Categories (Reporter vs World)",
        "Top 50 imported/exported detailed subcategories based on the latest year for Reporter vs Partner",
        "Corresponding World trade values for the exact same Top 50 detailed subcategories",
        "Dominant import categories using Smart Aggregation (Reporter vs Partner)",
        "Dominant export categories using Smart Aggregation (Reporter vs Partner)",
        "Corresponding World trade values for the dominant import categories",
        "Corresponding World trade values for the dominant export categories"
    ),
    stringsAsFactors = FALSE
)

actual_toc <- master_toc[master_toc$Sheet %in% existing_sheets, ]

links <- paste0("#'", actual_toc$Sheet, "'!A1")
names(links) <- actual_toc$Sheet
class(links) <- "hyperlink"

df_toc <- data.frame(
    `Sheet Name` = links,
    `Contents Description` = actual_toc$Description,
    check.names = FALSE
)

addWorksheet(wb, "0_Table_of_Contents")
writeData(wb, "0_Table_of_Contents", df_toc, headerStyle = style_header)

addStyle(wb, "0_Table_of_Contents", style = style_link, rows = 2:(nrow(df_toc) + 1), cols = 1)
setColWidths(wb, "0_Table_of_Contents", cols = 1, widths = 28)
setColWidths(wb, "0_Table_of_Contents", cols = 2, widths = 110)

total_sheets <- length(names(wb))
worksheetOrder(wb) <- c(total_sheets, 1:(total_sheets - 1))

file_name <- file.path(OUT_DIR, paste0("Unified_Trade_Report_", REPORTER, "_", PARTNER, "_", END_YEAR, ".xlsx"))
saveWorkbook(wb, file_name, overwrite = TRUE)
message(paste("Done:", file_name))