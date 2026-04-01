# ==============================================================================
# UNIFIED PERSONS MOVEMENT ANALYSIS: REPORTER COUNTRY vs EU (UKRAINE vs TOTAL)
# Data Source: Eurostat (Via official 'eurostat' package)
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
OUT_DIR <- if (length(args) > 1) args[2] else "."

EU_AGGREGATE <- "EU27_2020"
GEOS_TO_FETCH <- c(REPORTER, EU_AGGREGATE)

PARTNER <- "UA"
CITIZENS_TO_FETCH <- c(PARTNER, "TOTAL", "EXT_EU27_2020")

START_YEAR_ANNUAL <- "2018"
END_YEAR_ANNUAL <- format(Sys.Date(), "%Y")
START_MONTH_TPS <- "2022-03"
START_MONTH_ASY <- "2021-01"
END_MONTH <- format(Sys.Date(), "%Y-%m")

# ==============================================================================
# 2. STATIC DICTIONARY
# Note: "TOTAL" and "T" are handled contextually to prevent naming collisions
# ==============================================================================
dict_static <- data.frame(
  code = c(
    "FR", "EU27_2020", "UA", "EXT_EU27_2020",
    "EDUC", "EMP", "FAM", "OTH",
    "Y_LT14", "Y14-17", "Y18-34", "Y35-64", "Y_GE65",
    "Y_LT15", "Y15-64", "Y_LT18", "Y18-64", "UNK",
    "M", "F",
    "ASY_APP", "NASY_APP", "FRST", "SSEQ" # Added "FRST" (Eurostat's new First-Time code)
  ),
  name = c(
    "France", "EU 27", "Ukraine", "Extra-EU27",
    "Education", "Employment", "Family", "Other",
    "Less than 14", "14 to 17", "18 to 34", "35 to 64", "65 or over",
    "Less than 15", "15 to 64", "Less than 18", "18 to 64", "Unknown",
    "Males", "Females",
    "Total Asylum Applicants", "First-time Applicants", "First-time Applicants", "Subsequent Applicants"
  ),
  stringsAsFactors = FALSE
)

# ==============================================================================
# 3. ROBUST FETCHING & AGGREGATION
# ==============================================================================

fetch_person_data <- function(dataset_code, start_period, end_period) {
  cat(sprintf("Fetching %-18s ", dataset_code))

  tryCatch(
    {
      raw_df <- get_eurostat(
        id = dataset_code,
        time_format = "raw",
        filters = list(geo = GEOS_TO_FETCH, citizen = CITIZENS_TO_FETCH),
        stringsAsFactors = FALSE,
        keepFlags = FALSE
      )

      if (is.null(raw_df) || nrow(raw_df) == 0) {
        cat(" Done (Empty dataset)\n")
        return(data.frame())
      }

      names(raw_df) <- toupper(names(raw_df))
      if ("TIME" %in% names(raw_df)) names(raw_df)[names(raw_df) == "TIME"] <- "TIME_PERIOD"
      if ("VALUES" %in% names(raw_df)) names(raw_df)[names(raw_df) == "VALUES"] <- "OBS_VALUE"

      # --- FIX APPLIED HERE ---
      # Intercept Eurostat's updated dimension name and standardize it
      if ("APPLICANT" %in% names(raw_df)) {
        names(raw_df)[names(raw_df) == "APPLICANT"] <- "ASYL_APP"
      }

      if ("TIME_PERIOD" %in% names(raw_df)) {
        raw_df$TIME_PERIOD <- as.character(raw_df$TIME_PERIOD)
        df <- raw_df |> filter(TIME_PERIOD >= start_period & TIME_PERIOD <= end_period)
      } else {
        df <- raw_df
      }

      if ("OBS_VALUE" %in% names(df)) {
        df$OBS_VALUE <- suppressWarnings(as.numeric(df$OBS_VALUE))
      }

      cat(" Done\n")
      return(df)
    },
    error = function(e) {
      cat(sprintf(" Failed (%s)\n", e$message))
      return(data.frame())
    }
  )
}

safe_aggregate <- function(df, row_cols, col_col, keep_reason = FALSE) {
  if (is.null(df) || nrow(df) == 0 || !col_col %in% names(df)) {
    return(data.frame())
  }

  if ("UNIT" %in% names(df)) df <- df |> filter(UNIT %in% c("PER", "NR"))

  # Dynamic Gender Filtering
  if ("SEX" %in% names(df)) {
    if ("SEX" %in% row_cols) {
      df <- df |> filter(SEX %in% c("T", "M", "F", "UNK"))
    } else {
      df <- df |> filter(SEX %in% c("T", "TOTAL"))
    }
  }

  # Dynamic Age Filtering
  if ("AGE" %in% names(df)) {
    if ("AGE" %in% row_cols) {
      target_ages <- c(
        "TOTAL", "Y_LT14", "Y14-17", "Y18-34", "Y35-64", "Y_GE65",
        "Y_LT15", "Y15-64", "Y_LT18", "Y18-64", "UNK"
      )
      df <- df |> filter(AGE %in% target_ages)
    } else {
      df <- df |> filter(AGE == "TOTAL")
    }
  }

  # Reason Breakdown Handling
  if ("REASON" %in% names(df)) {
    if (!keep_reason) {
      df <- df |> filter(REASON %in% c("TOTAL", "ALL"))
    } else {
      df <- df |> filter(!REASON %in% c("TOTAL", "ALL"))
    }
  }

  # --- FIX APPLIED HERE ---
  # Accept Eurostat's newly added codes like "FRST"
  if ("ASYL_APP" %in% names(df)) {
    if ("ASYL_APP" %in% row_cols) {
      df <- df |> filter(ASYL_APP %in% c("ASY_APP", "NASY_APP", "FRST", "SSEQ", "TOTAL"))
    } else {
      df <- df |> filter(ASYL_APP %in% c("ASY_APP", "TOTAL"))
    }
  }

  if (!"OBS_VALUE" %in% names(df)) {
    return(data.frame())
  }

  pivoted <- df |>
    group_by(across(all_of(c(intersect(row_cols, names(df)), col_col)))) |>
    summarise(value = if (all(is.na(OBS_VALUE))) NA_real_ else sum(OBS_VALUE, na.rm = TRUE), .groups = "drop") |>
    pivot_wider(names_from = all_of(col_col), values_from = value)

  return(pivoted)
}

apply_human_labels <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(df)
  }

  # Context-aware overrides for identifiers that share the code "TOTAL" or "T"
  if ("CITIZEN" %in% names(df)) df$CITIZEN <- ifelse(df$CITIZEN == "TOTAL", "All Citizenships", df$CITIZEN)
  if ("AGE" %in% names(df)) df$AGE <- ifelse(df$AGE == "TOTAL", "Total", df$AGE)
  if ("SEX" %in% names(df)) df$SEX <- ifelse(df$SEX %in% c("T", "TOTAL"), "Total", df$SEX)
  if ("REASON" %in% names(df)) df$REASON <- ifelse(df$REASON %in% c("TOTAL", "ALL"), "All Reasons", df$REASON)
  if ("ASYL_APP" %in% names(df)) df$ASYL_APP <- ifelse(df$ASYL_APP %in% c("ASY_APP", "TOTAL"), "Total Asylum Applicants", df$ASYL_APP)

  # General Dictionary Replacement
  safe_replace <- function(column) {
    matches <- match(column, dict_static$code)
    ifelse(is.na(matches), column, dict_static$name[matches])
  }

  if ("GEO" %in% names(df)) {
    df$GEO <- safe_replace(df$GEO)
    names(df)[names(df) == "GEO"] <- "Country"
  }
  if ("CITIZEN" %in% names(df)) {
    df$CITIZEN <- safe_replace(df$CITIZEN)
    names(df)[names(df) == "CITIZEN"] <- "Citizenship"
  }
  if ("REASON" %in% names(df)) {
    df$REASON <- safe_replace(df$REASON)
    names(df)[names(df) == "REASON"] <- "Reason"
  }
  if ("AGE" %in% names(df)) {
    df$AGE <- safe_replace(df$AGE)
    names(df)[names(df) == "AGE"] <- "Age"
  }
  if ("SEX" %in% names(df)) {
    df$SEX <- safe_replace(df$SEX)
    names(df)[names(df) == "SEX"] <- "Gender"
  }
  if ("ASYL_APP" %in% names(df)) {
    df$ASYL_APP <- safe_replace(df$ASYL_APP)
    names(df)[names(df) == "ASYL_APP"] <- "Applicant Type"
  }

  # Force Identifiers left, time chronologically right
  id_cols <- intersect(c("Country", "Citizenship", "Applicant Type", "Reason", "Gender", "Age"), names(df))
  time_cols <- sort(setdiff(names(df), id_cols))
  df <- df[, c(id_cols, time_cols), drop = FALSE]

  return(df)
}

generate_sheet_data <- function(ds, row_cols, start, end, keep_reason = FALSE) {
  raw <- fetch_person_data(ds, start, end)
  agg <- safe_aggregate(raw, row_cols, "TIME_PERIOD", keep_reason)
  apply_human_labels(agg)
}

# ==============================================================================
# 4. DATA PROCESSING
# ==============================================================================
message("\n--- Fetching Data ---")

sheet_tpsm <- generate_sheet_data("migr_asytpsm", c("GEO", "CITIZEN", "SEX", "AGE"), START_MONTH_TPS, END_MONTH)
sheet_tpfm <- generate_sheet_data("migr_asytpfm", c("GEO", "CITIZEN", "SEX", "AGE"), START_MONTH_TPS, END_MONTH)
sheet_umtpfm <- generate_sheet_data("migr_asyumtpfm", c("GEO", "CITIZEN", "SEX", "AGE"), START_MONTH_TPS, END_MONTH)

sheet_resfirst_geo <- generate_sheet_data("migr_resfas", c("GEO", "CITIZEN", "SEX", "AGE"), START_YEAR_ANNUAL, END_YEAR_ANNUAL)
sheet_resfirst_reason <- generate_sheet_data("migr_resfas", c("GEO", "CITIZEN", "REASON", "SEX", "AGE"), START_YEAR_ANNUAL, END_YEAR_ANNUAL, TRUE)
sheet_resvalid <- generate_sheet_data("migr_resvas", c("GEO", "CITIZEN", "SEX", "AGE"), START_YEAR_ANNUAL, END_YEAR_ANNUAL)

# Now fully restored, outputting the missing 'Applicant Type' column!
sheet_asyapp <- generate_sheet_data("migr_asyappctzm", c("GEO", "CITIZEN", "ASYL_APP", "SEX", "AGE"), START_MONTH_ASY, END_MONTH)
sheet_eirfs <- generate_sheet_data("migr_eirfs", c("GEO", "CITIZEN", "SEX", "AGE"), START_YEAR_ANNUAL, END_YEAR_ANNUAL)
sheet_pop <- generate_sheet_data("migr_pop1ctz", c("GEO", "CITIZEN", "SEX", "AGE"), START_YEAR_ANNUAL, END_YEAR_ANNUAL)
sheet_imm <- generate_sheet_data("migr_imm1ctz", c("GEO", "CITIZEN", "SEX", "AGE"), START_YEAR_ANNUAL, END_YEAR_ANNUAL)
sheet_emi <- generate_sheet_data("migr_emi1ctz", c("GEO", "CITIZEN", "SEX", "AGE"), START_YEAR_ANNUAL, END_YEAR_ANNUAL)

# ==============================================================================
# 5. EXPORT & EXCEL FORMATTING
# ==============================================================================
message("\n--- Writing Excel Workbook ---")
wb <- createWorkbook()

style_header <- createStyle(fontSize = 10, fontColour = "white", fgFill = "#4F81BD", halign = "center", textDecoration = "bold")
style_num <- createStyle(numFmt = "#,##0")
style_link <- createStyle(fontColour = "blue", textDecoration = "underline")

write_sheet <- function(wb, name, data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    return()
  }

  addWorksheet(wb, name)
  writeData(wb, name, data, headerStyle = style_header, keepNA = FALSE)

  num_cols <- which(sapply(data, is.numeric))
  if (length(num_cols) > 0) addStyle(wb, name, style_num, rows = 2:(nrow(data) + 1), cols = num_cols, gridExpand = TRUE)

  num_id_cols <- length(intersect(names(data), c("Country", "Citizenship", "Reason", "Applicant Type", "Gender", "Age")))
  if (num_id_cols > 0) setColWidths(wb, name, cols = 1:num_id_cols, widths = 20)
  setColWidths(wb, name, cols = (num_id_cols + 1):ncol(data), widths = 14)
}

sheets_list <- list(
  "1.1_Temp_Protection_Stock" = sheet_tpsm,
  "1.2_Temp_Protection_Flow" = sheet_tpfm,
  "1.3_Unaccomp_Minors_TPS" = sheet_umtpfm,
  "2.1_Res_Permits_Total" = sheet_resfirst_geo,
  "2.2_Res_Permits_Reason" = sheet_resfirst_reason,
  "2.3_Res_Permits_Valid" = sheet_resvalid,
  "3.1_Asylum_Applications" = sheet_asyapp,
  "3.2_Refused_Entry_Borders" = sheet_eirfs,
  "4.1_Population_Stock" = sheet_pop,
  "4.2_Immigration_Flow" = sheet_imm,
  "4.3_Emigration_Flow" = sheet_emi
)

for (sheet_name in names(sheets_list)) {
  write_sheet(wb, sheet_name, sheets_list[[sheet_name]])
}

# ---------------------------------------------------------
# BUILD TABLE OF CONTENTS
# ---------------------------------------------------------
message("Building Table of Contents...")
existing_sheets <- names(wb)

master_toc <- data.frame(
  Sheet = names(sheets_list),
  Code = c(
    "migr_asytpsm", "migr_asytpfm", "migr_asyumtpfm",
    "migr_resfas", "migr_resfas", "migr_resvas",
    "migr_asyappctzm", "migr_eirfs", "migr_pop1ctz",
    "migr_imm1ctz", "migr_emi1ctz"
  ),
  Description = c(
    sprintf("Stock of valid temporary protection statuses (%s vs Total) by Gender and Age", PARTNER),
    sprintf("New decisions granting temporary protection (%s vs Total) by month, Gender and Age", PARTNER),
    sprintf("Unaccompanied minors granted temporary protection (%s vs Total) by Gender", PARTNER),
    sprintf("First residence permits issued, total counts (%s vs Total) by Gender and Age", PARTNER),
    sprintf("First residence permits issued broken down by Descriptive Reason, Gender and Age"),
    sprintf("Stock of valid residence permits at year-end (%s vs Total) by Gender and Age", PARTNER),
    sprintf("First-time and subsequent asylum applications lodged by month (%s vs Total) by Applicant Type, Gender and Age", PARTNER),
    sprintf("Non-EU citizens refused entry at external borders (%s vs Total) by Gender and Age", PARTNER),
    sprintf("Total resident population stock broken down by Citizenship, Gender and Age"),
    sprintf("Annual immigration inflows (%s vs Total) by Gender and Age", PARTNER),
    sprintf("Annual emigration outflows (%s vs Total) by Gender and Age", PARTNER)
  ),
  stringsAsFactors = FALSE
)

actual_toc <- master_toc[master_toc$Sheet %in% existing_sheets, ]

if (nrow(actual_toc) > 0) {
  links <- paste0("#'", actual_toc$Sheet, "'!A1")
  names(links) <- actual_toc$Sheet
  class(links) <- "hyperlink"

  df_toc <- data.frame(
    `Sheet Name` = links,
    `Eurostat Code` = actual_toc$Code,
    `Contents Description` = actual_toc$Description,
    check.names = FALSE
  )

  addWorksheet(wb, "0_Table_of_Contents")
  writeData(wb, "0_Table_of_Contents", df_toc, headerStyle = style_header)
  addStyle(wb, "0_Table_of_Contents", style = style_link, rows = 2:(nrow(df_toc) + 1), cols = 1)

  setColWidths(wb, "0_Table_of_Contents", cols = 1, widths = 30)
  setColWidths(wb, "0_Table_of_Contents", cols = 2, widths = 20)
  setColWidths(wb, "0_Table_of_Contents", cols = 3, widths = 90)

  worksheetOrder(wb) <- c(length(names(wb)), 1:(length(names(wb)) - 1))
} else {
  message("\nWARNING: No data successfully fetched. Output will be empty.")
}

file_name <- file.path(OUT_DIR, paste0("Persons_Movement_", REPORTER, "_", PARTNER, "_vs_TOTAL_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
saveWorkbook(wb, file_name, overwrite = TRUE)
message("Done: ", file_name)