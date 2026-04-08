# ==============================================================================
# EU-27 MILITARY-RELATED GOODS EXPORTS TO UKRAINE
# Data Source: Eurostat COMEXT (DS-045409)
# Scope: Exports only (FLOW = 2), Reporter = each EU-27 country, Partner = UA
# HS codes: curated list of military / dual-use categories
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

START_YEAR <- "2002"
END_YEAR   <- "2025"

BASE_URL <- "https://ec.europa.eu/eurostat/api/comext/dissemination/sdmx/2.1/data/DS-045409/"

# EU-27: folder/label code -> COMEXT reporter code (GR for Greece, not EL)
EU_27 <- list(
  AT = "AT", BE = "BE", BG = "BG", HR = "HR", CY = "CY",
  CZ = "CZ", DK = "DK", EE = "EE", FI = "FI", FR = "FR",
  DE = "DE", EL = "GR", HU = "HU", IE = "IE", IT = "IT",
  LV = "LV", LT = "LT", LU = "LU", MT = "MT", NL = "NL",
  PL = "PL", PT = "PT", RO = "RO", SK = "SK", SI = "SI",
  ES = "ES", SE = "SE"
)

MILITARY_HS_CODES <- c(
  # Chapter 93 — Arms & Ammunition
  "9301", "9302", "9303", "9304", "9305", "9306", "9307",
  # Platforms & Vehicles
  "8710", "8906", "8802", "8806", "8803",
  # Explosives & Pyrotechnics
  "3601", "3602", "3603", "3604", "3606",
  # Propulsion
  "8411",
  # Electronics, Comms & Surveillance
  "8526", "8517", "8525", "8543", "8471", "8542",
  # Optics & Navigation
  "9005", "9004", "9013", "9014", "9015",
  # Personal Protection
  "6506", "6211", "6210", "6114",
  # Materials — Nuclear, CBRN & Structural
  "2844", "2845", "2850", "7326", "6909", "6914",
  # Unclassified (FIXED: Eurostat uses "99" for DS-045409)
  "99"
)

# Friendly labels for each HS code (used in the output sheet)
HS_LABELS <- c(
  "9301" = "Military weapons (artillery, rocket launchers, mortars, etc.)",
  "9302" = "Revolvers and pistols",
  "9303" = "Other firearms (sporting/hunting, muzzle-loading, signal flares)",
  "9304" = "Other arms (spring/air/gas guns, batons)",
  "9305" = "Parts & accessories for arms of 9301–9304",
  "9306" = "Bombs, grenades, torpedoes, mines, missiles, ammunition",
  "9307" = "Swords, bayonets, lances and similar arms",
  "8710" = "Tanks & armoured fighting vehicles",
  "8906" = "Warships & other vessels (excl. rowing boats)",
  "8802" = "Aircraft (helicopters, aeroplanes, military variants)",
  "8806" = "Unmanned aircraft / UAVs / drones",
  "8803" = "Parts of aircraft & spacecraft (Ch. 88)",
  "3601" = "Propellant powders",
  "3602" = "Prepared explosives (excl. propellant powders)",
  "3603" = "Safety fuses, detonating cords, igniters, electric detonators",
  "3604" = "Fireworks, signalling flares, pyrotechnic articles",
  "3606" = "Ferro-cerium; articles of combustible/incendiary materials",
  "8411" = "Turbojets, turbopropellers & other gas turbines; parts",
  "8526" = "Radar apparatus; radio navigational & remote control apparatus",
  "8517" = "Telephone & data transmission apparatus incl. tactical radios",
  "8525" = "Transmission apparatus for radio/TV; military transmitters",
  "8543" = "Electrical machines NES (incl. EW/jamming equipment)",
  "8471" = "Computers & ADP machines (ruggedised/military-grade)",
  "8542" = "Electronic integrated circuits / semiconductors",
  "9005" = "Binoculars, telescopes, night-vision optical devices",
  "9004" = "Spectacles, goggles, ballistic eyewear, NV monoculars",
  "9013" = "Lasers, laser rangefinders, designators; LCD devices",
  "9014" = "Navigational instruments (INS/GPS-resistant military nav)",
  "9015" = "Surveying, hydrographic, meteorological instruments",
  "6506" = "Safety/ballistic helmets (incl. combat helmets)",
  "6211" = "Plate carrier vests & tactical garments",
  "6210" = "Garments of felt/nonwoven fabric (incl. soft ballistic armour)",
  "6114" = "Combat base-layer & flame-resistant garments",
  "2844" = "Radioactive elements & fissile materials (U-235, Pu-239)",
  "2845" = "Isotopes NES; stable isotopes with CBRN applications",
  "2850" = "Hydrides, nitrides, azides, silicides, borides (energetic cpds)",
  "7326" = "Steel articles NES (incl. ballistic plates for body armour)",
  "6909" = "Ceramic wares for lab/technical use (incl. SiC ballistic plates)",
  "6914" = "Other ceramic articles (incl. alumina ballistic plates)",
  "99"   = "Unclassified / confidential trade (HS 99)"
)

CATEGORY_MAP <- c(
  "9301" = "Arms & Ammunition",
  "9302" = "Arms & Ammunition",
  "9303" = "Arms & Ammunition",
  "9304" = "Arms & Ammunition",
  "9305" = "Arms & Ammunition",
  "9306" = "Arms & Ammunition",
  "9307" = "Arms & Ammunition",
  "8710" = "Platforms & Vehicles",
  "8906" = "Platforms & Vehicles",
  "8802" = "Platforms & Vehicles",
  "8806" = "Platforms & Vehicles",
  "8803" = "Platforms & Vehicles",
  "3601" = "Explosives & Pyrotechnics",
  "3602" = "Explosives & Pyrotechnics",
  "3603" = "Explosives & Pyrotechnics",
  "3604" = "Explosives & Pyrotechnics",
  "3606" = "Explosives & Pyrotechnics",
  "8411" = "Propulsion",
  "8526" = "Electronics & Communications",
  "8517" = "Electronics & Communications",
  "8525" = "Electronics & Communications",
  "8543" = "Electronics & Communications",
  "8471" = "Electronics & Communications",
  "8542" = "Electronics & Communications",
  "9005" = "Optics & Navigation",
  "9004" = "Optics & Navigation",
  "9013" = "Optics & Navigation",
  "9014" = "Optics & Navigation",
  "9015" = "Optics & Navigation",
  "6506" = "Personal Protection",
  "6211" = "Personal Protection",
  "6210" = "Personal Protection",
  "6114" = "Personal Protection",
  "2844" = "Materials — Nuclear/CBRN/Structural",
  "2845" = "Materials — Nuclear/CBRN/Structural",
  "2850" = "Materials — Nuclear/CBRN/Structural",
  "7326" = "Materials — Nuclear/CBRN/Structural",
  "6909" = "Materials — Nuclear/CBRN/Structural",
  "6914" = "Materials — Nuclear/CBRN/Structural",
  "99"   = "Unclassified"
)

# ==============================================================================
# 2. FETCH FUNCTION (exports only)
# ==============================================================================

fetch_exports_ua <- function(reporter_comext, hs_codes, start, end) {
  product_str <- paste(hs_codes, collapse = "+")
  # FLOW=2 → Exports
  key <- paste0("A.", reporter_comext, ".UA.", product_str, ".2.VALUE_IN_EUROS")
  url <- paste0(BASE_URL, key)

  req <- request(url) |>
    req_url_query(format = "SDMX-CSV", startPeriod = start, endPeriod = end) |>
    req_timeout(300) |>
    req_retry(max_tries = 3, backoff = ~10)

  resp <- tryCatch(req_perform(req), error = function(e) NULL)
  if (is.null(resp)) return(data.frame())

  raw <- resp_body_string(resp)
  df  <- tryCatch(readr::read_csv(I(raw), show_col_types = FALSE), error = function(e) data.frame())
  if (nrow(df) == 0) return(data.frame())

  names(df) <- toupper(names(df))

  df |>
    mutate(
      time      = as.integer(TIME_PERIOD),
      value_eur = as.numeric(OBS_VALUE),
      hs_code   = str_sub(as.character(PRODUCT), 1, 4)
    ) |>
    select(time, reporter = REPORTER, hs_code, value_eur)
}

# ==============================================================================
# 3. MAIN LOOP — fetch data for all EU-27 countries
# ==============================================================================

# Split HS codes into chunks of 20 to stay within URL length limits
hs_chunks <- split(MILITARY_HS_CODES, ceiling(seq_along(MILITARY_HS_CODES) / 20))

all_data <- list()

for (label in names(EU_27)) {
  comext_code <- EU_27[[label]]
  message(sprintf("Fetching exports: %s (COMEXT: %s)", label, comext_code))

  country_rows <- list()
  for (i in seq_along(hs_chunks)) {
    tryCatch({
      batch <- fetch_exports_ua(comext_code, hs_chunks[[i]], START_YEAR, END_YEAR)
      if (nrow(batch) > 0) country_rows[[i]] <- batch
    }, error = function(e) {
      message(sprintf("  Chunk %d failed for %s: %s", i, label, conditionMessage(e)))
    })
    Sys.sleep(1)
  }

  if (length(country_rows) > 0) {
    df_country <- bind_rows(country_rows) |>
      mutate(country = label)
    all_data[[label]] <- df_country
  } else {
    message(sprintf("  No data returned for %s", label))
  }
}

df_all <- bind_rows(all_data)

if (nrow(df_all) == 0) {
  stop("No data fetched. Check network / API availability.")
}

# Attach labels and categories
df_all <- df_all |>
  mutate(
    label    = coalesce(HS_LABELS[hs_code], hs_code),
    category = coalesce(CATEGORY_MAP[hs_code], "Other")
  )

# ==============================================================================
# 4. DERIVED TABLES
# 99 (unclassified) is included in long format and shown separately in aggregate
# tables, but never summed together with the identified military categories.
# ==============================================================================

latest_year <- max(df_all$time, na.rm = TRUE)
latest_col  <- as.character(latest_year)

sort_by_latest <- function(df) {
  year_cols <- names(df)[grepl("^[0-9]{4}$", names(df))]
  if (length(year_cols) == 0) return(df)
  last <- year_cols[length(year_cols)]
  df |> arrange(desc(.data[[last]]))
}

# --- 4a. Long-format raw data (all codes including 99) ---
df_long <- df_all |>
  select(country, hs_code, label, category, time, value_eur) |>
  arrange(country, hs_code, time)

# --- 4b. Country x Year totals (99 excluded from sum; shown as its own column) ---
df_country_classified <- df_all |>
  filter(hs_code != "99") |>
  group_by(country, time) |>
  summarise(military_eur = sum(value_eur, na.rm = TRUE), .groups = "drop")

df_country_99 <- df_all |>
  filter(hs_code == "99") |>
  group_by(country, time) |>
  summarise(unclassified_99_eur = sum(value_eur, na.rm = TRUE), .groups = "drop")

df_country_year <- df_country_classified |>
  full_join(df_country_99, by = c("country", "time")) |>
  pivot_longer(c(military_eur, unclassified_99_eur), names_to = "series", values_to = "value_eur") |>
  mutate(series = ifelse(series == "military_eur", "Military Total", "Unclassified (99)")) |>
  pivot_wider(names_from = time, values_from = value_eur, values_fill = NA) |>
  arrange(country, series)

# --- 4c. HS-code x Year totals, EU-27 aggregate (all codes; 99 appears as its own row) ---
df_hs_year <- df_all |>
  group_by(hs_code, label, category, time) |>
  summarise(value_eur = sum(value_eur, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = time, values_from = value_eur, values_fill = NA)

# Sort: classified codes by latest year desc, 99 appended at bottom
df_hs_year_classified <- df_hs_year |> filter(hs_code != "99") |> sort_by_latest()
df_hs_year_99         <- df_hs_year |> filter(hs_code == "99")
df_hs_year <- bind_rows(df_hs_year_classified, df_hs_year_99)

# --- 4d. Category x Year totals, EU-27 aggregate (99 as its own category row) ---
df_cat_year <- df_all |>
  group_by(category, time) |>
  summarise(value_eur = sum(value_eur, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = time, values_from = value_eur, values_fill = NA)

df_cat_year_classified <- df_cat_year |> filter(category != "Unclassified") |> sort_by_latest()
df_cat_year_99         <- df_cat_year |> filter(category == "Unclassified")
df_cat_year <- bind_rows(df_cat_year_classified, df_cat_year_99)

# --- 4e. Country x HS-code, latest year only (all codes; 99 as its own row) ---
df_country_hs_latest <- df_all |>
  filter(time == latest_year) |>
  group_by(country, hs_code, label) |>
  summarise(value_eur = sum(value_eur, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = country, values_from = value_eur, values_fill = NA) |>
  arrange(hs_code)

# ==============================================================================
# 5. EXCEL OUTPUT
# ==============================================================================

wb <- createWorkbook()

style_header <- createStyle(
  fontSize = 10, fontColour = "white", fgFill = "#2E4057",
  halign = "center", textDecoration = "bold", wrapText = TRUE
)
style_num    <- createStyle(numFmt = "#,##0")
style_link   <- createStyle(fontColour = "#1F618D", textDecoration = "underline")
style_center <- createStyle(halign = "center")

write_sheet <- function(wb, name, data, freeze_row = TRUE) {
  if (nrow(data) == 0) return(invisible(NULL))
  addWorksheet(wb, name)
  writeData(wb, name, data, headerStyle = style_header)
  num_cols <- which(sapply(data, is.numeric))
  if (length(num_cols) > 0)
    addStyle(wb, name, style_num, rows = 2:(nrow(data) + 1), cols = num_cols, gridExpand = TRUE)
  if (freeze_row) freezePane(wb, name, firstRow = TRUE)
}

# Data sheets
write_sheet(wb, "1_Country_Totals",      df_country_year)
write_sheet(wb, "2_Category_Totals",     df_cat_year)
write_sheet(wb, "3_HS_Code_Totals",      df_hs_year)
write_sheet(wb, "4_Country_HS_Latest",   df_country_hs_latest)
write_sheet(wb, "5_Long_Format_Raw",     df_long)
# Column widths
setColWidths(wb, "1_Country_Totals",    cols = 1:2, widths = c(10, 25))
setColWidths(wb, "2_Category_Totals",   cols = 1,   widths = 35)
setColWidths(wb, "3_HS_Code_Totals",    cols = 1:3, widths = c(10, 65, 30))
setColWidths(wb, "4_Country_HS_Latest", cols = 1:2, widths = c(10, 65))
setColWidths(wb, "5_Long_Format_Raw",   cols = 1:4, widths = c(10, 10, 65, 30))

# --- Table of Contents ---
toc_data <- data.frame(
  Sheet = c(
    "1_Country_Totals", "2_Category_Totals", "3_HS_Code_Totals",
    "4_Country_HS_Latest", "5_Long_Format_Raw"
  ),
  Description = c(
    "Exports to Ukraine by EU-27 country, all years. Two rows per country: identified military total vs unclassified (99) — never summed together.",
    "EU-27 aggregate exports by broad military category, all years. Identified categories sorted by latest year; Unclassified (99) pinned at bottom.",
    "EU-27 aggregate exports by individual HS code, all years. Identified codes sorted by latest year; 99 pinned at bottom.",
    sprintf("Cross-tab: HS code vs reporter country for the latest available year (%d). Includes 99 as its own row.", latest_year),
    "Full long-format raw data: every country x HS code x year observation. Includes 99."
  ),
  stringsAsFactors = FALSE
)

links <- paste0("#'", toc_data$Sheet, "'!A1")
names(links) <- toc_data$Sheet
class(links) <- "hyperlink"

df_toc <- data.frame(
  `Sheet Name`            = links,
  `Contents Description`  = toc_data$Description,
  check.names = FALSE
)

addWorksheet(wb, "0_Table_of_Contents")
writeData(wb, "0_Table_of_Contents", df_toc, headerStyle = style_header)
addStyle(wb, "0_Table_of_Contents", style_link, rows = 2:(nrow(df_toc) + 1), cols = 1)
setColWidths(wb, "0_Table_of_Contents", cols = 1, widths = 25)
setColWidths(wb, "0_Table_of_Contents", cols = 2, widths = 90)

# Move ToC to front
total_sheets <- length(names(wb))
worksheetOrder(wb) <- c(total_sheets, 1:(total_sheets - 1))

out_file <- paste0("EU27_Military_Exports_to_Ukraine_", END_YEAR, ".xlsx")
saveWorkbook(wb, out_file, overwrite = TRUE)
message("Done: ", out_file)