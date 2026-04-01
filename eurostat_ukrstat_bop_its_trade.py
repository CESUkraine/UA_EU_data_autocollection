import sys
import os
import re
import requests
import pandas as pd
from datetime import datetime
from openpyxl import Workbook
from openpyxl.styles import PatternFill, Font, Alignment
from openpyxl.utils import get_column_letter

import warnings
warnings.filterwarnings('ignore')

# ==============================================================================
# 1. CONFIGURATION
# ==============================================================================
SDMX_BASE = "https://stat.gov.ua/sdmx/workspaces/default:integration/registry/sdmx/3.0"

HEADERS = {
    "User-Agent": "Mozilla/5.0 (Windows NT 10.0; Win64; x64) Chrome/122.0.0.0",
    "Accept": "application/json"
}

# Base IDs (can be changed to other reporter/partner pairs)
PARTNER = sys.argv[1] if len(sys.argv) > 1 else "FRA"
OUT_DIR = sys.argv[2] if len(sys.argv) > 2 else "."
REPORTER = "UA00000000000000000" 
# PARTNER = "FRA"                  
START_YEAR = 2010
END_YEAR = datetime.now().year

# ==============================================================================
# 2. SDMX METADATA TRAVERSAL (NO HARDCODING)
# ==============================================================================
def get_json(url):
    resp = requests.get(url, headers=HEADERS)
    resp.raise_for_status()
    return resp.json()

def resolve_concept_to_codelist(concept_urn):
    """Traces Concept URN -> ConceptScheme -> Codelist -> Labels"""
    labels = {}
    try:
        # 1. Parse Concept URN
        # e.g., Concept=SSSU:CS_FOREIGN_TRADE_SERVICES(12.0.0).SERVICE_TYPE
        m_concept = re.search(r'Concept=([^:]+):([^()]+)\(([^)]+)\)\.([^.]+)$', str(concept_urn))
        if not m_concept: return labels
        ag, cs_id, ver, c_id = m_concept.groups()
        
        # 2. Fetch ConceptScheme
        cs_url = f"{SDMX_BASE}/structure/conceptscheme/{ag}/{cs_id}/{ver}?detail=full"
        cs_data = get_json(cs_url)
        concepts = cs_data.get("data", {}).get("conceptSchemes", [])[0].get("concepts",[])
        concept = next((c for c in concepts if c.get("id") == c_id), None)
        if not concept: return labels
        
        # 3. Extract Codelist URN from Concept
        enum = concept.get("coreRepresentation", {}).get("enumeration", "")
        m_cl = re.search(r'Codelist=([^:]+):([^()]+)\(([^)]+)\)', str(enum))
        if not m_cl: return labels
        cl_ag, cl_id, cl_ver = m_cl.groups()
        
        # 4. Fetch Codelist
        cl_url = f"{SDMX_BASE}/structure/codelist/{cl_ag}/{cl_id}/{cl_ver}?detail=full"
        cl_data = get_json(cl_url)
        codes = cl_data.get("data", {}).get("codelists", [])[0].get("codes",[])
        
        # 5. Build Labels Dictionary
        for c in codes:
            names = c.get("names", {})
            # Prefer English, fallback to Ukrainian, fallback to raw Name/ID
            name = names.get("en", names.get("uk", c.get("name", str(c.get("id")))))
            labels[str(c["id"])] = name
            
    except Exception as e:
        print(f"      [!] Could not resolve codelist for {concept_urn}: {e}")
        
    return labels

def discover_metadata():
    print("1. Discovering 'DF_FOREIGN_TRADE_SERVICES' Dataflow...")
    flows_data = get_json(f"{SDMX_BASE}/structure/dataflow/all/all/latest?detail=full&references=none")
    flows = flows_data.get("data", {}).get("dataflows",[])
    
    target_df = next((df for df in flows if df["id"] == "DF_FOREIGN_TRADE_SERVICES"), None)
    if not target_df: raise ValueError("Could not find DF_FOREIGN_TRADE_SERVICES dataflow.")
        
    print(f"   -> Found Dataflow: {target_df['id']} (Version {target_df['version']})")
    
    struct_urn = target_df.get("structure", "")
    m_dsd = re.search(r'DataStructure=([^:]+):([^()]+)\(([^)]+)\)', struct_urn)
    dsd_agency, dsd_id, dsd_ver = m_dsd.groups()
    
    print(f"2. Fetching DSD {dsd_id}...")
    dsd_url = f"{SDMX_BASE}/structure/datastructure/{dsd_agency}/{dsd_id}/{dsd_ver}?detail=full&references=descendants"
    dsd_data = get_json(dsd_url)
    
    dsds = dsd_data.get("data", {}).get("dataStructures", [])
    comps = dsds[0].get("dataStructureComponents", {})
    dim_list = sorted(comps.get("dimensionList", {}).get("dimensions",[]), key=lambda x: x.get("position", 999))
    dim_ids = [d["id"] for d in dim_list]
    print(f"   -> Dimension Order: {dim_ids}")
    
    labels_dict = {}
    total_code = "_T"
    world_code = "_T"
    
    print("3. Resolving ConceptSchemes to Codelists dynamically...")
    for dim in dim_list:
        d_id = dim["id"].upper()
        concept_urn = dim.get("conceptIdentity")
        
        # Resolve Service Type Labels dynamically
        if "SERVICE" in d_id or "PRODUCT" in d_id:
            labels_dict = resolve_concept_to_codelist(concept_urn)
            print(f"   -> Found {len(labels_dict)} Service definitions.")
            # Dynamically identify the "Total Services" code
            for code, name in labels_dict.items():
                if name.lower() in ["total", "total services", "all services", "total, all services"]:
                    total_code = code
                    break
                    
        # Resolve Country Labels to dynamically find "World"
        if d_id in ["COUNTERPART_COUNTRY", "PARTNER", "VIS_CTY"]:
            partner_labels = resolve_concept_to_codelist(concept_urn)
            # Find the ID for World/All Countries
            for code, name in partner_labels.items():
                if name.lower() in["world", "total", "all countries", "rest of the world"]:
                    world_code = code
                    break

    return target_df, dim_ids, labels_dict, total_code, world_code

# ==============================================================================
# 3. DATA FETCHING & PARSING
# ==============================================================================
def parse_sdmx_data(json_data):
    data = json_data.get("data", {})
    structs = data.get("structures", {})
    struct = structs[0] if isinstance(structs, list) else structs
    if "dataStructures" in struct: struct = struct["dataStructures"][0].get("structure", struct["dataStructures"][0])
        
    dims = struct.get("dimensions", {})
    s_dims = dims.get("series",[])
    o_dims = dims.get("observation",[])
    s_dim_ids = [d.get("id") for d in s_dims]
    o_dim_ids = [d.get("id") for d in o_dims]
    
    def get_code(dim, idx):
        vals = dim.get("values",[])
        if vals and idx < len(vals):
            v = vals[idx]
            # THE FIX: Safely check for "id", "value" (used for years), or "name"
            return str(v.get("id", v.get("value", v.get("name", str(idx)))))
        return str(idx)

    datasets = data.get("dataSets",[])
    if not datasets: return pd.DataFrame()
    
    rows = []
    for s_key, s_val in datasets[0].get("series", {}).items():
        s_idxs =[int(x) if x else 0 for x in str(s_key).split(":")]
        s_codes = {s_dim_ids[i]: get_code(s_dims[i], s_idxs[i]) for i in range(min(len(s_dims), len(s_idxs)))}
        
        for o_key, o_val in s_val.get("observations", {}).items():
            o_idxs =[int(x) if x else 0 for x in str(o_key).split(":")]
            o_codes = {o_dim_ids[i]: get_code(o_dims[i], o_idxs[i]) for i in range(min(len(o_dims), len(o_idxs)))}
            obs_value = o_val[0] if (isinstance(o_val, list) and len(o_val) > 0) else None
            rows.append({**s_codes, **o_codes, "OBS_VALUE": obs_value})
            
    return pd.DataFrame(rows)

def fetch_and_clean_data(target_df, dim_ids, partner_code, labels_dict):
    print(f"   -> Fetching data for Partner: {partner_code}...")
    
    key_parts =[]
    for dim in dim_ids:
        dim_up = dim.upper()
        if dim_up == "FREQ": key_parts.append("A")
        elif dim_up in["REF_AREA", "REPORTER", "GEO", "REGION"]: key_parts.append(REPORTER)
        elif dim_up in["COUNTERPART_AREA", "PARTNER", "VIS_CTY", "COUNTERPART_COUNTRY"]: key_parts.append(partner_code)
        else: key_parts.append("*") 
            
    key = ".".join(key_parts)
    # Exclude detail=dataonly to preserve the TIME_PERIOD metadata array inside the JSON response
    url = f"{SDMX_BASE}/data/dataflow/{target_df['agencyID']}/{target_df['id']}/{target_df['version']}/{key}?startPeriod={START_YEAR}&dimensionAtObservation=TIME_PERIOD"
    
    try:
        raw_data = get_json(url)
    except Exception as e:
        print(f"      [!] No data for {partner_code} (or API error).")
        return pd.DataFrame()

    df = parse_sdmx_data(raw_data)
    if df.empty: return pd.DataFrame()
        
    col_map = {}
    for c in df.columns:
        cu = c.upper()
        if cu in ["INDICATOR", "FLOW"]: col_map[c] = "flow"
        elif cu in["TIME_PERIOD", "TIME"]: col_map[c] = "time"
        elif cu in["SERVICE_TYPE", "PRODUCT", "SERVICES"]: col_map[c] = "product"
    df.rename(columns=col_map, inplace=True)
    
    def map_flow(f):
        f = str(f).upper()
        if "EXPORT" in f: return "Export"
        if "IMPORT" in f: return "Import"
        return "Unknown"
        
    if "flow" in df.columns: df["flow"] = df["flow"].apply(map_flow)
    if "OBS_VALUE" in df.columns: df["value"] = pd.to_numeric(df["OBS_VALUE"], errors="coerce")
    if "time" in df.columns: df["time"] = pd.to_numeric(df["time"], errors="coerce").astype('Int64')
    
    for required_col in["time", "flow", "product", "value"]:
        if required_col not in df.columns:
            return pd.DataFrame()

    df["description"] = df["product"].map(labels_dict).fillna("Unknown")
    df["label"] = df["product"] + " - " + df["description"].str[:75]
    
    return df[["time", "flow", "product", "label", "value"]].dropna(subset=["value"])

# ==============================================================================
# 4. AGGREGATION & DATA PROCESSING
# ==============================================================================
def process_data(df_ua, df_wrld, total_code):
    print("4. Processing Data...")
    tables = {}
    
    def pivot_sort(d, id_cols, val_col):
        if d.empty: return pd.DataFrame()
        p = d.pivot_table(index=id_cols, columns="time", values=val_col, aggfunc="sum").reset_index()
        year_cols =[c for c in p.columns if str(c).isdigit()]
        if year_cols: p = p.sort_values(by=max(year_cols), ascending=False)
        return p

    def align_order(df_source, df_target, key_col):
        if df_target.empty or df_source.empty: return pd.DataFrame()
        return df_target[[key_col, "label", "flow"]].merge(df_source, on=[key_col, "label", "flow"], how="left")

    # --- 1. TREND & BALANCE ---
    df_trend = df_ua[df_ua["product"] == total_code]
    if not df_trend.empty:
        trend_pivot = df_trend.pivot_table(index="time", columns="flow", values="value", aggfunc="sum", fill_value=0).reset_index()
        for col in ["Export", "Import"]:
            if col not in trend_pivot.columns: trend_pivot[col] = 0
        trend_pivot["Balance"] = trend_pivot["Export"] - trend_pivot["Import"]
        trend_pivot["Total"] = trend_pivot["Export"] + trend_pivot["Import"]
        tables["1_Trend_Balance"] = trend_pivot.sort_values("time")

    # --- 2. MAIN / ALL CATEGORIES ---
    df_main_ua = df_ua[df_ua["product"] != total_code]
    if not df_main_ua.empty:
        p_main_ua = pivot_sort(df_main_ua, ["flow", "product", "label"], "value")
        tables["2_Detailed_Services"] = p_main_ua
        
        if not df_wrld.empty:
            p_main_wrld = pivot_sort(df_wrld[df_wrld["product"] != total_code], ["flow", "product", "label"], "value")
            tables["2_Detailed_Services_WRLD"] = align_order(p_main_wrld, p_main_ua, "product")

    return tables

# ==============================================================================
# 5. EXCEL EXPORT WITH TOC
# ==============================================================================
def export_to_excel(tables, filename):
    print(f"5. Exporting report to {filename}...")
    wb = Workbook()
    wb.remove(wb.active)
    
    header_fill = PatternFill(start_color="4F81BD", end_color="4F81BD", fill_type="solid")
    header_font = Font(color="FFFFFF", bold=True)
    header_align = Alignment(horizontal="center", vertical="center")
    
    for name in sorted(tables.keys()):
        df = tables[name]
        if df.empty: continue
        ws = wb.create_sheet(title=name)
        
        for c_idx, col_name in enumerate(df.columns, 1):
            cell = ws.cell(row=1, column=c_idx, value=str(col_name))
            cell.fill, cell.font, cell.alignment = header_fill, header_font, header_align
            ws.column_dimensions[get_column_letter(c_idx)].width = 25 if c_idx <= 3 else 15
            
        for r_idx, row in enumerate(df.itertuples(index=False), 2):
            for c_idx, val in enumerate(row, 1):
                cell = ws.cell(row=r_idx, column=c_idx, value=val)
                if isinstance(val, (int, float)): cell.number_format = '#,##0.0'
                    
    if wb.sheetnames:
        ws_toc = wb.create_sheet(title="0_Table_of_Contents", index=0)
        ws_toc.column_dimensions['A'].width, ws_toc.column_dimensions['B'].width = 30, 100
        for i, h in enumerate(["Sheet Name", "Contents Description"], 1):
            cell = ws_toc.cell(1, i, h)
            cell.font, cell.fill = header_font, header_fill
            
        desc = {
            "1_Trend_Balance": "Historical overall trade trend and balance (Total Services)",
            "2_Detailed_Services": "Trade values for all service subcategories (Ukraine vs Partner)",
            "2_Detailed_Services_WRLD": "Trade values for all service subcategories (Ukraine vs World)"
        }
        
        for idx, sheet_name in enumerate(wb.sheetnames[1:], 2):
            cell = ws_toc.cell(idx, 1, sheet_name)
            cell.hyperlink, cell.font = f"#'{sheet_name}'!A1", Font(color="0000FF", underline="single")
            ws_toc.cell(idx, 2, desc.get(sheet_name, ""))
            
    wb.save(filename)
    print(f"✅ Success! Generated: {filename}")

if __name__ == '__main__':
    try:
        target_df, dim_ids, labels_dict, total_code, world_code = discover_metadata()
        print(f"   -> Using Partner code for World: '{world_code}'")
        print(f"   -> Using Service code for Total: '{total_code}'")
        
        print("\n4. Downloading and cleaning data...")
        df_ua = fetch_and_clean_data(target_df, dim_ids, PARTNER, labels_dict)
        df_wrld = fetch_and_clean_data(target_df, dim_ids, world_code, labels_dict)
        
        if df_ua.empty:
            print("No data found for the selected reporter/partner combination.")
        else:
            tables = process_data(df_ua, df_wrld, total_code)
            filename = os.path.join(OUT_DIR, f"Ukrstat_Services_Report_UA_{PARTNER}_{END_YEAR}.xlsx")
            export_to_excel(tables, filename)
            
    except Exception as e:
        print(f"\n[!] Fatal Error: {e}")