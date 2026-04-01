import os
import subprocess
import time
import glob

# Mapping: Folder Name -> {"std": Standard Eurostat, "comext": Eurostat COMEXT, "iso3": Ukrstat}
# Fixes Greece (EL/GR/GRC) and cleanly organizes all 3 code systems.
EU_27 = {
    "AT": {"std": "AT", "comext": "AT", "iso3": "AUT"},
    "BE": {"std": "BE", "comext": "BE", "iso3": "BEL"},
    "BG": {"std": "BG", "comext": "BG", "iso3": "BGR"},
    "HR": {"std": "HR", "comext": "HR", "iso3": "HRV"},
    "CY": {"std": "CY", "comext": "CY", "iso3": "CYP"},
    "CZ": {"std": "CZ", "comext": "CZ", "iso3": "CZE"},
    "DK": {"std": "DK", "comext": "DK", "iso3": "DNK"},
    "EE": {"std": "EE", "comext": "EE", "iso3": "EST"},
    "FI": {"std": "FI", "comext": "FI", "iso3": "FIN"},
    "FR": {"std": "FR", "comext": "FR", "iso3": "FRA"},
    "DE": {"std": "DE", "comext": "DE", "iso3": "DEU"},
    "EL": {"std": "EL", "comext": "GR", "iso3": "GRC"},  # <--- GREECE FIX
    "HU": {"std": "HU", "comext": "HU", "iso3": "HUN"},
    "IE": {"std": "IE", "comext": "IE", "iso3": "IRL"},
    "IT": {"std": "IT", "comext": "IT", "iso3": "ITA"},
    "LV": {"std": "LV", "comext": "LV", "iso3": "LVA"},
    "LT": {"std": "LT", "comext": "LT", "iso3": "LTU"},
    "LU": {"std": "LU", "comext": "LU", "iso3": "LUX"},
    "MT": {"std": "MT", "comext": "MT", "iso3": "MLT"},
    "NL": {"std": "NL", "comext": "NL", "iso3": "NLD"},
    "PL": {"std": "PL", "comext": "PL", "iso3": "POL"},
    "PT": {"std": "PT", "comext": "PT", "iso3": "PRT"},
    "RO": {"std": "RO", "comext": "RO", "iso3": "ROU"},
    "SK": {"std": "SK", "comext": "SK", "iso3": "SVK"},
    "SI": {"std": "SI", "comext": "SI", "iso3": "SVN"},
    "ES": {"std": "ES", "comext": "ES", "iso3": "ESP"},
    "SE": {"std": "SE", "comext": "SE", "iso3": "SWE"}
}

BASE_OUT_DIR = "EU_Ukraine_Briefs"
os.makedirs(BASE_OUT_DIR, exist_ok=True)

# Define scripts, which code system they use, and what their output file looks like
SCRIPTS =[
    ("Rscript", "eurostat_int_trade.R",             "comext", "Unified_Trade_Report_{code}_UA_*.xlsx"),
    ("Rscript", "smart_stacked_categories_chart.R", "comext", "Trade_Chart_Data_{code}_UA*.xlsx"),
    ("Rscript", "eurostat_bop_its6_trade.R",        "std",    "Unified_Services_Report_{code}_UA_*.xlsx"),
    ("Rscript", "eurostat_persons_movement.R",      "std",    "Persons_Movement_{code}_UA_vs_TOTAL_*.xlsx"),
    ("python",  "eurostat_ukrstat_bop_its_trade.py","iso3",   "Ukrstat_Services_Report_UA_{code}_*.xlsx") 
]

def run_pipeline():
    for folder_code, codes in EU_27.items():
        print(f"\n{'='*50}\n🚀 PROCESSING COUNTRY: {folder_code} ({codes['iso3']})\n{'='*50}")
        
        country_dir = os.path.join(BASE_OUT_DIR, folder_code)
        os.makedirs(country_dir, exist_ok=True)
        
        for engine, script_name, code_type, output_pattern in SCRIPTS:
            # 1. Check if script exists
            if not os.path.exists(script_name):
                print(f"  ❌ [ERROR] Orchestrator cannot find '{script_name}'!")
                continue
            
            # 2. Get the specific code required by this script (e.g., GR vs EL)
            target_code = codes[code_type]
            
            # 3. SMART SKIP: Check if the file has already been generated
            search_pattern = os.path.join(country_dir, output_pattern.format(code=target_code))
            if glob.glob(search_pattern):
                print(f"  ⏭️ [SKIPPED] {script_name} (File already exists)")
                continue
            
            # 4. Run the script if not skipped
            print(f"  -> Running {script_name} with code '{target_code}'...")
            try:
                subprocess.run([engine, script_name, target_code, country_dir], check=True, text=True)
                time.sleep(2)  # Let Windows clear memory locks
                
            except subprocess.CalledProcessError as e:
                print(f"  ❌ [ERROR] {script_name} failed. Exit code {e.returncode}.")
                time.sleep(2)

    print("\n✅ All countries processed! Check the 'EU_Ukraine_Briefs' directory.")

if __name__ == "__main__":
    run_pipeline()