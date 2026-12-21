# NRSA Data formatter
# Dec 2026
# Sabine Berzins
# Working on water chemistry and phab benchmarks. Want to include NRSA data in the models. This script takes the files downloaded from the NARS download tool and re-formats them to match the AWQMS table format.

# NARS Data download tool (https://teams.public.onecdn.static.microsoft/evergreen-assets/safelinks/2/atp-safelinks.html) 

library(tidyverse)
library(readxl)
library(writexl)
library(lubridate)
library(readr)

setwd("X:/Projects/EPA_Probabilistic/NARS/NRSA_Rivers and Streams/Data/Downloaded from NARS data download tool 12-2026")

# Join site info and water chem results.
NRSA0809_SiteInfo <- read_excel("NRSA0809_Site Information.xlsx")
NRSA0809_WaterChem <- read_excel("NRSA0809_Water Chemistry.xlsx")
NRSA0809_FieldChem <- read_excel("NRSA0809_Field Chemistry.xlsx")
NRSA0809_PHAB <- read_excel("NRSA0809_Physical Habitat Metrics (Large).xlsx")

NRSA1314_SiteInfo <- read_excel("NRSA1314_Site Information.xlsx")
NRSA1314_WaterChem <- read_excel("NRSA1314_Water Chemistry.xlsx") 
NRSA1314_FieldChem <- read_excel("NRSA1314_Field Chemistry.xlsx")
NRSA1314_PHAB <- read_excel("NRSA1314_Physical Habitat Metrics.xlsx") 

NRSA1819_SiteInfo <- read_excel("NRSA1819_Site Information.xlsx")
NRSA1819_WaterChem <- read_excel("NRSA1819_Water Chemistry_Chlorophyll a.xlsx")
NRSA1819_FieldChem <- read_excel("NRSA1819_Field Chemistry Measures.xlsx") %>%  
  filter(SAMPLE_TYPE == "FIELDMEAS")
NRSA1819_PHAB <- read_excel("NRSA1819_Physical Habitat Metrics.xlsx")

NRSA2324_SiteInfo <- read_excel("NRSA2324_Site Information.xlsx")
NRSA2324_WaterChem <- read_excel("NRSA2324_Water Chemistry.xlsx")
NRSA2324_PHAB <- read_excel("NRSA2324_Physical Habitat Metrics.xlsx")
# No Field Chem available for download in 2324. (yet?)

# P-Hab (Join site info and phab, and condense site info to desired columns only)
    # These are the metrics that Shannon wanted to know about:
        # "LRBS_BW5" (RBS = fining or armoring)
        # "PCT_FN" 
        # "PCT_SAFN"  (fines, sand+fines)
        # "V1TM100" = LWD <----- Not included here since this doesn't come with NRSA data.
        # "XCDENBK" = shade (densi)
        # "XFC_ALL"    = fish cover                        
        # "XPCMG"   = vegetative cover                            
        # "XWD_RAT" = width: depth ratio

NRSA0809_P <- inner_join(NRSA0809_SiteInfo, NRSA0809_PHAB, by = join_by(UID), suffix = c("", ".y")) %>%
  select(-ends_with(".y")) %>% 
  select(UID:PROTOCOL, LRBS_BW5, PCT_FN, PCT_SAFN, XCDENBK, XFC_ALL, XPCMG, XWD_RAT) %>% 
  # select(-c(AGGR_ECO3_2015:ECO10,US_L4CODE_2015:EPA_REG,HUC8,MISS_SUB:RT_NRSA_PHAB,URBAN,XLAT_DD:FW_ECO9)) %>% 
  # mutate(US_L3CODE_2015 = as.character(US_L3CODE_2015)) %>% 
  # mutate(STRAHLERORDER = as.numeric(str_sub(STRAHLERORDER,1,1))) %>% 
  # mutate(DATE_COL = ymd(DATE_COL), .keep = "unused")

#Missing a UID in the Site Info table: 1003217	IDR9-0903 visit 2. Dropping it here with this join.
NRSA1314_P <- inner_join(NRSA1314_SiteInfo, NRSA1314_PHAB, by = join_by(UID), suffix = c("", ".y")) %>%
  select(-ends_with(".y")) %>% 
  select(UID:PROTOCOL, LRBS_BW5, PCT_FN, PCT_SAFN, XCDENBK, XFC_ALL, XPCMG, XWD_RAT) %>% 
  select(-c(SITESAMP,AG_ECO3:AG_ECO9_NM,BORD_RIV:CNTYNAME,DESC_CODE:GNIS_ID,HUC2:HUC8_NM,MAJ_BAS_NM:NA_L3CODE,
            NARS_NAME:NRS13_SF,NRS13_TNT:NRS13_WGTD,OWN_CODE:PSTL_CODE,SORT13_ID:STRAH_CAT,WGT_EXT_SP,XCOORD  ,YCOORD,STUDY:US_L4NAME,NRSA_USE)) %>% 
  mutate(REACHCODE = as.character(REACHCODE)) %>% 
  mutate(DATE_COL = mdy(DATE_COL), .keep = "unused")

NRSA1819_P <- inner_join(NRSA1819_SiteInfo, NRSA1819_PHAB, by = join_by(UID), suffix = c("", ".y")) %>%
  select(-ends_with(".y")) %>% 
  select(UID:PROTOCOL, LRBS_BW5, PCT_FN, PCT_SAFN, XCDENBK, XFC_ALL, XPCMG, XWD_RAT) %>% 
  select(-c(RCHDOWN:RCHUP, DSGN_CYCLE:CNTYNAME,DES_FTYPE:GNIS_ID,HUC2:HUC8_NM,MAJ_BAS_NM:PSTL_CODE,SF_ST_ID,
            SOURCE,STATECTY:STRAH_CAT, STATE_SF,STRATUM:US_L3CODE,US_L4CODE:WGT_TP_CORE)) %>% 
  mutate(VISIT_NO = as.integer(VISIT_NO)) %>% 
  mutate(DATE_COL = mdy(DATE_COL), .keep = "unused")

NRSA2324_P <- inner_join(NRSA2324_SiteInfo, NRSA2324_PHAB, by = join_by(UID), suffix = c("", ".y")) %>%
  select(-ends_with(".y")) %>% 
  select(SITE_ID:YEAR, LRBS_BW5, PCT_FN, PCT_SAFN, XCDENBK, XFC_ALL, XPCMG, XWD_RAT) %>% 
  select(-c(DSGN_CYCLE,STUDY:CNTYNAME,ELEVATION:HUC8_NM,LENGTH_KM,MAJ_BAS_NM:PROB_CAT,STATE_NM:STRAH_CAT,STRATUM:US_L3CODE,US_L4CODE:GNIS_ID,NARS_NAME,IND_DOMAIN)) %>% 
  mutate(REACHCODE = as.character(REACHCODE)) %>% 
  mutate(DATE_COL = mdy(DATE_COL), .keep = "unused")

# Desired cols in desired order
PHAB_columns <- c("UNIQUE_ID","UID","SITE_ID","GNIS_NAME","LOC_NAME","STATE","STATE_NM","PSTL_CODE","NRS13_STRA", "YEAR","DATE_COL","VISIT_NO","LAT_DD83","LON_DD83","US_L3CODE_2015","NA_L3NAME","US_L3NAME","PROTOCOL","BOAT_WADE","VALXSITE","RT_NRSA","RT_NRSA_CAT","STRAHLERORDER","SO","STRAH_ORD","REACHCODE","COMID","SITETYPE","SITE_CLASS","LRBS_BW5","PCT_FN","PCT_SAFN","XCDENBK","XFC_ALL","XPCMG","XWD_RAT")
# Note - NRSA did not assign a reference status across all cycles. (2008 = RT_NRSA, 2013 = RT_NRSA) And in the 2013 data, I don't understand what they mean (choices are R, ln, lm, or ? )

PHAB_joined <- bind_rows(NRSA0809_P,NRSA1314_P,NRSA1819_P,NRSA2324_P) %>% 
  relocate(all_of(PHAB_columns)) %>% # Order columns
  select(-PUBLICATION_DATE) %>% 
  mutate(DAY = yday(DATE_COL)) %>% 
  relocate(DAY, .after = DATE_COL) %>% 
  mutate(NAME = coalesce(GNIS_NAME, LOC_NAME), .keep = "unused") %>% 
  relocate(NAME, .after = SITE_ID) %>% 
  mutate(STATE = coalesce(STATE, STATE_NM, NRS13_STRA,PSTL_CODE), .keep = "unused") %>% 
  relocate(STATE, .after = NAME) %>% 
  mutate(L3Eco = coalesce(US_L3CODE_2015,US_L3NAME, NA_L3NAME), .keep = "unused") %>% 
  relocate(L3Eco, .after = LON_DD83) %>% 
  mutate(L3Eco = case_when(
    L3Eco == "3" ~ "Willamette Valley",
    L3Eco == "9" ~ "Eastern Cascades Slopes and Foothills",
    L3Eco == "11" ~ "Blue Mountains",
    L3Eco == "78" ~ "Klamath Mountains",
    L3Eco == "1" ~ "Coast Range",
    L3Eco == "4" ~ "Cascades",
    L3Eco == "80" ~ "Northern Basin and Range",
    L3Eco == "10" ~ "Columbia Plateau",
    L3Eco == "12" ~ "Snake River Plain",
    .default = L3Eco)) %>% # Only affects OR ecoregions in 0809; others will be filtered out later.
  relocate(L3Eco, .after = LON_DD83) %>% 
  mutate(BOAT_WADE = coalesce(PROTOCOL, BOAT_WADE, VALXSITE), .keep = "unused") %>%
  relocate(BOAT_WADE, .after = L3Eco) %>% 
  mutate(TYPE = coalesce(SITETYPE,SITE_CLASS), .keep = "unused") %>% 
  relocate(TYPE, .after = BOAT_WADE) %>% 
  mutate(REF_STATUS = coalesce(RT_NRSA,RT_NRSA_CAT), .keep = "unused") %>% 
  relocate(REF_STATUS, .after = TYPE) %>% 
  mutate(STRAHLER_ORDER = coalesce(STRAHLERORDER,SO,STRAH_ORD), .keep = "unused") %>% 
  relocate(STRAHLER_ORDER, .after = REF_STATUS)

# Water (Join water chemistry, field chemistry without Site ID info (will join it with PHAB table above later))

# MDLs not provided for 0809.
# Alerts: R = value below reporting limit; S = exceeded 2-day shiping limit; H = exceeded hold time
NRSA0809_W <- left_join(NRSA0809_WaterChem %>% 
   select(c(UID,COND,NTL,NTL_ALERT,PHLAB,PHLAB_ALERT,PTL,PTL_ALERT,SO4,SO4_ALERT,TSS,TSS_ALERT,TURB,TURB_ALERT)),
   NRSA0809_FieldChem %>% 
     select(c(UID, CONDUCTIVITY:TEMPERATURE)) %>% 
     mutate(across(CONDUCTIVITY, parse_number)) %>% 
     mutate(across(DO, parse_number)) %>% 
     mutate(across(pH, parse_number)) %>% 
     mutate(across(TEMPERATURE, parse_number)) %>% 
     summarise(
        COND_FIELD = round(mean(CONDUCTIVITY, na.rm=TRUE),1),
        DO_FIELD = mean(DO, na.rm=TRUE),
        pH_FIELD = mean(pH, na.rm=TRUE),
        TEMP_FIELD = mean(TEMPERATURE, na.rm=TRUE),
        .by = c(UID))  %>%
      mutate(across(where(is.numeric), ~ na_if(., NaN))), 
     by = join_by(UID))

# 1314 units
# Chloride mg/L.
# COND uS/cm at 25 deg C.
# NTL mg/L
# PTL ug/L.
# SO4 mg/L.
# TSS mg/L.
# TURB NTU.

NRSA1314_W <- left_join(NRSA1314_WaterChem %>% 
    select(c(UID,CHLORIDE_MDL,CHLORIDE_RESULT, CHLORIDE_QA_FLAG, COND_MDL,COND_RESULT,COND_QA_FLAG,NTL_MDL,
             NTL_RESULT,NTL_QA_FLAG,PTL_MDL,PTL_RESULT,PTL_QA_FLAG, SULFATE_MDL,SULFATE_RESULT,SULFATE_QA_FLAG,
             TSS_MDL,TSS_RESULT,TSS_QA_FLAG,TURB_MDL,TURB_RESULT,TURB_QA_FLAG
             )),
    NRSA1314_FieldChem %>% 
        select(c(UID, CONDUCTIVITY,DO,PH,TEMPERATURE)) %>% 
        mutate(across(CONDUCTIVITY, parse_number)) %>% 
        mutate(across(PH, parse_number)) %>% 
        mutate(across(TEMPERATURE, parse_number)) %>%
        mutate(COND_FIELD = round(CONDUCTIVITY,1), .keep = "unused") %>% 
         rename(DO_FIELD = DO, 
              pH_FIELD = PH, 
              TEMP_FIELD = TEMPERATURE), 
    by = join_by(UID)) %>% 
    mutate(PTL_RESULT = PTL_RESULT * 0.001) %>% # Convert PTL from ug/L to mg/L.
    mutate(PTL_MDL = PTL_MDL * 0.001) %>% 
  # Deal with MDLs.
    mutate(CHLORIDE_RESULT = case_when(CHLORIDE_RESULT <= CHLORIDE_MDL ~ CHLORIDE_MDL*0.5, 
                                      .default = CHLORIDE_RESULT)) %>% 
    mutate(COND_RESULT = case_when(COND_RESULT <= COND_MDL ~ COND_MDL*0.5, 
                                     .default = COND_RESULT)) %>% 
    mutate(NTL_RESULT = case_when(NTL_RESULT <= NTL_MDL ~ NTL_MDL*0.5, 
                                     .default = NTL_RESULT)) %>% 
    mutate(PTL_RESULT = case_when(PTL_RESULT <= PTL_MDL ~ PTL_MDL*0.5, 
                                     .default = PTL_RESULT)) %>% 

    mutate(SULFATE_RESULT = case_when(SULFATE_RESULT <= SULFATE_MDL ~ SULFATE_MDL*0.5, 
                                     .default = SULFATE_RESULT)) %>% 
    mutate(TSS_RESULT = case_when(TSS_RESULT <= 0.3 ~ 0.15, # Missing many MDLs; assigned all to 0.3.
                                     .default = TSS_RESULT)) %>% 
    mutate(TURB_RESULT = case_when(TURB_RESULT <= 0.3 ~ 0.15, # Missing many MDLs; assigned all to 0.3. 
                                     .default = TURB_RESULT)) %>% 
# Fix some missing data 
    mutate(NTL_RESULT = case_when(UID == "1002222" | UID == "081003121" ~  0.0208, 
                                                 .default = NTL_RESULT)) %>% 
# Remove QA columns
    select(!ends_with("_MDL")) %>% 
    select(!ends_with("_QA_FLAG")) %>% 
    mutate(COND_DIFF = (COND_FIELD - COND_RESULT)/(COND_FIELD+COND_RESULT)*100) # COND_FIELD seems unreliable?

# 1819
# Same units as 1314.
NRSA1819_W <- left_join(NRSA1819_WaterChem %>% 
    select(c(UID,CHLORIDE_MDL,CHLORIDE_RESULT, CHLORIDE_QA_FLAG, COND_MDL,COND_RESULT,COND_QA_FLAG,NTL_MDL,
        NTL_RESULT,NTL_QA_FLAG,PTL_MDL,PTL_RESULT,PTL_QA_FLAG, SULFATE_MDL,SULFATE_RESULT,SULFATE_QA_FLAG,
        TSS_MDL,TSS_RESULT,TSS_QA_FLAG,TURB_MDL,TURB_RESULT,TURB_QA_FLAG)),
    NRSA1819_FieldChem %>% 
        select(c(UID, CONDUCTIVITY,DO,PH,TEMPERATURE)) %>% 
        rename(COND_FIELD = CONDUCTIVITY,
               DO_FIELD = DO, 
               pH_FIELD = PH, 
               TEMP_FIELD = TEMPERATURE), 
    by = join_by(UID)) %>%
  filter(UID != "2012933") %>%  # No site info given for this site; drop it
  mutate(PTL_RESULT = PTL_RESULT * 0.001) %>% # Convert PTL from ug/L to mg/L.
  mutate(PTL_MDL = PTL_MDL * 0.001) %>% 
  mutate(across(TSS_RESULT, parse_number)) %>% 
  # TSS and TURB missing MDL values. I assigned them similarly to the 1314 results.
  mutate(TSS_RESULT = case_when(TSS_RESULT <= 0.3 ~ 0.15, # Missing many MDLs; assigned all to 0.3.
                                .default = TSS_RESULT)) %>% 
  mutate(TURB_RESULT = case_when(TURB_RESULT <= 0.3 ~ 0.15, # Missing many MDLs; assigned all to 0.3. 
                                 .default = TURB_RESULT)) %>% 
# Remove QA columns
  select(!ends_with("_MDL")) %>% 
  select(!ends_with("_QA_FLAG"))

# 2324
# No Field Chem yet for 2324.
NRSA2324_W <- NRSA2324_WaterChem %>% 
  select(c(UID,CHLORIDE_MDL,CHLORIDE_RESULT, CHLORIDE_QA_FLAG, COND_MDL,COND_RESULT,COND_QA_FLAG,NTL_MDL,
           NTL_RESULT,NTL_QA_FLAG,PTL_MDL,PTL_RESULT,PTL_QA_FLAG, SULFATE_MDL,SULFATE_RESULT,SULFATE_QA_FLAG,
           TSS_MDL,TSS_RESULT,TSS_QA_FLAG,TURB_MDL,TURB_RESULT,TURB_QA_FLAG)) %>% 
  mutate(PTL_RESULT = PTL_RESULT * 0.001) %>% # Convert PTL from ug/L to mg/L.
  mutate(PTL_MDL = PTL_MDL * 0.001) %>% 
  mutate(NTL_RESULT = case_when(NTL_RESULT <= NTL_MDL ~ NTL_MDL*0.5, 
         .default = NTL_RESULT)) %>% 
  mutate(TSS_RESULT = case_when(TSS_RESULT <= 0.3 ~ 0.15, # Missing many MDLs; assigned all to 0.3.
         .default = TSS_RESULT)) %>%
  mutate(TURB_RESULT = case_when(TURB_RESULT <= 0.3 ~ 0.15, # Missing many MDLs; assigned all to 0.3.
         .default = TURB_RESULT)) %>% 
  # Remove QA columns
  select(!ends_with("_MDL")) %>% 
  select(!ends_with("_QA_FLAG"))

water_joined <- bind_rows(NRSA0809_W,NRSA1314_W,NRSA1819_W,NRSA2324_W)

rm(list = c("NRSA0809_SiteInfo","NRSA0809_WaterChem","NRSA0809_PHAB","NRSA0809_FieldChem","NRSA1314_SiteInfo","NRSA1314_WaterChem","NRSA1314_PHAB","NRSA1314_FieldChem","NRSA1819_SiteInfo","NRSA1819_WaterChem","NRSA1819_PHAB","NRSA1819_FieldChem","NRSA2324_SiteInfo","NRSA2324_WaterChem","NRSA2324_PHAB"))
rm(list = c("NRSA0809_P","NRSA1314_P","NRSA1819_P","NRSA2324_P"))



