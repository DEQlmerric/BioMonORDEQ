################################################################################
#script for preparing bugs x stressor table for CASTool development (Nov-Dec 2026)
################################################################################


################################################################################
#1 - LOAD PACKAGES
################################################################################
library(AWQMSdata)
library(tidyverse)


################################################################################
#2 - PULL AWQMS DATA
################################################################################
#pull data from AWQMS - MUST BE CONNECTED TO VPN
ind_all<-AWQMS_Bio_Indexes(OrganizationID = "OREGONDEQ") #DEQ data only

met_all<-AWQMS_Bio_Metrics(OrganizationID = "OREGONDEQ") #DEQ data only

stations <- unique(ind_all$MLocID) #FIND BETTER WAY TO DO THIS; CURRENTLY PULLS STATIONS THAT HAVE BUG INDEX DATA, NOT METRICS (SAME?)
chem <- AWQMS_Data(MLocID = stations, Char_Name = c()) #can add other filters here


################################################################################
#3 - FILTER & TRANSFORM
################################################################################
#bug indexes
  #filter based on Shannon's list
ind<-ind_all %>% 
  filter(Index_Name %in% c("O/E Ratio","MMI","MTI","BSTI","Inferred Temperature"))

  #remove E data 
ind<-ind |> 
  filter(DQL != "E" | is.na(DQL)) |> #drop E data from DQL column (keep A, B, NA)
  filter(!grepl("DQL=E", Qualifier)) #drop E data from Qualifier column (sometimes recorded there instead of DQL)


#bug metrics
met<-met_all %>%  
  filter(Metric_Name %in%  c("nt_airbreath","nt_BCG_att123","nt_BCG_att56","nt_EPT","nt_EPT_BCG_att123","nt_ffg_filt","nt_ffg_mah",
                             "nt_ffg_pih","nt_ffg_scrap","nt_habit_burrow","nt_habit_cling","nt_habitat_depo","nt_habitat_rheo",
                             "nt_NonIns","nt_NonIns_BCG_att456","nt_ti_stenocold","nt_ti_stenocold_cold","nt_ti_stenocold_cold_cool",
                             "nt_ti_stenowarm","nt_ti_warm","nt_ti_warm_stenowarm","nt_total","nt_tv_intol","nt_tv_toler","nt_volt_multi",
                             "nt_volt_semi","pi_airbreath","pi_BCG_att123","pi_BCG_att56","pi_dom03","pi_EPT","pi_ffg_filt","pi_ffg_mah",
                             "pi_ffg_pih","pi_ffg_scrap","pi_habit_burrow","pi_habit_cling","pi_habitat_depo","pi_habitat_rheo","pi_NonIns",
                             "pi_NonIns_BCG_att456","pi_Oligo","pi_ti_eury","pi_ti_stenocold","pi_ti_stenocold_cold","pi_ti_stenocold_cold_cool",
                             "pi_ti_stenowarm","pi_ti_warm","pi_ti_warm_stenowarm","pi_tv_intol","pi_tv_toler","pi_volt_multi","pi_volt_semi",
                             "pt_airbreath","pt_BCG_att123","pt_EPT","pt_ffg_filt","pt_ffg_mah","pt_ffg_pih","pt_ffg_scrap","pt_habit_burrow",
                             "pt_habit_cling","pt_habitat_depo","pt_habitat_rheo","pt_NonIns","pt_NonIns_BCG_att456","pt_ti_eury",
                             "pt_ti_stenocold","pt_ti_stenocold_cold","pt_ti_stenocold_cold_cool","pt_ti_stenowarm","pt_ti_warm","pt_ti_warm_stenowarm",
                             "pt_tv_intol","pt_tv_toler","pt_volt_multi","pt_volt_semi","x_HBI","x_Shan_10",
                             "XCDENMID","XPCMG","PCT_SAFN","PCT_FN","LRBS_BW5","XFC_ALL","W1_HALL",'V1TM100')) #no E data to drop

#WQ - Lab
wql<-chem %>% 
  filter(Char_Name %in% c("Chloride","Conductivity","Specific conductance","Dissolved oxygen (DO)","Dissolved oxygen saturation","pH",
                          "Total Nitrogen, mixed forms","Total Phosphorus, mixed forms","Total suspended solids", "Turbidity", "Turbidity Field", "Ammonia", "Sulfate",
                          "Temperature, water")) %>% #from Shannon's list
  filter(Result_Type == "Actual") |> #no calculated = no continuous data
  filter(Activity_Type == "Sample-Routine") |> #Sample-Routine = lab
  filter(DQL %in% c("A","B") | is.na(DQL)) |>  #keep only A, B, or NA DQLs
  filter(OrganizationID == "OREGONDEQ") #use only OREGON DEQ data

#WQ - Field
wqf<-chem %>% 
  filter(Char_Name %in% c("Chloride","Conductivity","Specific conductance","Dissolved oxygen (DO)","Dissolved oxygen saturation","pH",
                          "Total Nitrogen, mixed forms","Total Phosphorus, mixed forms","Total suspended solids", "Turbidity", "Turbidity Field", "Ammonia", "Sulfate",
                          "Temperature, water")) %>% #from Shannon's list
  filter(Result_Type == "Actual") |> #no calculated = no continuous data
  #filter(chem$SamplingMethod != "Continuous Summary") |> #no continuous data
  filter(Activity_Type == "Field Msr/Obs") |> #Field Msr/Obs = field
  filter(DQL %in% c("A","B") | is.na(DQL)) |>  #keep only A, B, or NA DQLs
  filter(OrganizationID == "OREGONDEQ") #use only OREGON DEQ data


#rename columns so they match across dataframes
ind<-ind %>% rename(Char_Name = Index_Name, act_id = Act_id)
met<-met %>% rename(Char_Name = Metric_Name)
wql<-wql %>% rename(Sample_Date = SampleStartDate)
wqf<-wqf %>% rename(Sample_Date = SampleStartDate)

#change Sample_Date from character to datetime to match index and metrics
wql$Sample_Date<-as.Date(wql$Sample_Date) #doesn't retain time and allows merge
wqf$Sample_Date<-as.Date(wqf$Sample_Date) #doesn't retain time and allows merge


#~~~~~~~~~~~~~SKIP FOR NOW~~~~~~~~~~~
#drop end of act_ids in indexes - OPTIONAL IF NOT USING ACT_ID
ind<-ind %>%
  mutate(act_id = str_remove(act_id, ":(MMI|BSTI|TS|MTI|OE2)"))

#Travis: create a new joinable activity ID that will keep only the portion of the activity ID up to the 4th set of : symbols
#good for joining indexes and metrics
ind<-ind |> 
  mutate(act_id_join = sub("^((?:[^:]:){3}[^:]):.", "\1", act_id))
met<-met |> 
  mutate(act_id_join = sub("^((?:[^:]:){3}[^:]):.", "\1", act_id))
#wql<-wql |> 
  #mutate(act_id_join = sub("^((?:[^:]:){3}[^:]):.", "\1", act_id))
#wqf<-wqf |> 
  #mutate(act_id_join = sub("^((?:[^:]:){3}[^:]):.", "\1", act_id))
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#remove QC data
ind<-ind %>% 
  filter(!grepl("QC", act_id)) |> #remove records when activity ID contains "QC"
  filter(!grepl("T:SR", act_id)) #and remove records related to transect-based surveys (riffle only)

met<-met %>% 
  filter(Act_Type == c("Sample-Routine", "Field Msr/Obs-Habitat Assessment")) |>  ########filter out QC Act_Types
  filter(!grepl("R:SR", act_id)) #and remove records with field replicates

#WQ QC data removed above


#~~~~~~~~~~~~~SKIP FOR NOW~~~~~~~~~~~
#create a new column for date-MLocID - NO LONGER NEEDED, JUST JOIN ON THE TWO COLUMNS
ind<-ind |> 
  mutate(mlocdate = paste(MLocID,"_",Sample_Date))
met<-met |> 
  mutate(mlocdate = paste(MLocID,"_",Sample_Date))
wql<-wql |> 
  mutate(mlocdate = paste(MLocID,"_",Sample_Date))
wqf<-wqf |> 
  mutate(mlocdate = paste(MLocID,"_",Sample_Date))
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


################################################################################
#4 - DUPLICATES 
################################################################################
#look for duplicate records that will prevent a successful pivot
inddups<-ind %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |>
  dplyr::filter(n > 1L) #0 dups
count(inddups)

metdups<-met %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |>
  dplyr::filter(n > 1L) #17 dups (phab visual estimates)
count(metdups)

wqldups<-wql %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |>
  dplyr::filter(n > 1L) #0 dups
count(wqldups)

wqfdups<-wqf %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |>
  dplyr::filter(n > 1L) #5 dups (pH - two methods)
count(wqfdups)

#ONLY IF NEEDED, remove them
#met<-met %>% 
#  filter(!duplicated(cbind(MLocID, Sample_Date, Char_Name)))

wql<-wql %>% 
  filter(!duplicated(cbind(MLocID, Sample_Date, Char_Name)))

wqf<-wqf %>% 
  filter(!duplicated(cbind(MLocID, Sample_Date, Char_Name)))

#opted the simple route and dropped one of the duplicate records
#alternate route (Travis): keep the one with lowest reporting limit - outside of that, take average - see line 202 for diff methods, then <see data aggreg code>


################################################################################
#5 - RECAST
################################################################################
#cast dataframes to put data of interest into columns
pivot_ind<-ind %>% pivot_wider(
  id_cols = c(MLocID, Sample_Date),
  names_from = Char_Name, values_from = Score)

pivot_met<-met %>% pivot_wider(
  id_cols = c(MLocID, Sample_Date),
  names_from = Char_Name, values_from = Score)

pivot_wql<-wql %>% pivot_wider(
  id_cols = c(MLocID, Sample_Date),
  names_from = Char_Name, values_from = Result_Numeric)

pivot_wqf<-wqf %>% pivot_wider(
  id_cols = c(MLocID, Sample_Date),
  names_from = Char_Name, values_from = Result_Numeric)

#look for pivot dups
inddups_pivot<-ind %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |> ####make MMI_riffle, MMI_transect, MMI_other columns - rename char_id based on Survey_Type
  dplyr::filter(n > 1L)
count(inddups_pivot)

metdups_pivot<-met %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |> 
  dplyr::filter(n > 1L)
count(metdups_pivot)

wqldups_pivot<-wql %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |>
  dplyr::filter(n > 1L)
count(wqldups_pivot)

wqfdups_pivot<-wqf %>% 
  dplyr::summarise(n = dplyr::n(), .by = c(MLocID, Sample_Date, Char_Name)) |>
  dplyr::filter(n > 1L)
count(wqldups_pivot)


################################################################################
#6 - MERGE & EXPORT
################################################################################
#merge bug index and metric data
bugs<-left_join(pivot_met, pivot_ind, by = c("MLocID","Sample_Date"))

#merge WQ field and lab data
water<-left_join(pivot_wql, pivot_wqf, by = c("MLocID","Sample_Date"))


final<-left_join(bugs, water, by = c("MLocID","Sample_Date"))

write.csv(x = final, file = "C:/Users/athomps/OneDrive - Oregon/E Files/Biomon/CASTool/SH Data Pull_late 2026/CASTool_Table.csv", row.names = FALSE)



#Travis: use average if multiple samples taken on same day at same site
#see row 360 in his code - use field data when have both field and lab data 



###########
###########
###########
###########
###########
###########
###########
###########
###########
###########
###########

