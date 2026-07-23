# AUTHOR: Jennifer Kay, Kristin Knox, and Rashmi Shakti
# PURPOSE: Analyze levels of BCChems in people from NHANES urine and blood biomonitoring 
#          (using NHANES analyte mapping and some initial code from Zachary Stanfield at US EPA)
#          and from EPA's ExpoCast intake predictions
# last update: 2026-07-17
# written in version: 4.5.1

# NHANES analyte mapping inputs saved in github repository

library(tidyverse)
library(openxlsx)
library(devtools)
# install_github("silentspringinstitute/RNHANES", force = TRUE) # Download the Git version of RNHANES (has updates not yet pushed to CRAN)
library(RNHANES)
library(ctxR) 

# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")


options(stringsAsFactors = FALSE)
options(scipen = 999)


#### Read in files for mapping BC-Chems to NHANES analytes ####
#spreadsheets for urine and blood analyte mapping were provided by Zachary Stanfield (US EPA)
#urine NHANES codes also published in Stanfield et al., EHP 2024, DOI: 10.1289/EHP12188

#mapping of parent chemicals to urine analytes provided by Z. Stanfield
urinemap <- read.xlsx("NHANEScodes_urine.xlsx", sheet=3)%>%
  select(-Added) %>% 
  rename(CASRN = CAS, CASRN.1 = CAS.1) %>% 
  #metsulfuron-methyl was added twice: one used current CASRN 74223-64-6, other put deprecated 82197-07-7, delete deprecated entry
  filter(CASRN != "82197-07-7")

#Z. Stanfield's list of blood analytes
bloodmap1 <- read.xlsx("NHANEScodes_BloodSerum.xlsx") 

#additional BC-Chem blood analytes not included in Stanfield file 
#   (Chemicals identified and spreadsheet created by J. Kay, most recent cycles only)
bloodmap2 <- read.xlsx("BloodSerumPart2.xlsx")

bloodmap <- full_join(bloodmap1, bloodmap2)

## List of BC-Chems published in Kay et al EHP 2024 DOI: 10.1289/EHP13233, Supp table 1 
#if not already downloaded, access from https://pmc.ncbi.nlm.nih.gov/articles/PMC10777819/
#Save combined supplemental table file ("CombinedSuppTables_rev2.xlsx") in working directory 
BCChem <- read.xlsx("CombinedSuppTables_rev2.xlsx", sheet = 4, startRow = 2) %>%
  rename(BCChem_name = preferred_name) %>%
  select(CASRN, DTXSID, BCChem_name, MammaryTumorEvidence, EDC, Genotoxicity)


#### Identify BCChem urine analytes as parents or metabolites ####
# code adapted from Z. Stanfield at US EPA: it classifies every chemical in the  
# mapping as exclusively parent, exclusively metabolite, or chemical directly  
# measured in urine (could have both parents and metabolites)

# parentchem takes the parent chemicals and their IDs
parentchem <- urinemap %>%
  select(Name, CASRN, DTXSID) %>%
  mutate(type = "Parent") %>%
  distinct()

#chemanalyte takes the chemicals measured in urine
chemanalyte <- urinemap %>%
  select(Name.1, CASRN.1, DTXSID.1) %>%
  rename(Name=Name.1, CASRN=CASRN.1, DTXSID=DTXSID.1) %>%
  mutate(type2 = "Metabolite") %>%
  distinct()

#list of unique parents and measured chems
chemlist <- full_join(parentchem, chemanalyte, by = c("Name", "CASRN", "DTXSID")) %>%
  mutate(type = case_when(!is.na(type) & !is.na(type2) ~ "Directly measured",
                          !is.na(type) ~ type, 
                          !is.na(type2) ~ type2)) %>%
  select(-type2)
  
BCChem_NHANESurine_chems <- inner_join(BCChem, chemlist, by="CASRN")

# there are 11 chemicals with type = "Metabolite" but they themselves are on the BC-Chem list
BCChem_urine_metabolites <- BCChem_NHANESurine_chems %>%
  filter(type=="Metabolite") %>%
  rename(DTXSID=DTXSID.x, NHANES_analyte = Name) %>%
  mutate(DTXSID_analyte = DTXSID.y, CASRN_analyte = CASRN) %>%
  select(CASRN, DTXSID, BCChem_name, NHANES_analyte, CASRN_analyte, DTXSID_analyte, type, MammaryTumorEvidence, EDC, Genotoxicity,) #for these cases, DTXSID=DTSXID_metabolite

# there are 21 chemicals that have type = "Directly measured" - these could have both parents and metabolites - 
# Examples: atrazine is measured directly in NHANES in urine, but there is also an atrazine metabolite, Atrazine mercapturate,
# that is also included in urine; But ethyl paraben and genistein are only measured directly. So we check these.
directly_measured_cas <- BCChem_NHANESurine_chems %>%
  filter(type=="Directly measured") %>%
  select(CASRN)

# see if there are BC-Chems that are metabolites measured in NHANES, but the corresponding parents are not on the BC-Chem list
directly_measured_check <- urinemap %>%
  mutate(parent_flag = case_when(CASRN %in% directly_measured_cas$CASRN ~ 1, 
                                 TRUE ~ 0),
         metabolite_flag = case_when(CASRN.1 %in% directly_measured_cas$CASRN ~ 1,
                                     TRUE ~ 0)) %>%
  filter(parent_flag==1 | metabolite_flag==1) %>%
  left_join(BCChem, by="CASRN") %>% 
  select(-DTXSID.y) %>% 
  rename(DTXSID = DTXSID.x)
# If parent is not on the BC-Chem list but the metabolite is, BC-Chem name is N/A. 
#    True for NHANES analyte pentachlorophenol only.

directly_measured_chems <- directly_measured_check %>%
  filter(is.na(BCChem_name) == FALSE) %>% 
  #parent_flag==1 and metabolite_flag==1 - then Name is both the BC-Chem and the nhanes analyte
  #parent_flag==1 and metabolite_flag==0 - then Name is the BC-Chem and Name.1 is the nhanes
  #parent_flag==0 and metabolite_flag==1 - then Name.1 is the BC-Chem and Name.1 is the nhanes
  mutate(NHANES_analyte=case_when(parent_flag==1 & metabolite_flag==1 ~ Name,
                                  parent_flag==1 & metabolite_flag==0 ~ Name.1,
                                  parent_flag==0 & metabolite_flag==1 ~ Name.1),
         DTXSID_analyte=case_when(parent_flag==1 & metabolite_flag==1 ~ DTXSID,
                                  parent_flag==1 & metabolite_flag==0 ~ DTXSID.1,
                                  parent_flag==0 & metabolite_flag==1 ~ DTXSID.1),
         CASRN_analyte=case_when(parent_flag==1 & metabolite_flag==1 ~ CASRN,
                               parent_flag==1 & metabolite_flag==0 ~ CASRN.1,
                               parent_flag==0 & metabolite_flag==1 ~ CASRN.1)) %>%
  mutate(type="Directly measured") %>%
  select(CASRN, DTXSID, BCChem_name, NHANES_analyte, CASRN_analyte, DTXSID_analyte, type, MammaryTumorEvidence, EDC, Genotoxicity,)

#sort by BCChem_name to look at this; it's a small number of cases
# 1. Atrazine - directly measured, but also has metabolite Atrazine mercapturate
# 2. 7,4'-Dihydroxyisoflavone (aka Daidzein) - directly measured, 
#       but also 2 metabolites O-Desmethylangolensin and Equol
# 3. Pentachlorophenol - on BC-Chem list, directly measured, also 2 metabolites: 
#       2,4,6-Trichlorophenol and 2,4,5-Trichlorophenol in NHANES, and also a metabolite 
#       of hexachlorobenzene and lindane (not on BC-Chem list), and also beta-Hexachlorocyclohexane 
#       which is on the BC-Chem list

# there are 54 chemicals that have type="Parent" - for these, I need to match them back up with their
# NHANES metabolite(s); there might be more than one
parent_chemical_cas <- BCChem_NHANESurine_chems %>%
  filter(type=="Parent") %>%
  select(CASRN)

parent_chemicals <- urinemap %>%
  filter(CASRN %in% parent_chemical_cas$CASRN) %>% 
  # In this list, the parents are all BC-Chems, they themselves are not in NHANES, and
  #    they are matched to their metabolites in NHANES (in some cases, they have 
  #    more than 1 metabolite; also in some cases one metabolite is linked to multiple parents)
  rename(NHANES_analyte=Name.1,
         DTXSID_analyte=DTXSID.1,
         CASRN_analyte=CASRN.1) %>%
  mutate(type="Parent") %>%
  select(CASRN, DTXSID, Name, NHANES_analyte, CASRN_analyte, DTXSID_analyte, type) %>% 
  # merge in the preferred names from the BC-Chem list
  left_join(BCChem, by="CASRN") %>% #checked, none of the BC-Chem names are missing
  select(-DTXSID.y) %>% 
  rename(DTXSID = DTXSID.x) %>% 
  select(CASRN, DTXSID, BCChem_name, NHANES_analyte, CASRN_analyte, DTXSID_analyte, type, MammaryTumorEvidence, EDC, Genotoxicity,)

# Pull in parents, metabolites, and directly measured, so that we have one list with all NHANES analyte/BC-Chem links
full_chemlist <- rbind(BCChem_urine_metabolites, directly_measured_chems, parent_chemicals) %>%
  select(-type) %>%
  distinct() %>% 
  mutate(parent_is_BCChem = case_when(CASRN %in% BCChem$CASRN ~ 1, TRUE ~ 0),
         analyte_is_BCChem = case_when(CASRN_analyte %in% BCChem$CASRN ~ 1, TRUE ~ 0)) 


#### BC-Chems measured in NHANES urine ####
# Read in NHANES variable codes and data file names
urinecodes <- read.xlsx("NHANEScodes_urine.xlsx", sheet=1) %>%
  select(-Added.By, -Media, -MaxAge) %>% 
  #fix some incorrect CASRN#s KK identified (below)
  rename(CASRN = CAS) %>% 
  mutate(CASRN = case_when(Name == "Enterolactone" ~ "78473-71-9",
                         Name == "Triasulfuron" ~ "82097-50-5", 
                         TRUE ~ CASRN))%>% 
  mutate(NHANESfile = ifelse(NHANESfile == "l26PP_B", "L26PP_B", NHANESfile))  

# 4 that did not match:
#Enterolactone; 78473-71-9; DTXSID0048183 
#Triasulfuron; 82097-50-5; DTXSID0024345
#NNAL (4-(methylnitrosamino)-1-(3-pyridyl)-1-butanol); 76014-81-8; DTXSID8020880; not present in codes file
#Diphenyl phosphate; 838-85-7; DTXSID1048207; not present in codes file

# sheet 2 has the names of the relevant MEC weight variables 
urineweights <-read.xlsx("NHANEScodes_urine.xlsx", sheet=2) %>% 
  rename(NHANESfile = file, weights_column = wtvariable) %>% 
  mutate(NHANESfile = gsub(".XPT", "", NHANESfile),
         NHANESfile = ifelse(NHANESfile == "l26PP_B", "L26PP_B", NHANESfile)) %>% 
  select(NHANESfile, weights_column)

# merge BC-Chems with data file names
BCChem_urinefiles <- full_chemlist %>%
  rename(BCChem_CASRN = CASRN, CASRN=CASRN_analyte) %>% 
  select(BCChem_CASRN, BCChem_name, NHANES_analyte, CASRN:analyte_is_BCChem) %>%
  left_join(urinecodes, by="CASRN") %>% 
  left_join(urineweights, by = "NHANESfile") %>% 
  select(-Name) %>% 
  rename(CASRN_analyte = CASRN, cycle = recent_sample) %>% 
  #filter out NNAL and diphenyl phosphate since they're not in codes file
  filter(!is.na(NHANEScode)) 

#make a df for RNHANES input files to load. Need to find most recent data for each analyte
urine_inputs <- BCChem_urinefiles %>% 
  # make a variable for when data was collected so I can pick the most recent for each
  mutate(cycle = case_when(cycle == "99-00" ~ "1999-2000",
                                 cycle == "01-02" ~ "2001-2002", 
                                 cycle == "03-04" ~ "2003-2004",
                                 cycle == "05-06" ~ "2005-2006", 
                                 cycle == "07-08" ~ "2007-2008",
                                 cycle == "09-10" ~ "2009-2010", 
                                 cycle == "11-12" ~ "2011-2012",
                                 cycle == "13-14" ~ "2013-2014", 
                                 cycle == "15-16" ~ "2015-2016",
                                 cycle == "17-20" ~ "2017-2020"),
         NHANESfile = ifelse(NHANESfile =="l26PP_B", "L26PP_B", NHANESfile)) %>% 
  group_by(NHANES_analyte) %>% 
  filter(as.numeric(substr(cycle,1,4)) == max(as.numeric(substr(cycle,1,4)))) %>% 
  ungroup() %>%
  #comment column basically just takes the analyte code (URX___) and replaces X with D and adds LC (URD___LC) except for PHIP and Trp-P-2 in 13-14 cycle 
  mutate(comment_column = case_when(NHANEScode == "URXPHIP" ~ "URDPHPLC",
                                    NHANEScode == "URXTRP2" ~ "URDTP2LC",
                                    TRUE ~ paste0("URD", substring(NHANEScode, first = 4), "LC"))) %>% 
  #rename columns so they match what the nhanes_quantile function uses for inputs
  rename(column = NHANEScode, file_name = NHANESfile) %>% 
  select(file_name, cycle, column, comment_column, weights_column) %>% 
  unique()

#load files, calc urine median and 95th percentile levels, and urine detection frequencies
urine_data <- nhanes_load_data(urine_inputs$file_name, urine_inputs$cycle, demographics = TRUE)

urine_quant <- nhanes_quantile(urine_data, urine_inputs, quantiles = c(.5, .95)) %>%  
  pivot_wider(names_from = quantile, values_from = c(value, below_lod))

urine_freq <- nhanes_detection_frequency(urine_data, urine_inputs) 

#combine and format output
BCChem_NHANES_urine <- full_join(urine_quant, urine_freq, 
                               by = join_by(cycle, begin_year, end_year, file_name, column, weights_column, comment_column))  %>%
  rename(NHANESfile = file_name, NHANEScode = column, most_recent_cycle = cycle, 
         median = `value_50%`, percentile_95th = `value_95%`, detectionfrequency = value) %>% 
  mutate(detectionfrequency = round(detectionfrequency, digits = 5), media = "Urine",
         median = ifelse(`below_lod_50%` == TRUE, "belowLOD", median),
         percentile_95th = ifelse(`below_lod_95%` == TRUE, "belowLOD", percentile_95th)) %>%
  left_join(BCChem_urinefiles, by = c("NHANESfile", "NHANEScode")) %>% 
  select(BCChem_CASRN, BCChem_name, MammaryTumorEvidence:Genotoxicity, 
         NHANES_analyte, CASRN_analyte, analyte_is_BCChem, most_recent_cycle, 
         media, detectionfrequency, median, percentile_95th, units)

write_csv(BCChem_NHANES_urine, "outputs/BCChem_NHANES_urinedata.csv")


#### BC-Chems measured in NHANES blood/serum ####
#Mapping from Z. Stanfield from EPA indicates that blood only includes BC-Chem parents (no metabolites) 

#find the BC-Chems measured in blood and their most recent data cycle to format RNHANES inputs
BCChem_blood_files <- left_join(bloodmap, BCChem, by = "CASRN") %>% 
  filter(!is.na(BCChem_name)) %>%
  rename(cycle = cohort) %>% 
  group_by(BCChem_name) %>% 
  filter(as.numeric(substr(cycle,6,9)) == max(as.numeric(substr(cycle,6,9)))) %>% 
  ungroup() %>%
  rename(file_name = data_file_name, column = variable_name) %>% 
  #some VOC analytes are missing units - all are in ng/mL according to NHANES documentation
  mutate(Media = case_when(Media == "Blood" ~ "Whole blood", 
                           Media == "Serum" ~ "Blood serum", 
                           TRUE ~ Media))

blood_inputs <- BCChem_blood_files %>%
  #looked these codes up from NHANES documentation
  mutate(comment_column = case_when(file_name == "ALD_H" ~ "LBD7ALC",
                                 column == "LBXPFSA" ~ "LBDPFSAL",
                                 TRUE ~ paste0("LBD", substring(column, first = 4, last = 6), "LC")),
         weights_column = case_when(file_name == "ALD_H" ~ "WTALD2YR", 
                                    file_name %in% c("ETHOX_J", "AMDGYD_I", "PFC_G") ~ "WTSA2YR",
                                    file_name == "L28OCP_C" ~ "WTSB2YR",
                                    file_name == "L28DFP_C" ~ "WTSC2YR",
                                    file_name == "P_VOCWB" ~ "WTSVOCPR",
                                    file_name == "P_ETHOX" ~ "WTSAPRP",
                                    TRUE ~ "WTSVOC2Y")) %>%
  select(file_name, cycle, column, comment_column, weights_column)

#load blood data, comupute quantiles and detection frequencies
blood_data <- nhanes_load_data(blood_inputs$file_name, blood_inputs$cycle, demographics = TRUE)

blood_quant <- nhanes_quantile(blood_data, blood_inputs, quantiles = c(.5, .95)) %>%
  pivot_wider(names_from = quantile, values_from = c(value, below_lod))

blood_freq <- nhanes_detection_frequency(blood_data, blood_inputs)


#combine and format output
BCChem_NHANES_blood <- full_join(blood_quant, blood_freq, 
                               by = join_by(cycle, begin_year, end_year, file_name, 
                                            column, weights_column, comment_column)) %>% 
  rename(median = `value_50%`, percentile_95th = `value_95%`, detectionfrequency = value)  %>% 
  full_join(BCChem_blood_files, by = join_by(file_name, column, cycle)) %>% 
  mutate(median = ifelse(`below_lod_50%` == TRUE, "belowLOD", median), 
         #Note the df for dieldrin is >.87 but below_lod_50% == TRUE because the LOD is different for each individual sample.
         #  87% of samples had detections above their individual LODs, but NHANES censors quantile 
         #  measurements that fall below the highest LOD for the analyte in that cycle. 
         #  More than 50% of samples were below the highest dieldrin LOD in the 03-04 cycle, so the median is censored
         percentile_95th = ifelse(`below_lod_95%` == TRUE, "belowLOD", percentile_95th),
         detectionfrequency = round(detectionfrequency, digits = 5),
         BCChem_CASRN = CASRN,
         most_recent_cycle = cycle,
         media = Media) %>% 
  select(BCChem_CASRN, BCChem_name, MammaryTumorEvidence:Genotoxicity, most_recent_cycle, 
         media, detectionfrequency, median, percentile_95th, units)

write_csv(BCChem_NHANES_blood, "outputs/BCChem_NHANES_blood.csv")


#### combine urine and blood data ####
BCChem_NHANES_all <- full_join(BCChem_NHANES_urine, BCChem_NHANES_blood) %>% 
  mutate(NHANES_analyte = ifelse(is.na(NHANES_analyte), BCChem_name, NHANES_analyte),
         CASRN_analyte = ifelse(is.na(CASRN_analyte), BCChem_CASRN, CASRN_analyte),
         analyte_is_BCChem = ifelse(is.na(analyte_is_BCChem), "1", analyte_is_BCChem)) %>% 
  #convert all wt/vol units to ng/mL; ng/L and pg/mL both divide by 1000, ng/mL and ug/L don't need math
  #but first need to convert median and 95th %ile to numeric
  mutate(median2 = as.numeric(median),
         percentile_2 = as.numeric(percentile_95th)) %>% 
  mutate(median3 = ifelse(units %in% c("ng/L", "pg/mL"), median2/1000, median),
         percentile_95th3 = ifelse(units %in% c("ng/L", "pg/mL"), percentile_2/1000, percentile_95th),
         units = ifelse(units %in% c("ug/L", "ng/L", "ng/mL", "pg/mL"), "ng/mL", units)) %>% 
  #something weird with Trp-P-2 and 2-Amino-3-methyl-3H-imidazo[4,5-f]quinoline - median and 95th filling in with NA instead of belowLOD. Coalesce to fix
  mutate(median = coalesce(median3, median),
         percentile_95th = coalesce(percentile_95th3, percentile_95th)) %>% 
  select(-c(median2:percentile_95th3))

write_csv(BCChem_NHANES_all, "outputs/BCChem_NHANES_analysis.csv")

##create small df to tack onto SEEM data below that indicates if the BC-Chem has an NHANES analyte (will include in final tables)
hasNHANES <- select(BCChem_NHANES_all, BCChem_CASRN) %>% 
  mutate(has_NHANES_analyte = "yes") %>% 
  unique()

#### ExpoCast SEEM predicted median intake ####
#exposure estimates accessed from CompTox Chemicals Dashboard via EPA's ctxR package 
#requires unique API key, can obtain by emailing ccte_api@epa.gov
register_ctx_api_key(key = 'yourpersonalAPIkey')

seem <- get_demographic_exposure_prediction_batch(BCChem$DTXSID, verbose = TRUE)

#data processing to find the 8 relevant measurements per chemical
seem_data <- do.call(rbind, seem) %>%
  select(demographic, predictor, dtxsid, u95, median) %>%
  filter(demographic %in% c("Repro. Age Females","Males","Females") | predictor == "SEEM3 Consensus") %>%
  mutate(demographic = str_replace_all(demographic, " ", ""),
         predictor = str_replace_all(predictor, " ", "")) %>%
  pivot_wider(names_from = c(demographic, predictor), values_from = c(u95, median)) %>%
  left_join(BCChem, join_by(dtxsid == DTXSID)) %>%
  rename(SEEM3_GenPop_u95_intake_mg.kg.d = u95_Total_SEEM3Consensus,
         SEEM2_Female_u95_intake_mg.kg.d = u95_Females_SEEM2Heuristic, 
         SEEM2_ReproAgeFemale_u95_intake_mg.kg.d = u95_Repro.AgeFemales_SEEM2Heuristic,
         SEEM2_Male_u95_intake_mg.kg.d = u95_Males_SEEM2Heuristic,
         SEEM3_GenPop_median_intake_mg.kg.d = median_Total_SEEM3Consensus,
         SEEM2_Female_median_intake_mg.kg.d = median_Females_SEEM2Heuristic, 
         SEEM2_ReproAgeFemale_median_intake_mg.kg.d = median_Repro.AgeFemales_SEEM2Heuristic,
         SEEM2_Male_median_intake_mg.kg.d = median_Males_SEEM2Heuristic) %>% 
  select(SEEM3_GenPop_u95_intake_mg.kg.d:CASRN) %>% 
  left_join(hasNHANES, by = c('CASRN' = 'BCChem_CASRN'))

write_csv(seem_data, "outputs/SEEM_Data.csv")

#### Combine NHANES and intakes ####
BCChem_NHANES_and_intakes <- left_join(BCChem_NHANES_all, seem_data, by = c('BCChem_CASRN' = 'CASRN')) %>% 
  mutate(`MC/EDC+` = case_when(MammaryTumorEvidence == "MC" & EDC == "EDC+" ~ "MC, EDC+",
                               MammaryTumorEvidence == "MC" ~ "MC",
                               EDC == "EDC+" ~ "EDC+",
                               .default = NA)) %>% 
  select(BCChem_CASRN:Genotoxicity, `MC/EDC+`, NHANES_analyte:units, 
         SEEM3_GenPop_median_intake_mg.kg.d, SEEM3_GenPop_u95_intake_mg.kg.d, 
         SEEM2_Female_median_intake_mg.kg.d, SEEM2_Female_u95_intake_mg.kg.d,
         SEEM2_ReproAgeFemale_median_intake_mg.kg.d, SEEM2_ReproAgeFemale_u95_intake_mg.kg.d,
         SEEM2_Male_median_intake_mg.kg.d, SEEM2_Male_u95_intake_mg.kg.d) %>%
  mutate(across(.cols = c(MammaryTumorEvidence:Genotoxicity), \(x) na_if(x, "-")),
         across(contains("SEEM"), \(x) signif(as.numeric(x), 3))) %>%
  #arrange output by CAS number so MCs are first then all other BCChems
  mutate(order = ifelse(MammaryTumorEvidence == "MC", 1, 0)) %>% 
  arrange(BCChem_CASRN) %>% 
  arrange(desc(order)) %>% 
  select(-order) %>% 
  rename(`BC-Chem_CASRN` = BCChem_CASRN, `BC-Chem_name` = BCChem_name, `analyte_is_BC-Chem` = analyte_is_BCChem)

#this is supp table for NHANES BC-Chems and their predicted intakes
write.xlsx(BCChem_NHANES_and_intakes, "outputs/Table_S9_BCChem_NHANES_and_intakes.xlsx", na = "")

#NOTE this is a table for all NHANES and intake predictions, not appearing in paper but used for part of discussion
BCrel_NHANES_or_ExpoCast <- left_join(BCChem, select(BCChem_NHANES_all, -Genotoxicity,
                                                   -EDC, -MammaryTumorEvidence, -BCChem_name),
                                      by = c('CASRN' = 'BC-Chem_CASRN')) %>%
  left_join(seem_data) %>% 
  mutate(across(.cols = c(MammaryTumorEvidence:Genotoxicity), \(x) na_if(x, "-")),
         across(contains("SEEM"), \(x) signif(as.numeric(x), 3)))

write.xlsx(BCrel_NHANES_or_ExpoCast, "outputs/BCrel_NHANES_or_ExpoCast_fordiscussion.xlsx", na = "")
