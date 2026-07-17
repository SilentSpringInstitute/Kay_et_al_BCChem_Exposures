# AUTHOR: Jennifer Kay
# PURPOSE: compile production volumes, industrial releases, air emissions, predicted intake levels,
#          and regulatory listings for chemicals identified as BC-relevant by Dr. Julia Rager's laboratory
#          in Koval et al 2022 PMC9742149 and Koval et al 2025 PMC12574692
# last update: 2026-07-17
# written in version: 4.5.1

library(tidyverse)
library(openxlsx)
library(stringr)
library(ctxR)

# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")

options(stringsAsFactors = FALSE)
options(scipen=999)

## glossary matching CASRNs to DTXSIDs and chem names
# downloaded version 2021r1 on Jan 19, 2022 from CompTox Dashboard 
# https://epa.figshare.com/articles/dataset/Chemistry_Dashboard_Data_DSSTox_Identifiers_Mapped_to_CAS_Numbers_and_Names/5588566
chemids <- read.csv("DSSTox_Identifiers_and_CASRN_2021r1.csv") %>%
  rename(CASRN = casrn, DTXSID = dtxsid, preferred_name = preferredName) %>% 
  select(CASRN, DTXSID, preferred_name)%>% 
  mutate(preferred_name = ifelse(CASRN == "120-80-9", "1,2-Benzenediol", preferred_name))

## List of BC-Chems published in Kay et al EHP 2024 DOI: 10.1289/EHP13233, Supp table 1 
#if not already downloaded, access from https://pmc.ncbi.nlm.nih.gov/articles/PMC10777819/
#Save combined supplemental table file ("CombinedSuppTables_rev2.xlsx") in working directory 
BCrelList <- read.xlsx("CombinedSuppTables_rev2.xlsx", sheet = 4, startRow = 2)

BCrelchems <- select(BCrelList, CASRN:preferred_name)

##List of top 50 prioritized chemicals with structural similarity and co-occurrence with rodent mammary carcinogens 
#   published in Koval et al 2022, JESEE, PMCID: PMC9742149
#   Save Table 2 as Koval2022_BCcoexposures.xlsx
Koval2022 <- read.xlsx("Koval2022_BCcoexposures.xlsx") %>% 
  rename("DTXSID" = 1) %>% 
  inner_join(chemids, by = "DTXSID") %>%
  filter(!is.na(DTXSID) & !str_detect(DTXSID, "Cluster")) %>% 
  mutate(Koval2022 = "Correlated with BC-Chems") %>% 
  select(CASRN, DTXSID, preferred_name, Koval2022) %>% unique()

##List of under-studied chemicals with physicochemical and transcriptomic similarity to BC-Chems 
#   published in Koval et al 2025 EMM PMCID: PMC12574692
#   Save Table 1 as Koval2025_predictedBCs.xlsx
Koval2025 <- read.xlsx("Koval2025_predictedBCs.xlsx") %>% 
  inner_join(chemids, by = "DTXSID") %>%
  filter(Prediction == "BC") %>% 
  mutate(Koval2025 = "Predicted BC-Chem") %>% 
  select(CASRN, DTXSID, preferred_name, Koval2025) %>% unique()

#combine Koval 2022 and 2025 lists
Rager_BCrelated_UCs <- full_join(Koval2022, Koval2025) %>% 
  left_join(BCrelList) %>%  
  select(CASRN, DTXSID, preferred_name, Koval2022, Koval2025, MammaryTumorEvidence, EDC, Genotoxicity) %>% 
  mutate(MammaryTumorEvidence = ifelse(MammaryTumorEvidence == "-", "No bioassay found", MammaryTumorEvidence),
         EDC = ifelse(EDC == "-", "Not tested in steroidogenesis or ER activity screens", EDC),
         Genotoxicity = ifelse(Genotoxicity == "-", "Not in genotoxicity databases queried", Genotoxicity)) %>% 
  rename("Kay2024_MammaryTumorEvidence" = "MammaryTumorEvidence", "Kay2024_EDC" = "EDC", "Kay2024_Genotoxicity" = "Genotoxicity") 


Koval22_KayBCChems <- Rager_BCrelated_UCs %>% 
  filter(!is.na(Koval2022) & !is.na(Kay2024_MammaryTumorEvidence))
#there are 6 BC-Chems in Kay et al 2024 list included in the Koval et al 2022 list of chemicals correlated with mammary carcinogens

Koval25_KayBCChems <- Rager_BCrelated_UCs %>% 
  filter(!is.na(Koval2025) & !is.na(Kay2024_MammaryTumorEvidence))
#there are 20 BC-Chems in Kay et al 2024 list included in the Koval et al 2025 list of 
#   predicted BC-relevant chems based on structural and transcriptional similarity

#Two chemicals are on the Koval 2022 and Koval 2025 lists, but neither are Kay 2024 BC-Chems


#### TSCA Production Volume w/ CDR ####
# Chemical Data Reporting under TSCA, 2020 reporting cycle
# Downloaded Feb 9 2023 from https://www.epa.gov/chemical-data-reporting/access-cdr-data
# Used Nationally aggregated production volume (in lbs) data from 2019
CDR_prodvol <- read.xlsx("2020 CDR Nationally Aggregated Production Volumes.xlsx") %>% 
  filter(`CHEMICAL.ID.TYPE` == "CASRN") %>% 
  rename(CASRN = `CHEMICAL.ID`, chemname = `CHEMICAL.NAME`, TSCA_ProdVolume2019_lbs = `2019.NATIONALLY.AGGREGATED.PV`) 


#### TRI industrial releases ####
# Toxics Release Inventory chemical releases for reporting year 2024, from
#    https://www.epa.gov/enviro/tri-customized-search (data downloaded Oct 20, 2025)
# units all in pounds
# code pulled directly from 2_BCChem_prodvols_releases.R
TRI_releases <- read.csv("TRI_formR_releases_RY2024_extracted20250917.CSV") %>%
  rename(CASRN = TRI_CHEM_ID,
         TRI_OnsiteAirRelease2024_lbs = AIR_TOTAL_RELEASE,
         TRI_OnsiteLandRelease2024_lbs = LAND_TOTAL_RELEASE,
         TRI_OnsiteWaterRelease2024_lbs = WATER_TOTAL_RELEASE,
         TRI_OnsiteTotalRelease2024_lbs = TOTAL_ON_SITE_RELEASE,
         TRI_OffsiteTotalRelease2024_lbs = TOTAL_OFF_SITE_RELEASE,
         TRI_TotalRelease2024_lbs = TOTAL_ON_OFF_SITE_RELEASE) %>%
  filter(!str_detect(CASRN, "N|M")) %>%
  # put CASRNs into CASRN form (#-#-#)
  mutate(CASRN = paste(str_sub(CASRN, 1, 7), "-", str_sub(CASRN, 8,9),
                       "-", str_sub(CASRN, 10, 10), sep = "")) %>%
  mutate(CASRN= sub('^0+(?=[1-9])', '', CASRN, perl=TRUE)) %>%
  mutate_if(is.numeric, round)  #round to nearest pound

#aggregate across duplicate chemicals
TRI_releases_2 <- aggregate(cbind(TRI_OnsiteAirRelease2024_lbs, TRI_OnsiteLandRelease2024_lbs,
                                  TRI_OnsiteWaterRelease2024_lbs, TRI_OnsiteTotalRelease2024_lbs,
                                  TRI_OffsiteTotalRelease2024_lbs, TRI_TotalRelease2024_lbs) ~ CASRN, TRI_releases, sum)

#### National Emissions Inventory (NEI) 2020 ####
# data downloaded on 10/2/23 from
#     https://www.epa.gov/air-emissions-inventories/2020-nei-supporting-data-and-summaries
# dataframe created in script 2_BCChem_prodvols_releases.R
NEI_total <- read.csv("outputs/NEI_total_emissions.csv")


#### ExpoCast SEEM predicted median intake ####
#exposure estimates accessed from CompTox Chemicals Dashboard via EPA's ctxR package 
#requires unique API key, can obtain by emailing ccte_api@epa.gov
register_ctx_api_key(key = 'yourpersonalAPIkey')

seem_Rager <- get_demographic_exposure_prediction_batch(Rager_BCrelated_UCs$DTXSID, verbose = TRUE)

#data processing to find the 8 relevant measurements per chemical
seem_data_Rager <- do.call(rbind, seem_Rager) %>%
  select(demographic, predictor, dtxsid, u95, median) %>%
  filter(demographic %in% c("Repro. Age Females","Males","Females") | predictor == "SEEM3 Consensus") %>%
  mutate(demographic = str_replace_all(demographic, " ", ""),
         predictor = str_replace_all(predictor, " ", "")) %>%
  pivot_wider(names_from = c(demographic, predictor), values_from = c(u95, median)) %>%
  left_join(Rager_BCrelated_UCs, join_by(dtxsid == DTXSID)) %>%
  rename(DTXSID = dtxsid, 
         SEEM3_GenPop_u95_intake_mg.kg.d = u95_Total_SEEM3Consensus,
         SEEM2_Female_u95_intake_mg.kg.d = u95_Females_SEEM2Heuristic, 
         SEEM2_ReproAgeFemale_u95_intake_mg.kg.d = u95_Repro.AgeFemales_SEEM2Heuristic,
         SEEM2_Male_u95_intake_mg.kg.d = u95_Males_SEEM2Heuristic,
         SEEM3_GenPop_median_intake_mg.kg.d = median_Total_SEEM3Consensus,
         SEEM2_Female_median_intake_mg.kg.d = median_Females_SEEM2Heuristic, 
         SEEM2_ReproAgeFemale_median_intake_mg.kg.d = median_Repro.AgeFemales_SEEM2Heuristic,
         SEEM2_Male_median_intake_mg.kg.d = median_Males_SEEM2Heuristic) %>% 
  select(SEEM3_GenPop_u95_intake_mg.kg.d:CASRN) 

write_csv(seem_data_Rager, "outputs/SEEM_Data_Rager_BCrelated_UCs.csv")


#Listings on the TSCA Inventory, TRI inventory, list of HAPs, SDWA NPDWR, and Prop65 compiled in script 6_BCChem_regulations.R
regs<-read.csv("outputs/regulations.csv")


#### Production volumes, industrial releases, air emissions, predicted intakes, and regulatory listings for Rager group chemicals ####
Rager_BCrelatedUCs_pv_releases_intakes_regs <- list(Rager_BCrelated_UCs, CDR_prodvol, TRI_releases_2, NEI_total, seem_data_Rager, regs) %>% 
  reduce(left_join, by = "CASRN") %>% 
  select(CASRN:Kay2024_Genotoxicity, TSCA_status2025, TSCA_ProdVolume2019_lbs, 
         TRI_status2024, TRI_OnsiteAirRelease2024_lbs:TRI_TotalRelease2024_lbs,
         CleanAirAct, NEI_PointEmissions2020_lbs:NEI_TotalEmissions2020_lbs, 
         SEEM3_GenPop_median_intake_mg.kg.d, SEEM3_GenPop_u95_intake_mg.kg.d, 
         SEEM2_Female_median_intake_mg.kg.d, SEEM2_ReproAgeFemale_median_intake_mg.kg.d, 
         SEEM2_Male_median_intake_mg.kg.d, SDWA_MCLG_mg.L:Prop65)

write.xlsx(Rager_BCrelatedUCs_pv_releases_intakes_regs, "outputs/Table_S12_Ragerlab_BCrelatedUCs_pv_release_intake_reg.xlsx", na = "")


