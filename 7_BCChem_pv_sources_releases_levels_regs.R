# AUTHOR: Jennifer Kay with Rashmi Shakti
# PURPOSE: Compile all data to publish in main supplemental tables: production volumes, 
#          chemical uses/exposure sources, industrial releases, air emissions, predicted intakes, and regulations
# last update: 2026-07-17
# written in version: 4.5.1


library(tidyverse)
library(openxlsx)
library(stringr)
library(stringi)
library(pdftools)

# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")

options(stringsAsFactors = FALSE)
options(scipen=0)


## List of BC-Chems published in Kay et al EHP 2024 DOI: 10.1289/EHP13233, Supp table 1 
#if not already downloaded, access from https://pmc.ncbi.nlm.nih.gov/articles/PMC10777819/
#Save combined supplemental table file ("CombinedSuppTables_rev2.xlsx") in working directory 
BCrelList <- read.xlsx("CombinedSuppTables_rev2.xlsx", sheet = 4, startRow = 2)

#### read in output files from previous scripts if not already loaded ####
#production volume (TSCA CDR) and environmental releases (script 2)
BCChem_prod_releases <- read.csv("outputs/BCChem_prodvol_releases.csv")

#CPDat, ExpoCast, EPA pesticides, FDA drugs, FDA food substances, water DBPs (script 4)
ExposureSources <- read.csv("outputs/ExposureSources.csv")

#SEEM predicted intake levels (script 5)
seem_data <- read.csv("outputs/SEEM_Data.csv")

#TSCA, TRI, Clean Air Act, SDWA, Prop 65 (script 6)
regs <- read.csv("outputs/regulations.csv")


#### Combine all major output files
BCrel_pv_source_release_intake_reg <- list(BCrelList, BCChem_prod_releases, ExposureSources, seem_data, regs) %>% 
  reduce(left_join) %>%
  filter(CASRN != "X") %>%
  mutate(`MC/EDC+` = case_when(MammaryTumorEvidence == "MC" & EDC == "EDC+" ~ "MC, EDC+",
                               MammaryTumorEvidence == "MC" ~ "MC",
                               EDC == "EDC+" ~ "EDC+",
                               .default = NA))%>% 
  select(CASRN:Genotoxicity,`MC/EDC+`, TSCA_status2025, TSCA_ProdVolume2019_lbs, Consumer:Pharma, 
         TRI_status2024, TRI_OnsiteAirRelease2024_lbs:TRI_TotalRelease2024_lbs,
         CleanAirAct, NEI_PointEmissions2020_lbs:NEI_TotalEmissions2020_lbs, has_NHANES_analyte,
         SEEM3_GenPop_median_intake_mg.kg.d, SEEM3_GenPop_u95_intake_mg.kg.d, 
         SEEM2_Female_median_intake_mg.kg.d, SEEM2_ReproAgeFemale_median_intake_mg.kg.d, 
         SEEM2_Male_median_intake_mg.kg.d, SDWA_MCLG_mg.L:Prop65) %>% 
  mutate(across(.cols = c(DTXSID:Genotoxicity, Consumer:Pharma), \(x) na_if(x, "-")),
         across(contains("SEEM"), \(x) signif(as.numeric(x), 3)),
         AUC.Agonist = as.numeric(AUC.Agonist),
         AUC.Antagonist = as.numeric(AUC.Antagonist)) %>% 
  unique() 

write.xlsx(BCrel_pv_source_release_intake_reg, "outputs/Table_S4_pv_source_release_level_reg.xlsx", na = "")


#### Other supp tables ####

#116 gentox EDC+ BC-Chems in consumer products, diet, or drinking water
common_EDC_GT <- BCrel_pv_source_release_intake_reg %>% 
  filter(Consumer != "-" | Diet != "-" | Drinking_Water != "-") %>%  
  filter(EDC == "EDC+" & Genotoxicity == "positive")

write.xlsx(common_EDC_GT, "outputs/Table_S6_common_EDC_GT.xlsx", na = "")

#129 consumer product BC-Chems w/ prod vol > 1 million lbs/yr
consumer_HPV <- BCrel_pv_source_release_intake_reg %>% 
  filter(!is.na(Consumer)) %>% 
  #create a way to ensure prod vols <1,000,000 don't get misread as 1 million 
  mutate(prodvolneeds = as.character(TSCA_ProdVolume2019_lbs),
         prodvoltoconvert = if_else(str_detect(prodvolneeds, "<1,000,000") & !str_detect(prodvolneeds, "<1,000,000,0"), "yes", "ok")) %>% 
  mutate(TSCA_ProdVolume2019_lbs_convert = ifelse(prodvoltoconvert == "yes", 999999, #convert these to be less than 1 million lbs
                                                  gsub("<|,|\\s", '', TSCA_ProdVolume2019_lbs)), #remove <, commas, and spaces
         TSCA_bins = cut(as.numeric(as.character(coalesce(str_split_i(TSCA_ProdVolume2019_lbs_convert, "–",2), TSCA_ProdVolume2019_lbs_convert))),
                         breaks=c(0, 25000, 1000000, 50000000, 100000000, 1000000000, 
                                  5000000000, 10000000000, 50000000000, 100000000000,
                                  110000000000), right = FALSE, include.lowest = TRUE)) %>% 
  #anything with "04" in bin means its in one of the bottom 2 bins (less than 1M lbs)
  filter(!str_detect(TSCA_bins, "04")) %>%  
  #remove extra columns for output
  select(-c(prodvolneeds:TSCA_bins))

write.xlsx(consumer_HPV, "outputs/Table_S7_consumer_HPV.xlsx", na = "")

#99 current-use pesticides that are MC or EDC+
pest_MC_EDC <- filter(BCrel_pv_source_release_intake_reg, str_detect(Pesticide, "EPA_Cu")) %>% 
  filter(!is.na(`MC/EDC+`))

write.xlsx(pest_MC_EDC, "outputs/Table_S8_currentpesticide_MC_EDC.xlsx", na = "")

#140 drinking water contaminants not covered by SDWA
water_not_SDWA <- BCrel_pv_source_release_intake_reg %>% 
  filter(is.na(SDWA_MCLG_mg.L) & !is.na(Drinking_Water)) 

write.xlsx(water_not_SDWA, "outputs/Table_S10_drinkingwater_not_SDWA.xlsx", na = "")


#53 MC/EDC+ with SEEM median intake predictions > 0.1 ug/kg/d or u95 predictions > 0.1 mg/kg/d
highintake_MCEDC <- BCrel_pv_source_release_intake_reg %>% 
  filter(!is.na(`MC/EDC+`)) %>% 
  filter(SEEM3_GenPop_median_intake_mg.kg.d >= 0.0001 | SEEM3_GenPop_u95_intake_mg.kg.d >= 0.1) 

write.xlsx(highintake_MCEDC, "outputs/Table_S11_highintake_MC_EDC.xlsx", na = "")
