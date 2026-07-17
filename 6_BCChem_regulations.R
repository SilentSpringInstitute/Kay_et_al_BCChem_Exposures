# AUTHOR: Jennifer Kay with Rashmi Shakti
# PURPOSE: Compile lists of chemicals included in the TSCA Inventory (non-confidential), 
#          Toxics Release Inventory, Clean Air Act list of Hazardous Air Pollutants, 
#          Safe Drinking Sater Act chemicals with National Primary Drinking Water Regulations, 
#          and California's Prop 65 list of carcinogens and reproductive/developmental toxicants
#          Note specific members of listed groups are filled out ONLY if they are BC-Chems 
#          (other chemical groups not expanded to list individuals)
# last update: 2026-07-17
# written in version: 4.5.1

library(tidyverse)
library(openxlsx)

# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")

options(stringsAsFactors = FALSE)
options(scipen = 999)

## glossary matching CASRNs to DTXSIDs and chem names
# downloaded version 2021r1 on Jan 19, 2022 from CompTox Dashboard 
# https://epa.figshare.com/articles/dataset/Chemistry_Dashboard_Data_DSSTox_Identifiers_Mapped_to_CAS_Numbers_and_Names/5588566
chemids <- read.csv("DSSTox_Identifiers_and_CASRN_2021r1.csv") %>%
  rename(CASRN = casrn, DTXSID = dtxsid, preferred_name = preferredName) %>% 
  select(CASRN, DTXSID, preferred_name)%>% 
  mutate(preferred_name = ifelse(CASRN == "120-80-9", "1,2-Benzenediol", preferred_name))

#### Toxic Substances Control Act Inventory ####
# Downloaded TSCA inventory on 9/29/25 (release date 7/20/25)
# https://www.epa.gov/tsca-inventory/how-access-tsca-inventory 

#this file is the non-confidential TSCA substance listings; confidential business information does not disclose chem identifiers 
TSCA <- read.csv("TSCAINV_072025.csv") %>% 
  mutate(TSCA_status2025 = case_when(ACTIVITY == "ACTIVE" ~ "Active", 
                                     ACTIVITY == "INACTIVE" ~ "Inactive", 
                                     TRUE ~ "-")) %>% 
  select(CASRN, ChemName, TSCA_status2025) 


#### Toxics Release Inventory ####
# Toxics Release Inventory "TRI Chemical List" for reporting year (RY) 2024 downloaded September 18, 2025, from
#    https://guideme.epa.gov/ords/guideme_ext/f?p=guideme:rfi-home:0 
TRI_orig <- read.xlsx("ry_2024_tri_chemical_list.xlsx") %>% 
  select(CASRN, Chemical.Name)
#TRI has some groups of chemicals that are not named individually, but are still subject to reporting 
  #the only one where BC-Chems fall into a category but are not individually listed are chlorophenols
  #those are 2-Chlorophenol, 4-chlorophenol, and 2,5-Dichlorophenol
  
TRI_chlorophenols <- data.frame(
  #CASRNs
  c("95-57-8", "106-48-9", "583-78-8"), 
  #chemnames
  c("2-Chlorophenol", "4-Chlorophenol", "2,5-Dichlorophenol"))

colnames(TRI_chlorophenols) <- c("CASRN", "Chemical.Name")

TRI <- full_join(TRI_orig, TRI_chlorophenols)  %>% 
  mutate(TRI_status2024 = "Active")



#### Clean Air Act ####
# Hazardous air pollutants regulated by the Clean Air Act (last revised Jan 5, 2022)
# List of names copied from https://www.epa.gov/haps/initial-list-hazardous-air-pollutants-modifications
#     on March 31, 2023, then CASRNs, DTXSIDs, and preferred names collected from CompTox Dashboard

HAPs_orig <- read.xlsx("CAA_HAPs.xlsx") %>% 
  filter(!str_detect(Modified, "removed")) %>% 
  select(CASRN, Chemical.Name)
#Dibenzofurans listed as a class but not specific chemicals
#but we have two on the BC-Chem list: 2,3,4,7,8-Pentachlorodibenzofuran, 2-Methoxy-3-aminodibenzofuran

HAPs_dibenzofurans <- data.frame(
  #CASRNs
  c("57117-31-4", "5834-17-3"), 
  #chemnames
  c("2,3,4,7,8-Pentachlorodibenzofuran", "2-Methoxy-3-aminodibenzofuran"))

colnames(HAPs_dibenzofurans) <- c("CASRN", "Chemical.Name")

HAPs <- full_join(HAPs_orig, HAPs_dibenzofurans) %>% 
  mutate(CleanAirAct = "HAP") %>% 
  unique()

#### Safe Drinking Water Act ####
# National Priority Drinking Water Regulations list
# Copied list of organic contaminants on April 3, 2023 from 
#    https://www.epa.gov/ground-water-and-drinking-water/national-primary-drinking-water-regulations
#    then matched chemical names to CASRN, DTXSID and preferred_name in Comptox dashboard batch search
# MCLG and MCL units are mg/L
# Note that PAHs as a class supposed to be encompassed by BaP (as far as I know,
#    BaP is measured as a surrogate for all PAHs)
# PCBs also listed as a class

NPDWR_orgo <- read.csv("NPDWR_organics.csv") %>% 
  rename(SDWA_MCLG_mg.L = 2, SDWA_MCL_mg.L = 3, preferred_name = PREFERRED_NAME) %>% 
  select(CASRN, DTXSID, preferred_name, SDWA_MCLG_mg.L, SDWA_MCL_mg.L) %>% 
  mutate(SDWA_MCLG_mg.L = ifelse(SDWA_MCLG_mg.L == "zero", "0", SDWA_MCLG_mg.L)) %>% 
  mutate(SDWA_MCL_mg.L = case_when(preferred_name == "Acrylamide" ~ "Max 0.05% dosed at 1 mg/L", 
                                   preferred_name == "Epichlorohydrin" ~ "Max 0.01% dosed at 20 mg/L", 
                                   TRUE ~ SDWA_MCL_mg.L)) 

#NPDWR also regulates some groups of water disinfection byproducts
#   the groups don't have MCLGs (only MCL for all chemicals in the group), but some individual contaminants do. 
#   MCLs/MCLGs are from the EPA Stage 2 Disinfectants and Disinfection Byproducts Rules https://nepis.epa.gov/Exe/ZyPDF.cgi?Dockey=P100C8XW.txt
regDBPs <- data.frame(
  #chemicals: halogen ions, trihalomethanes, haloacetic acids
  c("Bromate", "Chlorite", 
    "Chloroform", "Bromodichloromethane", "Chlorodibromomethane", "Bromoform", 
    "Chloroacetic acid", "Dichloroacetic acid", "Trichloroacetic acid", "Bromoacetic acid", "Dibromoacetic acid"), 
  #MCLGs
  c("0", "0.8", 
    "0.07", "0", "0.06", "0",  
    "0.07", "0", "0.2", "none", "none"), 
  #MCLs
  c("0.010", "1.0", 
    "0.080 total trihalomethanes", "0.080 total trihalomethanes", "0.080 total trihalomethanes", "0.080 total trihalomethanes",
    "0.060 total haloacetic acids", "0.060 total haloacetic acids", "0.060 total haloacetic acids", "0.060 total haloacetic acids", "0.060 total haloacetic acids"))

colnames(regDBPs) <- c("preferred_name", "SDWA_MCLG_mg.L", "SDWA_MCL_mg.L")

regDBPs <- left_join(regDBPs, chemids, by = "preferred_name") %>% 
  select(CASRN, DTXSID, preferred_name:SDWA_MCL_mg.L)

SDWA <- full_join(NPDWR_orgo, regDBPs) 


#### Prop 65 ####
# California's Proposition 65 list of chemicals as of January 3, 2025 downloaded from
#    https://oehha.ca.gov/proposition-65/proposition-65-list on July 29, 2025
Prop65_orig <- read.xlsx("p65chemicalslist_20250103.xlsx", startRow = 11) %>% 
  # startRow = 11 Removes rows describing the database at the top of the sheet
  rename(CASRN = `CAS.No.`, ToxType = `Type.of.Toxicity`) 

Prop65 <- Prop65_orig %>% 
  filter(!str_detect(Chemical, "Delisted|removal")) %>% 
  # make CASRNs for chemicals without them listed, but where CASRNs are available
  # Note that not all chemicals with CASRNs have been fixed, only those in the BC-Chem list
  mutate(CASRN = case_when(
    str_detect(Chemical, "[Aa]lcoholic") ~ "64-17-5", # ethanol for alcoholic beverages
    str_detect(Chemical, "Dinitrotoluene mixture") ~ "NOCAS_24069",
    Chemical == "Hexachlorocyclohexane (technical grade)" ~ "608-73-1",
    Chemical == "Hexachlorocyclohexane (beta isomer)" ~ "319-85-7",
    Chemical == "Methylhydrazine sulfate" ~ "302-15-8",
    Chemical == "Mercury and mercury compounds" ~ "587-85-9", #diphenylmercury (II) is E2/P4-up
    str_detect(Chemical, "Retinol") ~ "68-26-8",
    TRUE ~ CASRN)) %>% 
  separate(col = CASRN, into = paste0("CASRN", 1:2), sep = ";|/") %>% 
  pivot_longer(cols = c(CASRN1, CASRN2), names_to = "cas", values_to = "CASRN", values_drop_na = TRUE) %>% 
  mutate(CASRN = str_trim(CASRN)) %>% 
  select(CASRN, ToxType) %>%  
  # CASRNs with -- are groups, the BC-relevant chems in these groups will get tacked on in a minute
  filter(!str_detect(CASRN, "--")) %>%   
  #indicate methylhydrazine sulfate (CASRN 302-15-8) as cancer since "methylhydrazine and its salts" is indicated for cancer
  mutate(P65_Cancer = ifelse(str_detect(ToxType, 'cancer') | CASRN == "302-15-8", 'Cancer', NA),
         
         P65_Repro = case_when(str_detect(ToxType, "female, male") ~ "Repro_F_M",
                               # Ethylene oxide and 4,4'-Sulfonyldiphenol have separate listings for M and F repro - combine to one
                               (CASRN == "75-21-8" | CASRN == "80-09-1") & ToxType == "female" ~ "Repro_F_M", 
                               str_detect(ToxType, "female") ~ "Repro_F",
                               str_detect(ToxType, "male") &  CASRN != "75-21-8" & CASRN != "80-09-1" ~ "Repro_M"), #eliminate double listing of repro_M for ethylene oxide), 
         P65_Dev = ifelse(str_detect(ToxType, "developmental"), "Dev", NA)) %>% 
  select(-ToxType) %>% 
  unique()


P65 <- pivot_longer(Prop65, cols = P65_Cancer:P65_Dev, values_to = "P65_listing") %>%
  filter(!is.na(P65_listing)) %>%
  select(-name) %>% 
  unique() %>% 
  pivot_wider(names_from = P65_listing, values_from = P65_listing) %>% 
  unite("Prop65", Cancer, Repro_F_M, Repro_M, Repro_F, Dev, sep = ", ", na.rm = TRUE) 


#Prop 65 lists some chemical groups that contain BC-Chems but aren't listed by name
# so I made an excel sheet for those chemicals to tack onto Prop 65 list
P65_groups <- read.xlsx("p65_groups.xlsx") %>% 
  select(CASRN, Prop65)

P65_total <- full_join(P65, P65_groups, by = "CASRN") %>% 
  unite("Prop65", Prop65.x, Prop65.y, sep = ", ", na.rm = TRUE) %>% 
  unique()

write_csv(P65_total, "outputs/P65list.csv")


#### Combine all Regulations ####
regs <- list(TSCA, TRI, HAPs, SDWA, P65_total) %>%
  reduce(full_join, by = "CASRN") %>%
  left_join(chemids, by = "CASRN") %>%
  select(CASRN, DTXSID.y, preferred_name.y, TSCA_status2025, TRI_status2024, 
         CleanAirAct, SDWA_MCLG_mg.L, SDWA_MCL_mg.L, Prop65) %>% 
  unique()

write_csv(regs, "outputs/regulations.csv")
