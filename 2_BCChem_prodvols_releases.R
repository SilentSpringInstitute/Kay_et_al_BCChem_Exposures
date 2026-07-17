# AUTHORS: Jennifer Kay and Rashmi Shakti
# PURPOSE: TSCA CDR production volumes, TRI industrial releases, NEI air emissions  
#          for breast cancer-relevant chemicals (BC-Chems) identified in Kay et al EHP 2024 DOI: 10.1289/EHP13233
# last update: 2026-07-10
# written in version: 4.5.1

library(tidyverse)
library(openxlsx)
library(stringr)


# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")

#### TSCA Production Volume w/ CDR ####
# Chemical Data Reporting under TSCA, 2020 reporting cycle released May 12, 2022
# Downloaded Feb 9 2023 from https://www.epa.gov/chemical-data-reporting/access-cdr-data
# Used Nationally aggregated production volume (in lbs) data from 2019
CDR_prodvol <- read.xlsx("2020 CDR Nationally Aggregated Production Volumes.xlsx") %>% 
  filter(`CHEMICAL.ID.TYPE` == "CASRN") %>% 
  rename(CASRN = `CHEMICAL.ID`, chemname = `CHEMICAL.NAME`, TSCA_ProdVolume2019_lbs = `2019.NATIONALLY.AGGREGATED.PV`) 


#### TRI industrial releases ####
# Toxics Release Inventory chemical releases for reporting year 2024, from
#    https://www.epa.gov/enviro/tri-customized-search (data released Sept 17 2025, downloaded Oct 20, 2025)
# units all in pounds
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
# data released 5/30/23, downloaded on 10/2/23 from 
#     https://www.epa.gov/air-emissions-inventories/2020-nei-supporting-data-and-summaries

#takes in a file path, returns df with tons converted to lbs, amounts totaled, and pollutant codes converted to CASRN 
convert_emissions <- function(filep) {
  converted_data <- read.csv(filep) %>% 
    select(pollutant.code:emissions.uom)
  #convert all emissions amounts to lbs, throw error if additional units present
  if (length(setdiff(unique(converted_data$emissions.uom),c("TON","LB"))) > 0)
  {
    stop("Unit besides tons or pounds is present")
  }
  converted_data <- converted_data %>%
    mutate(total.emissions2 = ifelse(emissions.uom == "TON", total.emissions*2000, total.emissions)) %>% 
    count(pollutant.code, pollutant.desc, pollutant.type.s., wt = total.emissions2) %>% 
    rename(total = n) %>% 
    #turn pollutant codes into CASRNs
    mutate(CASRN = 
             paste0(substr(pollutant.code, 1, nchar(pollutant.code)-3), "-",
                    substr(pollutant.code, nchar(pollutant.code)-2, nchar(pollutant.code)-1), "-",
                    substr(pollutant.code, nchar(pollutant.code), nchar(pollutant.code)))) %>% 
    select(CASRN, pollutant.desc:total)
  return(converted_data)
} 
#adds across total columns
final_format <- function(l) {
    l <- l %>% 
    rowwise() %>%
    mutate(total = sum(c_across(starts_with("total")), na.rm = TRUE)) %>% 
    select(CASRN:pollutant.type.s., total)
    return(l)
}

#### point emissions: big emitters, grouped by EPA region ####
Airpoint_sum <- 
  list(convert_emissions("point_1.csv"), convert_emissions("point_2.csv"),
       convert_emissions("point_3.csv"),convert_emissions("point_4.csv"),
       convert_emissions("point_5.csv"),convert_emissions("point_6.csv"),
       convert_emissions("point_7.csv"), convert_emissions("point_8.csv"),
       convert_emissions("point_9.csv"), convert_emissions("point_10.csv"), 
       convert_emissions("point_unknown.csv")) %>% 
  reduce(full_join, by = c("CASRN", "pollutant.desc", "pollutant.type.s.")) %>% #join the converted inputs together
  final_format() %>%
  rename(NEI_PointEmissions2020_lbs = total)

write_csv(Airpoint_sum, "outputs/NEI_point_emissions.csv")

#### non point emissions: sum of smaller sources ###
#summary of non point emissions from 2020, units = lbs 

Airnonpoint_sum <- convert_emissions("esg_cty_scc_23952.csv") %>%
  rename(NEI_NonpointEmissions2020_lbs = total)
 
write_csv(Airnonpoint_sum, "outputs/NEI_nonpoint_emissions.csv")

#### On-road emissions ####
#all motor vehicles that run on roads

onroad_sum <- list(convert_emissions("onroad123.csv"), convert_emissions("onroad_4.csv"), convert_emissions("onroad_5.csv"),
                   convert_emissions("onroad_67.csv"), convert_emissions("onroad_8910.csv")) %>%
  reduce(full_join, by =c("CASRN", "pollutant.desc", "pollutant.type.s.")) %>%
  final_format() %>%
  rename(NEI_OnroadEmissions2020_lbs = total)

write_csv(onroad_sum, "outputs/NEI_onroad_emissions.csv")

#### Non-road emissions ####
#basically any vehicle that operates off-road

nonroad_sum <- list(convert_emissions("nonroad_123.csv"), convert_emissions("nonroad_4.csv"), 
                    convert_emissions("nonroad_5.csv"), convert_emissions("nonroad_67.csv"),
                    convert_emissions("nonroad_8910.csv")) %>% 
  reduce(full_join, by =c("CASRN", "pollutant.desc", "pollutant.type.s.")) %>%
  final_format() %>%
  rename(NEI_NonroadEmissions2020_lbs = total)

write_csv(nonroad_sum, "outputs/NEI_nonroad_emissions.csv")


#### Combine all NEI emissions ####
options(scipen = 999)

pretty_num <- function(x) {
  ifelse(
    is.na(x), NA,
    ifelse(x >= 1,
           formatC(x, format = "f", digits = 0),
           formatC(x, format = "g", digits = 3))
  )
}


NEI_total <- list(Airpoint_sum, Airnonpoint_sum, onroad_sum, nonroad_sum) %>% 
  reduce(full_join) %>% 
  rowwise() %>%
  mutate(NEI_TotalEmissions2020_lbs = sum(c_across(starts_with("NEI")), na.rm = TRUE)) %>%
  ungroup() %>% 
  #next line rounds anything >= 1 to whole number, makes anything < 1 three sig figs. End up w/ long decimals, 
  #   but at least it's numeric (any formatting converts to character)
  mutate(across(contains("NEI"), \(x) case_when(x >= 1 ~ round(x,0),
                                                x < 1 ~ signif(as.numeric(x), 3),
                                                TRUE ~ NA)))

write_csv(NEI_total, "outputs/NEI_total_emissions.csv")



#### combine all emissions for BC-Chem list ####
BCrelList <- read.csv("BCRelList.csv")

BCChem_prod_releases <- list(BCrelList, CDR_prodvol, TRI_releases_2, NEI_total) %>%
  reduce(left_join, by ="CASRN") %>%
  filter(CASRN != "X") %>% 
  select(CASRN:MammaryTumorEvidence, HormoneSummary, ERactivity, EDC:Genotoxicity, 
         TSCA_ProdVolume2019_lbs, TRI_OnsiteAirRelease2024_lbs:TRI_TotalRelease2024_lbs,
         NEI_PointEmissions2020_lbs:NEI_TotalEmissions2020_lbs) 

write_csv(BCChem_prod_releases, "outputs/BCChem_prodvol_releases.csv")


#what are the largest NEI emissions sources? 
top4nonpoint <- select(BCChem_prod_releases, preferred_name, NEI_PointEmissions2020_lbs:NEI_TotalEmissions2020_lbs) %>% 
  arrange(desc(NEI_TotalEmissions2020_lbs)) #ok, top 4 emissions are acetaldehyde, benzene, butadiene, and styrene, largely from nonpoint

#what kinds of nonpoint sources are the top 4 coming from? check the original source file
airnonpoint <- read.csv("esg_cty_scc_23952.csv")

airnon4vols <- airnonpoint %>% 
  filter(pollutant.desc %in% c("Acetaldehyde", "Styrene", "Benzene", "1,3-Butadiene")) %>% 
  select(sector, pollutant.desc, total.emissions, emissions.uom)

acetmost <- filter(airnon4vols, pollutant.desc == "Acetaldehyde") %>% 
  group_by(sector) %>% 
  summarize(total = sum(total.emissions)) %>% 
  arrange(desc(total))
#acetaldehyde top sectors (>100 mil lbs) are Biogenics - Vegetation and Soil, Fires - Wildfires, Fires - Prescribed Fires, Fuel Comb - Residential - Wood

benzmost <- filter(airnon4vols, pollutant.desc == "Benzene") %>% 
  group_by(sector) %>% 
  summarize(total = sum(total.emissions)) %>% 
  arrange(desc(total))
#benzene top sectors (>10 mil lbs) are Fires - Wildfires, Industrial Processes - Oil & Gas Production, Fires - Prescribed Fires, Fuel Comb - Residential - Wood

butmost <- filter(airnon4vols, pollutant.desc == "1,3-Butadiene") %>% 
  group_by(sector) %>% 
  summarize(total = sum(total.emissions)) %>% 
  arrange(desc(total))
#butadiene top sectors (>10 mil lbs) are Fires - Wildfires, Fires - Prescribed Fires

stymost <- filter(airnon4vols, pollutant.desc == "Styrene") %>% 
  group_by(sector) %>% 
  summarize(total = sum(total.emissions)) %>% 
  arrange(desc(total))
#styrene top sectors (>10 mil lbs) are Solvent - Consumer & Commercial Solvent Use, Fires - Wildfires

airnon_mainsectors <- airnonpoint %>% 
  filter(pollutant.desc %in% c("Acetaldehyde", "Styrene", "Benzene", "1,3-Butadiene")) %>% 
  select(sector, pollutant.desc, total.emissions, emissions.uom)
