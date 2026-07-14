# AUTHOR: Jennifer Kay
# PURPOSE: Generate numbers of chemicals described/highlighted throughout the manuscript
# last update: 2026-07-10
# written in version: R version 4.2.2 (2022-10-31 ucrt)

library(tidyverse)
library(openxlsx)
library(stringr)
library(pheatmap)


# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")

#### read in output files from previous scripts if not already loaded ####
#production volume (TSCA CDR) and environmental releases (script 2)
BCChem_emissions <- read.csv("outputs/BCChem_prodvol_releases.csv")

#Complete NHANES table (script 5)
BCChem_NHANES_all<-read.csv("outputs/BCChem_NHANES_analysis.csv") %>% 
  rename(CASRN = BCChem_CASRN)

#Complete NHANES + predicted intakes (script 5)
BCrel_NHANES_or_ExpoCast<- read.xlsx("outputs/BCrel_NHANES_or_ExpoCast_fordiscussion.xlsx")

#Combined file with all remaining info (production volumes, environmental releases, 
#     exposure sources, predicted intake levels, and regulatory listings) 
BCrel_psrlr <- read.xlsx("outputs/Table_S3_pv_source_release_level_reg.xlsx")

#adding dashes in blank spaces helpful for making the exposure source heatmaps and some other stuff
BCrel_psrlr_dashes <- BCrel_psrlr %>% 
  mutate(across(.cols = c(EDC:TSCA_status2025, Consumer:Pharma), \(x) str_replace_na(x, replacement = "-")))


#### Exposure sources #####
##### Heatmap for easy counting - use this for most of Results section 3.2 #####
#helper function that takes in a column name and an optional string to filter on in that column. 
#returns counts within that column.
count_col <- function(cat, opt_detect) {
  #if no optional string
  if (missing(opt_detect))
  {
    count_df <- rel_file %>% filter(.data[[cat]] != "-") #just filter the file for chemicals matching the given column
  }
  else #if there is an optional string
  {
    count_df <- rel_file %>% filter(.data[[cat]] != "-" & str_detect(.data[[cat]], opt_detect)) #filter on both
    cat <- paste(cat, opt_detect, " ") #concatenate column and string names so this can be reflected in column name later
  }
  #run count for each relevant column in OG file, producing rows of tallys per column, which we then bind together
  col_counts <- bind_rows(count(count_df, EDC, name = cat, .drop= FALSE), 
                          count(count_df, topEDCscore, name = cat, .drop = FALSE), 
                          count(count_df, Genotoxicity, name = cat, .drop = FALSE))
  #can't sum total column (that would be 3x the total chemicals), so sum subset
  # ttl <- sum(subset(col_counts, !is.na(EDC))[,cat])
  ttl <- sum(subset(col_counts, !is.na(EDC))[,cat])
  #find values for G+, EDC +/~ via filtered lengths
  G_EDC_pos <- nrow(filter(count_df, Genotoxicity == "positive" & (EDC == "EDC+" | EDC == "EDC~")))
  G_EDC_wide <- nrow(filter(count_df, Genotoxicity == "positive" & EDC == "EDC+"))
  #make a dataframe with our new values and fillers and rbind to the existing counts
  filler = c("-", "-", "-")
  more_counts <- data.frame(EDC = c("G_EDC_wide", "G_EDC_pos", "Total"), 
                            category = c(G_EDC_pos, G_EDC_wide, ttl), topEDCscore = filler, Genotoxicity = filler)
  colnames(more_counts)[2] <- cat
  return(rbind(col_counts, more_counts))
}

#function that makes fiddly adjustments to formatting and calls heatmap and count_col
make_heatmap <- function() {
  #binding together the results of calling the helper function on each column, and then making the labels
  lst <- list(count_col("Consumer"), count_col("Diet"), count_col("common"), 
              count_col("Drinking_Water"), count_col("Construction"), count_col("Pesticide","EPA"), 
              # count_col("Pesticide"), count_col("Pharma","Rx"), count_col("Pharma"))
              count_col("Pesticide"), count_col("Pharma","Rx|OTC"), count_col("Pharma")) #first pharma col has Rx OR OTC
  comb <- reduce(lst, mutate) %>% mutate(measure = coalesce(EDC, topEDCscore, Genotoxicity), 
                                         EDC = NULL, topEDCscore = NULL, Genotoxicity = NULL) %>% relocate(measure)
  comb$measure <- str_replace(comb$measure, "^-", "No Data")
  #reordering the rows and converting to matrix for heatmap
  comb <- comb[c(17,4,3,2,1,7,9,8,6,10,5,14,13,12,11,16,15), ]
  comb$measure <- list("Totals","EDC+","EDC~","EDC-","EDC No Data", "EDC High","EDC Medium","EDC Low","EDC Borderline","EDC No Top Score","No EDC Magnitudes", "Genotox Positive", "Genotox Negative", "Genotox Inconclusive", "No Genotox Data", "G+, EDC+", "G+, EDC+/~")
  m <- as.matrix(comb[,-1]) #heatmap takes a matrix
  rownames(m) <- comb$measure #set the labels so that the leftover is a numerical matrix
  pheatmap(m,  display_numbers = TRUE, angle_col = 45, number_format = "%.0f", color = colorRampPalette(c('white','darkseagreen4'))(100), cluster_rows = F, cluster_cols = F)
  return(m)
}


make_heatmap_simple <- function() {
  #binding together the results of calling the helper function on each column, and then making the labels
  lst <- list(count_col("Consumer"), count_col("Diet"), count_col("common"), 
              count_col("Drinking_Water"), count_col("Construction"), count_col("Pesticide","Current"), 
              count_col("Pesticide"), count_col("Pharma","Rx|OTC"), count_col("Pharma")) ##for either Rx or OTC active ingredients
  comb <- reduce(lst, mutate) %>% mutate(measure = coalesce(EDC, topEDCscore, Genotoxicity), 
                                         EDC = NULL, topEDCscore = NULL, Genotoxicity = NULL) %>% relocate(measure)
  comb$measure <- str_replace(comb$measure, "^-", "No Data")
  #reordering the rows and converting to matrix for heatmap
  comb <- comb[c(17,4,3,2,1,14,13,12,11,16,15), ]
  comb$measure <- list("Totals","EDC+","EDC~","EDC-","EDC No Data", 
                       # "EDC High","EDC Medium","EDC Low","EDC Borderline","EDC No Top Score","No EDC Magnitudes", 
                       "Genotox Positive", "Genotox Negative", "Genotox Inconclusive", "No Genotox Data", "G+, EDC+", "G+, EDC+/~")
  m <- as.matrix(comb[,-1]) #heatmap takes a matrix
  rownames(m) <- comb$measure #set the labels so that the leftover is a numerical matrix
  pheatmap(m,  display_numbers = TRUE, angle_col = 45, number_format = "%.0f", color = colorRampPalette(c('white','darkseagreen4'))(100), cluster_rows = F, cluster_cols = F)
  return(m)
}


#add combined consumer, diet and drinking water column to source file and format to factors so that zero counts are caught by .drop
rel_file <- BCrel_psrlr_dashes %>% 
  mutate(common = ifelse(Consumer != "-" | Diet != "-" | Drinking_Water != "-", "wide", "-")) %>% 
  modify_if(is.character, as.factor)

# m <- make_heatmap()
m2 <- make_heatmap_simple()

#filter for MCs
rel_file <- rel_file %>% filter(MammaryTumorEvidence == "MC")
# m2_mc <- make_heatmap_simple()
#now this'll save to the parent output folder
write.csv(rbind(m2,make_heatmap_simple()), file = "outputs/BCChem_Matrix.csv")


##### Other exposure source numbers that appear in paper #####
##throughout remainder of this script, numbers are generated by commenting/uncommenting and running select lines
# Number of MCs found by looking at output df and looking at how many lines have 
#     MammaryTumorEvidence = MC. MC rows all come first so no filtering necessary
# output numbers in text noted at the end of each line
common <- BCrel_psrlr_dashes %>% 
  filter(Consumer != "-" | Diet != "-" | Drinking_Water != "-") %>%  # 652 BCChems/144 MCs total in these sources 
  #numbers of EDC+ and EDC+/GT+ found in BCChem_Matrix created above
  filter(str_detect(HormoneSummary, "2|4") & AUC.Agonist >= 0.01 & Genotoxicity == "positive") # 35/6 have all 3 effects (not necessarily EDC+)


consumer <- BCrel_psrlr_dashes %>% 
  filter(Consumer != "-") %>%  
  #see BCChem_Matrix above for numbers of EDC+/GT+
  #filtering down to prodvol >= 1M lbs using strategy to create balloon plot
  mutate(prodvolneeds = as.character(TSCA_ProdVolume2019_lbs),
         prodvoltoconvert = if_else(str_detect(prodvolneeds, "<1,000,000") & !str_detect(prodvolneeds, "<1,000,000,0"), "yes", "ok")) %>% 
  mutate(TSCA_ProdVolume2019_lbs_convert = ifelse(prodvoltoconvert == "yes", 999999, #convert these to be less than 1 million lbs
                                                  gsub("<|,|\\s", '', TSCA_ProdVolume2019_lbs)), #remove <, commas, and spaces
         TSCA_means = ((type.convert(str_split(TSCA_ProdVolume2019_lbs_convert, "–"), as.is = TRUE)) %>% sapply(mean)),
         TSCA_bins = cut(as.numeric(as.character(coalesce(str_split_i(TSCA_ProdVolume2019_lbs_convert, "–",2), TSCA_ProdVolume2019_lbs_convert))),
                         breaks=c(0, 25000, 1000000, 50000000, 100000000, 1000000000, 
                                  5000000000, 10000000000, 50000000000, 100000000000,
                                  110000000000), right = FALSE, include.lowest = TRUE)) %>% 
  filter(TSCA_means >= 1000000) %>% #129 BCChems/29 MCs prodvol > 1M lbs
  filter(EDC == "EDC+") #41 EDC+ (1 is MC) w/ prodvol > 1M lbs
  #comment line above before running next
  # filter(`MC/EDC+` != "-") #69 MC or EDC+

diet <- BCrel_psrlr_dashes %>% 
  filter(Diet != "-") %>%  
  # filter(str_detect(Diet, "FDA"))   #86 on FDA substances added to food: 83 approved, 2 delisted, 1 prohib w exceptions (find delisted and prohib with text search in viewer)
  # filter(str_detect(Diet, "FDA, ") & `MC/EDC+` != "-") #39 BCChems currently approved for food by FDA are MC (13) and/or EDC+ (28) (by adding comma after FDA, eliminate the delisted/prohibited)
  # filter(!str_detect(Diet, "FDA,") & str_detect(Diet, "CPDat")) #266 BCChems in cpdat but not FDA-currently approved 
  filter(!str_detect(Diet, "FDA,") & str_detect(Diet, "CPDat") & `MC/EDC+` != "-") #173 cpdat, not FDA-approved MCs (54) or EDC+ (130)


dw <- BCrel_psrlr_dashes %>% 
  filter(str_detect(Drinking_Water, "CPDat")) %>%  #143 BCChem/51 MC detected in drinking water (CPDat)
  # filter(str_detect(Pesticide, "Current")) #50/14 current pesticides (keep prev CPDat line)
  # filter(str_detect(Pesticide, "Canceled")) #37/17 canceled pesticides (comment last line but keep prev CPDat)
  filter(str_detect(Pharma, "Rx|OTC")) #15/8 FDA-approved active ingredients in drinking water 
  #now comment out lines above (155-158) to run next ones
  filter(str_detect(Drinking_Water, "DBP")) #27 total DBPs; 11 MC, 7 EDC+, 19 GT (apply EDC+/GT filters in viewer)

pest <- filter(BCrel_psrlr_dashes, Pesticide != "-") %>% #485 total BCChems/93 MCs in pesticide formulations (can also get from heatmap)
  # filter(str_detect(Pesticide, "EPA_C"))   #245 BCChem/52 mc active ingredients (EPA_Current or _Canceled)
  # filter(str_detect(Pesticide, "EPA_Cu")) %>%   #145 BCChem/31 mc currently registered active ingredients (EPA_Current, also in heatmap);
  # filter(`MC/EDC+` != "-") #w/ line above, 99 current-use are MC or EDC+
  #     77 EDC+ and 23 EDC+GT+ in heatmap
  #now comment out lines above to go from initial pesticide filter to next line
  filter(str_detect(Pesticide, "EPA_C") & (str_detect(Diet, "CPDat") | str_detect(Drinking_Water, "CPDat"))) %>% #202 BCChem/47 MC active ingredients in ingested sources
  # filter(str_detect(Pesticide, "Cancel"))  #73/18 canceled ingredients in ingested sources
  filter(str_detect(Pesticide, "Current")) %>%  #129/29 current active ingredients in ingested sources
  filter(EDC == "EDC+" | Genotoxicity == "positive") #see viewer and filter to find 71 EDC+, 51 GT+, and 23 both 

#To find proportion of currently-approved pesticide ingredients in PPIS that are MC or EDC+ (99 current MC/EDC+ found above in line 165)
pestcur <- read.csv("outputs/PPIS_pest_ingreds.csv") %>% 
  filter(Pesticide_Approval == "EPA_Current") #1060 currently-registered active ingredients in PPIS
#99/1060 = 9.3% of currently registered active pesticide ingredients are MC/EDC+

pest_inert <- BCrel_psrlr_dashes %>% 
  # filter(str_detect(Pesticide, "inert"))  # 77 BCChems as EPA-registered inerts; filter in viewer to find 12 EPA-inerts no longer approved
#also filter in viewer to see 26 EDC+, 26 GT, 10 EDC+GT+ 
  #comment out 2nd line in block to run next 2
  filter(!str_detect(Pesticide, "EPA") & str_detect(Pesticide, "CPDat|Expo")) %>%  #189 pesticide BCChems in CPDat (107) or expocast (130)
  filter(MammaryTumorEvidence == "MC") #40 pesticide mcs in CPDat (14) or expocast (29) 


drugs <- filter(BCrel_psrlr, Pharma != "-") %>% 
  # filter(str_detect(Pharma, "Rx")) %>% #69 BCChem/37 mc active ingredients in Orange book
  # filter(!str_detect(Pharma, "Disco")) #with previous line: 50/28 in current Rx drugs (ie not discontinued)
  # filter(str_detect(Pharma, "OTC")) #comment 2 lines above to get 40/4 OTC active ingredients
  filter(str_detect(Pharma, "Inactive")) #comment line above to find 34/5 inert 



#### Other numbers that appear in paper ####
##as with above, numbers are generated by commenting/uncommenting and running select lines
# Number of MCs found by looking at output df and looking at how many lines have 
#     MammaryTumorEvidence = MC. MC rows all come first so no filtering necessary
# output numbers in text noted at the end of each line

##### prod volume #####
prodvol <- BCrel_psrlr %>% 
  filter(!is.na(TSCA_ProdVolume2019_lbs)) %>% #240 BCChems/45 MCs w/ prod vols
  select(preferred_name, MammaryTumorEvidence, EDC, Genotoxicity, TSCA_ProdVolume2019_lbs) %>% 
  #create a way to ensure prod vols <1,000,000 don't get misread as 1 million 
  mutate(prodvolneeds = as.character(TSCA_ProdVolume2019_lbs),
         prodvoltoconvert = if_else(str_detect(prodvolneeds, "<1,000,000") & !str_detect(prodvolneeds, "<1,000,000,0"), "yes", "ok")) %>% 
  mutate(TSCA_ProdVolume2019_lbs_convert = ifelse(prodvoltoconvert == "yes", 999999, #convert these to be less than 1 million lbs
                                                  gsub("<|,|\\s", '', TSCA_ProdVolume2019_lbs)), #remove <, commas, and spaces
         # TSCA_means = ((type.convert(str_split(TSCA_ProdVolume2019_lbs_convert, "–"), as.is = TRUE)) %>% sapply(mean)),
         TSCA_bins = cut(as.numeric(as.character(coalesce(str_split_i(TSCA_ProdVolume2019_lbs_convert, "–",2), TSCA_ProdVolume2019_lbs_convert))),
                         breaks=c(0, 25000, 1000000, 50000000, 100000000, 1000000000, 
                                  5000000000, 10000000000, 50000000000, 100000000000,
                                  110000000000), right = FALSE, include.lowest = TRUE)) %>% 
  filter(!str_detect(TSCA_bins, "04")) #anything with "04" in bin means its in one of the bottom 2 bins (less than 1M lbs) - so 143/33 million lbs or more
  # filter(str_detect(TSCA_bins, "09|10|11") & !str_detect(TSCA_bins, "08|09\\)")) #can run this or look at fig 1 to see 10 MCs & BPA > 1 billion lbs


##### releases/emissions #####
tri_numbers <- BCrel_psrlr %>% 
  filter(!is.na(TRI_TotalRelease2024_lbs)) %>% #141 BCChems/70 had releases reported 
  # filter(TRI_TotalRelease2024_lbs == 0)  #15/4 releases reported as zero lbs
  # summarize(totalrelease = sum(TRI_TotalRelease2024_lbs)) #must filter out NAs for this line; total release of BCChems = 81895966 (nearly 82 million lbs)
  # filter(TRI_OnsiteTotalRelease2024_lbs >= 1000000) %>%  #9 BCChems/8 MCs w/ > 1M lbs onsite release (styrene, 1,3-butadiene, acrylonitrile, benzene, acetaldehyde, dichloromethane, sodium nitrite, acrylamide, cresol only nonMC)
  # summarize(totalair = sum(TRI_OnsiteAirRelease2024_lbs), total = sum(TRI_OnsiteTotalRelease2024_lbs)) #w/ previous line, air = 39535554, total = 57246783; 39535554/57246783 = 69% most onsite emissions to air
  filter(TRI_OffsiteTotalRelease2024_lbs >= 1000000) #styrene, benzene, sodium nitrite, BPA (comment prev lines in block)

#to confirm "over half of the total volume of BCChem releases" were GT+ MCs not included in EDC tests
tri_MCGTnoEDC_sum <- BCrel_psrlr %>% 
  filter(!is.na(TRI_TotalRelease2024_lbs)) %>%
  mutate(MC = ifelse(MammaryTumorEvidence != "MC" | is.na(MammaryTumorEvidence), "not", "MC"),
         E = ifelse(is.na(EDC), "not", "tested"),
         GT = ifelse(Genotoxicity != "positive"| is.na(Genotoxicity), "not", "GT")) %>% 
  group_by(MC, E, GT) %>% 
  summarize(totalrelease = sum(TRI_TotalRelease2024_lbs)) #total for MC+ GT+ no EDC = 44931224; total for everything else = 5271+30041782+9715+5416735+1491239 = 36964742
#44931224 (MC+GT+, E not tested) > 36964742 (everything else)

#for "styrene, acetaldehyde, benzene, dichloromethane, and 1,3-butadiene constituted over 90% of total BCChem air emissions"
tri_air <- BCrel_psrlr %>% 
  filter(!is.na(TRI_TotalRelease2024_lbs)) %>%
  mutate(styacetbenzdcmbuta = ifelse(preferred_name %in% c("Styrene", "Acetaldehyde", "Benzene", "Dichloromethane", "1,3-Butadiene"),
                                     "yes", "no")) %>% 
  group_by(styacetbenzdcmbuta) %>% 
  summarize(totalair = sum(TRI_OnsiteAirRelease2024_lbs)) #those 5 chems = 38500057 lbs, others = 4199993; 38500057/(38500057+4199993) = 90.2%

NEI_numbers <- BCrel_psrlr %>% 
  filter(!is.na(NEI_TotalEmissions2020_lbs)) %>%  #81 BCChems: 
  #   sort in viewer to see 64 HAPs (under CleanAirAct column), diethylene glycol monomethyl ether, and 16 PAHs not indicated as HAPs
  # summarize(NEIsum = sum(NEI_TotalEmissions2020_lbs)) #2078458609 lbs total emissions from all sources (so total > 2 billion lbs)
  # filter(!is.na(NEI_NonpointEmissions2020_lbs) & MammaryTumorEvidence == "MC") #check in viewer all 28 non-point MC emissions are GT+; 18 are EDC NT
  arrange(desc(NEI_TotalEmissions2020_lbs)) #comment out last 2 lines to see top 4 NEI emissions overall are acetaldehyde, benzene, 1,3-butadiene, styrene

top4nonpoint <- BCrel_psrlr %>% 
  arrange(desc(NEI_NonpointEmissions2020_lbs))  #top 4nonpoint: acetaldehyde = 1375945790.00, benzene = 228992180.00, butadiene = 86034648.00, styrene = 52647317.00

1375945790/2078458609 ##66% of total emissions are acetaldehyde nonpoint
(228992180 + 86034648 + 52647317)/2078458609 #17.7% (round to 18) of total are nonpoint benzene + butadiene + styrene



##### levels in ppl #####
nhanes <- BCChem_NHANES_all %>% 
  # select(BCChem_name, MammaryTumorEvidence) %>% unique() %>% arrange(desc(MammaryTumorEvidence)) #103 BCChems/38 MCs w/ NHANES analytes
  # filter(media == "Urine") %>% select(BCChem_name, MammaryTumorEvidence) %>% unique() %>% arrange(desc(MammaryTumorEvidence)) #comment last line to see 84/25 in urine
  # filter(media == "Urine", detectionfrequency > .95) %>% #go from first line in this block to this and next line
  # select(BCChem_name, MammaryTumorEvidence, EDC, Genotoxicity) %>% unique() #filter in viewer to find 28 EDC+, 31 GT
  filter(str_detect(media, "[Bb]lood")) #comment lines between the first and this one and look at df for detect freqs noted in paper



explevels <- BCrel_psrlr %>% 
  filter(!is.na(SEEM3_GenPop_median_intake_mg.kg.d)) %>% #872 BCChem/252 MC gen pop predictions
  select(-c(E2up_onedose:ERactivity, TSCA_status2025:NEI_TotalEmissions2020_lbs)) %>%  #clearing out some cols to make it easier to read
  # mutate(intakebin = case_when(SEEM3_GenPop_median_intake_mg.kg.d >= .001 ~ "1ugormore", #7 BCChem/1 MC
  #                              SEEM3_GenPop_median_intake_mg.kg.d >= .000001 ~ "1ngormore", #101 MC + 76 bioassay + 248 no cancer test = 425 total
  #                  TRUE ~ "less")) %>% count(MammaryTumorEvidence, intakebin)  #150 MC + 103 bioassay + 187 no cancer test = 440 total
  #comment mutate/count lines above to go from line 280 to next
  # filter(EDC == "EDC+" & SEEM3_GenPop_median_intake_mg.kg.d >= .000001) #%>% #169 total/14 MC that are EDC+ with >= 1 ng/kg/d
  # mutate(u95intakebin = case_when(SEEM3_GenPop_u95_intake_mg.kg.d >= 1 ~ "1mgormore", #5 MC + 3 bioassay + 21 other = 29 BCChem w/ upper 95th% CI on median >=1mg/kg/d
  #                                 SEEM3_GenPop_u95_intake_mg.kg.d >= .001 ~ "1ugormore", #87 MC + 64 bioassay + 214 other = 365 total
  #                  TRUE ~ "less")) %>% count(MammaryTumorEvidence, u95intakebin) #160 MC + 113 bioassay + 205 other = 478 total
  #comment mutate/count lines above to go from line 280 to next
  filter((EDC == "EDC+") & Genotoxicity == "positive" & SEEM3_GenPop_u95_intake_mg.kg.d >= 0.001) #%>% #66 total/10 MC that are GT.EDC+ with u95 >= 0.001 mg/kg/d 

explevels_subpops <- BCrel_psrlr %>% 
  filter(!is.na(SEEM2_Female_median_intake_mg.kg.d)) %>%  #735 BCChem/165 MC subpop predictions
  mutate(as.numeric(SEEM2_Female_median_intake_mg.kg.d),
         as.numeric(SEEM2_ReproAgeFemale_median_intake_mg.kg.d),
         as.numeric(SEEM2_Male_median_intake_mg.kg.d)) %>%
  # filter(SEEM2_Female_median_intake_mg.kg.d > SEEM2_Male_median_intake_mg.kg.d) #484 bcchem/106 MC Female higher intakes than Male
  filter(SEEM2_ReproAgeFemale_median_intake_mg.kg.d > SEEM2_Female_median_intake_mg.kg.d) #430/90 Repro age Female higher than all female


##### Regulations data #####
#TSCA-listed chemicals
TSCAnumbers <- BCrel_psrlr %>% 
  filter(TSCA_status2025 == "Active") %>%  #485 BCChem/116 MC TSCA-active
  # filter(TSCA_status2025 == "Inactive") #21 BCChem/3 MC TSCA-active
  filter(EDC == "EDC+") %>% #with line 308: 187 bcchem/20 MC TSCA-active EDC+
  filter(Genotoxicity == "positive") #98/19 GT+EDC+

#TRI-listed chemicals
TRIlist <- BCrel_psrlr %>% 
  filter(TRI_status2024 == "Active")  #205 BCChems/96 mcs in 2024 tri list 

#TSCA-active, TRI-unlisted
notTRI <- BCrel_psrlr %>% 
  filter(is.na(TRI_status2024) & TSCA_status2025 == "Active") %>% #341 BCChem/37 mc not in TRI but TSCA-active 
  # filter(EDC == "EDC+") %>% #136/8 not-TRI, TSCA-active EDC+ 
  # filter(Genotoxicity == "positive") #50/7 GT+EDC+
  ###comment 2 lines above; next block for TRI-unlisted TSCA-active produced in 1M lbs or more
  # mutate(prodvolneeds = as.character(TSCA_ProdVolume2019_lbs),
  #        prodvoltoconvert = if_else(str_detect(prodvolneeds, "<1,000,000") & !str_detect(prodvolneeds, "<1,000,000,0"), "yes", "ok")) %>%
  # mutate(TSCA_ProdVolume2019_lbs_convert = ifelse(prodvoltoconvert == "yes", 999999, #convert these to be less than 1 million lbs
  #                                                 gsub("<|,|\\s", '', TSCA_ProdVolume2019_lbs)), #remove <, commas, and spaces
  #        # TSCA_means = ((type.convert(str_split(TSCA_ProdVolume2019_lbs_convert, "–"), as.is = TRUE)) %>% sapply(mean)),
  #        TSCA_bins = cut(as.numeric(as.character(coalesce(str_split_i(TSCA_ProdVolume2019_lbs_convert, "–",2), TSCA_ProdVolume2019_lbs_convert))),
  #                        breaks=c(0, 25000, 1000000, 50000000, 100000000, 1000000000,
  #                                 5000000000, 10000000000, 50000000000, 100000000000,
  #                                 110000000000), right = FALSE, include.lowest = TRUE)) %>%
  # mutate(TSCA_bins = as.character(TSCA_bins)) %>%
  # filter(!str_detect(TSCA_bins, "04")) #88/3 million lbs or more 
  # ###end tsca block, comment out for next lines
  # filter(SEEM3_GenPop_median_intake_mg.kg.d >= .001) #5/1 median intakes 1 ug/kg/d or more
  filter(SEEM3_GenPop_u95_intake_mg.kg.d >= 0.01) #125/8 high-end intakes 100 ug/kg/d or more 

#clean air act
caa_numbers <- BCrel_psrlr %>% 
  filter(!is.na(CleanAirAct)) #67 BCChem/47 mc 
  

#safe drinking water act
sdwa_numbers <- BCrel_psrlr %>% 
  # filter(!is.na(SDWA_MCLG_mg.L)) #25 BCChem/18 mc with SDWA standards
  #### next 3 lines for cpdat drinking water chems, and which of those are pesticides
  # filter(is.na(SDWA_MCLG_mg.L) & str_detect(Drinking_Water, "CPDat")) %>%  #123/34 detected in dw according to CPDat not incl in SDWA
  # filter(str_detect(Pesticide, "EPA_C")) %>%  #73/19 cpdat-dw/non-SDWA active pesticide ingredients
  # filter(str_detect(Pesticide, "Canceled")) #26/8 of those active pesticide ingredients have been canceled
  #### now looking at DBPs 
  # filter(is.na(SDWA_MCLG_mg.L) & str_detect(Drinking_Water, "DBP")) #20 BCChem/7mc waterDBPs not in SDWA
  filter(str_detect(Drinking_Water, "DBP")) %>%  #27/11 DBPs overall
  filter(Genotoxicity == "positive") #11/11 MC DBPs are GT, and 8/16 other BCChems 


##numbers of chemicals with different features that ARE listed on prop 65
prop65_numbers <- BCrel_psrlr %>% 
  filter(!is.na(Prop65)) %>%   #262/164 on P65 list
  ###this block for what effects chems are listed for
  # filter(str_detect(Prop65, "Cancer")) #225/156 listed for cancer
  # filter(str_detect(Prop65, "Repro")) #37/16 repro tox
  # filter(str_detect(Prop65, "Dev")) #65/33 dev tox
  # filter(str_detect(Prop65, ", ")) #52/33 multiple effects
  ###this block for consumer products
  # filter(!is.na(Consumer)) %>% #149/88 Prop65-listed chems in consumer prods
  # filter(EDC == "EDC+") %>%  #51/14 P65-listed consumer EDC+
  # filter(str_detect(Pesticide, "Current")) #(without EDC+ filter) 25/13 P65-listed consumer-prod currently approved pesticides
  ###next 3 lines for diet
  # filter(str_detect(Diet, "FDA|CPDat|Expo")) %>% #105/55 diet
  # filter(EDC == "EDC+") %>%  #34/7 P65-listed diet EDC+
  # filter(str_detect(Pesticide, "Current")) #(without EDC+ filter) 33/15 P65-listed currently approved pesticides in food
  ###this block for specific chemicals used in specific products
  # filter(SEEM3_GenPop_u95_intake_mg.kg.d >=0.2) #check dichloromethane, styrene, tetrachloroethylene u95 >= 0.2 mg/kg/d
  filter(!is.na(Consumer) & EDC == "EDC+" & Genotoxicity == "positive") #39 GT+EDC+ consumer prod
###comment all lines above - now looking at Prop65-unlisted chemicals

#Numbers of chemicals with different features that are not listed on prop 65
notprop65 <- BCrel_psrlr %>%
  filter((is.na(Prop65) | !str_detect(Prop65, "Cancer")) & MammaryTumorEvidence == "MC") %>%  #122 non-P65-cancer MCs, 114 of which aren't on P65 at all (sort Prop65 col in viewer to see 8 listed for repro/dev)
  # filter(is.na(Prop65) & MammaryTumorEvidence == "MC" & str_detect(Pesticide, "EPA_Current")) #16 P65-unlisted MC currently approved active pesticide ingredients
  #comment 2 lines above for next one
  # filter(is.na(Prop65) & is.na(MammaryTumorEvidence) & EDC == "EDC+" & Genotoxicity == "positive") %>% #42 P65-unlisted GT+EDC+ w/ no bioassay
  ###next block for Prop65-unlisted GT+EDC+ w/ no bioassay produced in 1M lbs or more (keep previous line only)
  # mutate(prodvolneeds = as.character(TSCA_ProdVolume2019_lbs),
  #        prodvoltoconvert = if_else(str_detect(prodvolneeds, "<1,000,000") & !str_detect(prodvolneeds, "<1,000,000,0"), "yes", "ok")) %>%
  # mutate(TSCA_ProdVolume2019_lbs_convert = ifelse(prodvoltoconvert == "yes", 999999, #convert these to be less than 1 million lbs
  #                                                 gsub("<|,|\\s", '', TSCA_ProdVolume2019_lbs)), #remove <, commas, and spaces
  #        # TSCA_means = ((type.convert(str_split(TSCA_ProdVolume2019_lbs_convert, "–"), as.is = TRUE)) %>% sapply(mean)),
  #        TSCA_bins = cut(as.numeric(as.character(coalesce(str_split_i(TSCA_ProdVolume2019_lbs_convert, "–",2), TSCA_ProdVolume2019_lbs_convert))),
  #                        breaks=c(0, 25000, 1000000, 50000000, 100000000, 1000000000,
  #                                 5000000000, 10000000000, 50000000000, 100000000000,
  #                                 110000000000), right = FALSE, include.lowest = TRUE)) %>%
  # mutate(TSCA_bins = as.character(TSCA_bins)) %>%
  # filter(!str_detect(TSCA_bins, "04")) #9 EDC+ GT+ BCChems with no bioassay and prod vol million lbs or more
  # ###end tsca block
  # filter(str_detect(Consumer, "CPDat")) #24 EDC+ GT+ BCChems with no bioassay in consumer products
  


##### Discussion #####
nhanesgtedc <- BCChem_NHANES_all %>% 
  filter(EDC == "EDC+" & Genotoxicity == "positive" & detectionfrequency >=.9) %>% #keep this line then run each of next 2 separately
  # select(NHANES_analyte) %>% unique() #17 NHANES analytes for BCChems that are GT+EDC+ w/ df >= 90%
  select(BCChem_name) %>% unique() #those NHANES analytes w/ df >= 90% map to 21 BCChems that are GT+EDC+ 

pest_discuss <- BCrel_psrlr %>% 
  filter(!is.na(`MC/EDC+`) & str_detect(Pesticide, "Current")) #99 currently registered pesticides are MC/EDC+


#higher predicted intake priority chems not included in NHANES, and their sources
nonhanes_intake_mcedc <- BCrel_psrlr %>% 
  filter(!is.na(`MC/EDC+`) & is.na(has_NHANES_analyte)) %>% 
  filter(SEEM3_GenPop_median_intake_mg.kg.d >= 0.0001 | SEEM3_GenPop_u95_intake_mg.kg.d >= 0.1) %>% #34 MC/EDC+ w/ high pred intakes and no NHANES analytes
  #run each of following lines individually and comment others
  # filter(!is.na(Consumer)) #28 in consumer prods
  # filter(!is.na(Diet)) #26 in diet
  # filter(!is.na(Pesticide)) #17 in pesticides
  filter(str_detect(Pesticide, "Current")) #5 currently registered pest active ingreds


#this block for halogenated solvents with high predicted intakes but low or no detections in NHANES
NHANESinadequate <- BCrel_NHANES_or_ExpoCast_old %>% 
  left_join(BCrel_slr) %>%
  #clear out some u95 cols to make it easier to read
  select(-c(SEEM2_ReproAgeFemale_u95_intake_mg.kg.d:SEEM2_Male_u95_intake_mg.kg.d)) %>% 
  filter(!is.na(NHANES_analyte)) %>% 
  filter(SEEM3_GenPop_median_intake_mg.kg.d >= 0.0001 | SEEM3_GenPop_u95_intake_mg.kg.d >= 0.1) %>% 
  filter(!is.na(Drinking_Water)) %>% 
  filter(str_detect(BCChem_name, "chlor|brom")) #halogenated solvents/DBPs in drinking water
  


common_nobioassay <- BCrel_psrlr_dashes %>% 
  filter(Consumer != "-" | Diet != "-" | Drinking_Water != "-") %>%  
  filter((EDC == "EDC+" | EDC == "EDC~") & Genotoxicity == "positive") %>% 
  filter(is.na(MammaryTumorEvidence)) #100 in these sources that are EDC-any, gentox+, and MC=NA (not MC, no bioassay without MC)

tri_discuss <- BCrel_psrlr %>% 
  # filter(TRI_TotalRelease2024_lbs >= 1000000) %>% #11 BCChems w/ releases more than 1M lbs
  # filter(TRI_TotalRelease2024_lbs == 0)  #15/4 releases reported as zero lbs
  # filter(!is.na(TRI_TotalRelease2024_lbs)) %>% summarize(totalrelease = sum(TRI_TotalRelease2024_lbs)) #total release of BCChems = 81895966
  # filter(TRI_OnsiteTotalRelease2024_lbs >= 1000000) %>%  #9 BCChems/8 MCs w/ > 1M lbs onsite release (styrene, 1,3-butadiene, acrylonitrile, benzene, acetaldehyde, dichloromethane, sodium nitrite, acrylamide, cresol only nonMC)
  # summarize(totalair = sum(TRI_OnsiteAirRelease2024_lbs), total = sum(TRI_OnsiteTotalRelease2024_lbs)) #w/ previous line, air = 39535554, total = 57246783; 39535554/57246783 = 69% most onsite emissions to air
  filter(TRI_OffsiteTotalRelease2024_lbs >= 1000000) #4 Bcchems/3 MC w/ total offsite release >= 1M

common_discuss <- BCrel_psrlr_dashes %>% 
  filter(Consumer != "-" | Diet != "-" | Drinking_Water != "-") %>%  # 652 BCChems/144 MCs total in these sources
  # filter(EDC == "EDC+" & Genotoxicity == "positive") %>% #116 BCChems as noted in results
  # filter(SEEM3_GenPop_median_intake_mg.kg.d >= 0.0001) %>%  #7 GT EDC+ pred intake >= 0.1 ug/kg/d
  # ###comment SEEM3 filter then run next block for prod vol >= 1 M lbs
  # mutate(prodvolneeds = as.character(TSCA_ProdVolume2019_lbs),
  #        prodvoltoconvert = if_else(str_detect(prodvolneeds, "<1,000,000") & !str_detect(prodvolneeds, "<1,000,000,0"), "yes", "ok")) %>%
  # mutate(TSCA_ProdVolume2019_lbs_convert = ifelse(prodvoltoconvert == "yes", 999999, #convert these to be less than 1 million lbs
  #                                                 gsub("<|,|\\s", '', TSCA_ProdVolume2019_lbs)), #remove <, commas, and spaces
  #        # TSCA_means = ((type.convert(str_split(TSCA_ProdVolume2019_lbs_convert, "–"), as.is = TRUE)) %>% sapply(mean)),
  #        TSCA_bins = cut(as.numeric(as.character(coalesce(str_split_i(TSCA_ProdVolume2019_lbs_convert, "–",2), TSCA_ProdVolume2019_lbs_convert))),
  #                        breaks=c(0, 25000, 1000000, 50000000, 100000000, 1000000000,
  #                                 5000000000, 10000000000, 50000000000, 100000000000,
  #                                 110000000000), right = FALSE, include.lowest = TRUE)) %>%
  # mutate(TSCA_bins = as.character(TSCA_bins)) %>%
  # filter(!str_detect(TSCA_bins, "04")) #23 GT EDC+ with prod vol >= 1 mil lbs
  filter((EDC == "EDC+" | EDC == "EDC~") & Genotoxicity == "positive" & is.na(MammaryTumorEvidence)) #toward end of discussion - jump from filter for common sources to this - 100 chems that are GT & EDCany not tested for cancer
