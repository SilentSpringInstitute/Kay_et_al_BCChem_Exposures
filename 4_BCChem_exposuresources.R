# AUTHOR: Jennifer Kay and Rashmi Shakti
# PURPOSE: Identify chemical use categories for BC-Chems from EPA and FDA databases
# last update: 2026-07-17
# written in version: 4.5.1

library(tidyverse)
library(openxlsx)
library(stringr)
library(stringi)
library(pdftools)
library(ctxR)
library(rvest)

# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")

options(stringsAsFactors = FALSE)
options(scipen=999)


## List of BC-Chems published in Kay et al EHP 2024 DOI: 10.1289/EHP13233, Supp table 1 
#should already be saved in working directory (see 1_getBCChemsynonyms.R)
BCrelList <- read.xlsx("CombinedSuppTables_rev2.xlsx", sheet = 4, startRow = 2)

#extract just the chemicals, will bring back biol activities later
BCrelchems <- BCrelList %>% 
  select(CASRN:preferred_name) %>% 
  filter(CASRN != "X")

## glossary matching CASRNs to DTXSIDs and chem names
# downloaded version 2021r1 on Jan 19, 2022 from CompTox Dashboard 
# https://epa.figshare.com/articles/dataset/Chemistry_Dashboard_Data_DSSTox_Identifiers_Mapped_to_CAS_Numbers_and_Names/5588566
chemids <- read.csv("DSSTox_Identifiers_and_CASRN_2021r1.csv") %>%
  rename(CASRN = casrn, DTXSID = dtxsid, preferred_name = preferredName) %>% 
  select(CASRN, DTXSID, preferred_name)%>% 
  mutate(preferred_name = ifelse(CASRN == "120-80-9", "1,2-Benzenediol", preferred_name))


# need to make chemids glossary all lowercase for matching to FDA drug database
lowercase_chemids <- mutate(chemids, preferred_name = tolower(preferred_name))


#### EPA CPDat #### 
CPDat_BCChems <- read.csv("outputs/CPDatcombined_list_func_comp.csv")

#### EPA ExpoCast ####
# ExpoCast modeled exposure data in Ring 2019 Supplemental Table 1 DOI: 10.1021/acs.est.8b04056
#    Computational predictions of chemical uses/exposure sources, production volume, and median intake
ExpoCast <- read.table("Ring_SupTable-all.chem.preds-2018-11-28.txt", header = TRUE, sep = ",") %>% 
  select(CAS, dsstox_substance_id, Substance_Name, Pathway) %>% 
  rename(DTXSID = dsstox_substance_id, CASRN = CAS, chemname = Substance_Name) %>% 
  mutate(Pathway = ifelse(grepl('All Four', Pathway, fixed = TRUE), 
                                 'Ind., Cons., Pest., Diet', Pathway)) %>% 
  separate(Pathway, into = paste0("source", 1:4), sep = ",") %>% 
  pivot_longer(cols = c(source1:source4)) %>% 
  rename(sources = value) %>% 
  filter(sources != "NA" & sources != "Unknown") %>% 
  mutate(sources = case_when(grepl('Cons.', sources, fixed = TRUE) ~ "Consumer", 
                             grepl('Pest.', sources, fixed = TRUE) ~ "Pesticide", 
                             grepl('Diet', sources, fixed = TRUE) ~ "Diet", 
                             TRUE ~ sources)) %>% 
  select(-name) %>% 
  pivot_wider(names_from = sources, values_from = sources) %>%
  select(CASRN, DTXSID, chemname, Consumer, Diet, Pesticide) %>%
  rename(Diet_exp = Diet, Consumer_exp = Consumer, Pesticide_exp = Pesticide) %>%
  mutate(Consumer_exp = ifelse(!is.na(Consumer_exp), 'ExpoCast', Consumer_exp),
         Diet_exp = ifelse(!is.na(Diet_exp), 'ExpoCast', Diet_exp),
         Pesticide_exp = ifelse(!is.na(Pesticide_exp), 'ExpoCast',Pesticide_exp))
         
write_csv(ExpoCast, "outputs/ExpoCast.csv")

ExpoCast_BCChems <- inner_join(BCrelchems, ExpoCast, by = "CASRN") %>% 
  select(-c(DTXSID.y, chemname)) %>% 
  rename(DTXSID = DTXSID.x)

write_csv(ExpoCast_BCChems, "outputs/ExpoCast_BCChems.csv")


#### EPA PPIS pesticides ####
# EPA Pesticide Product Information System files downloaded February 1, 2025 from 
#   https://www.epa.gov/ingredients-used-pesticide-products/ppis-download-product-information-data
#   (website last updated Jan 29, 2025)
# Note that original chemname, product, and prod24c files were coded as ANSI. 
#   Due to issues parsing ANSI in R, these files were opened in Notepad and re-saved in UTF format

##### pesticide chemical identifiers #####

#CAS numbers
chemcas <- read.delim2("chemcas_PPIS_20250201.txt", header = FALSE, quote = "") %>% 
  separate(V1, c("PC_CODE","CAS_NR"), 6, TRUE) %>%
  mutate(CASRN = str_remove(paste(str_sub(CAS_NR, 1, 7), "-", str_sub(CAS_NR, 8,9), 
                            "-", str_sub(CAS_NR, 10, 10), sep = ""), "^0+"))

#name of ingredient
chemname <- read.delim2("chemname_PPIS_20250201.txt", header = FALSE, quote = "") %>%
  separate(V1, c("PC_CODE", NA, "PC_NAME", NA), c(6,26,296), TRUE)

#ingredients w/ CASRN
pestchem <- full_join(chemcas, chemname, by = "PC_CODE", relationship = "many-to-many") %>% 
  select(CASRN, PC_CODE, PC_NAME)

##### FIFRA Sect 3 regular pesticides #####
# name and % of active ingredient in product
formula <- read.delim2("formula_PPIS_20250201.txt", header = FALSE, quote = "") %>% 
  separate(V1, c("REG_NR", "PC_CODE", NA), c(11,17), TRUE)

#products and approvals
product <-  read.delim2("product_PPIS_20250201.txt", header = FALSE, quote = "") %>% 
  separate(V1, c("REG_NR", NA, "CAN_DATE", NA, "RUP_FLAG", NA), c(11, 22, 26, 102, 103, 106), TRUE) %>%
  unique()

#product formulations
prodform <- full_join(formula, product, by = "REG_NR", relationship = "many-to-many")

#join all section 3 and indicate cancellation status
prod_ingreds <- left_join(prodform, pestchem, relationship = "many-to-many") %>% 
  mutate(Approval = ifelse(CAN_DATE == "0000", "Current", "Canceled")) %>% 
  select(PC_CODE, CASRN, PC_NAME, Approval) %>%
  unique() 

##### FIFRA Sect 24 special need pesticides #####  
S24_product <-  read.delim2("prod24c_PPIS_20250201.txt", header = FALSE, quote = "") %>% 
  separate(V1, c("M24C_SLN", NA, "REG_NR", NA, "TOX_CODE", "SLN_TYPE", "SLN_NEED", "SLN_USE", "RUP_FLAG", NA), 
           c(8,14,25,27,28,37,38,39,40), TRUE)  %>%
  unique()

S24_formula <- read.delim2("form24c_PPIS_20250201.txt", header = FALSE, quote = "") %>% 
  separate(V1, c("M24C_SLN", "PC_CODE", NA), c(8,14), TRUE)
  
S24_prod_ingreds <- full_join(S24_formula, S24_product) %>% 
  left_join(pestchem, relationship = "many-to-many")%>% 
  mutate(Approval = "Special_need") %>% 
  select(-c(M24C_SLN, SLN_TYPE:SLN_USE)) %>% 
  unique()

##### combine section 3 regular pesticides with section 24 special use ones #####
# Active ingredients classified as Current if they have any currently registered use
#    Special_need if they have any 24c listings
#    Canceled if all products with the ingredient have been canceled
PPIS_pest_ingreds <- full_join(prod_ingreds, S24_prod_ingreds) %>% 
  #PC_NAME includes names of formulations, but the CASRN corresponds to the active ingredient (e.g., weedex = atrazine) 
  select(CASRN, Approval) %>%
  filter(CASRN != "NA-NA-NA") %>% #given to biological organisms like bacteria
  unique() %>% 
  pivot_wider(names_from = Approval, values_from = Approval) %>%
  mutate(Pesticide_Approval = coalesce(Current, Special_need, Canceled), 
         Pesticide_Approval = paste0("EPA_", Pesticide_Approval)) %>%
  left_join(chemids) %>% 
  select(CASRN, DTXSID, preferred_name, Pesticide_Approval) %>%
  unique()

write_csv(PPIS_pest_ingreds, "outputs/PPIS_pest_ingreds.csv")


#### EPA inert pesticide ingredients ####
# EPA list of chemicals cleared for use as inert ingredients in pesticides (food and nonfood) before Feb 1, 2024
#    downloaded from https://ordspub.epa.gov/ords/pesticides/f?p=INERTFINDER:1::::1:: on Sep 26, 2025
pestinerts_pre2024 <- read.csv("EPA_pesticideinerts_food_non-food.csv")%>% 
  filter(CAS.Reg..No. != "" & CAS.Reg..No. != " ") %>% 
  separate(col = CAS.Reg..No., into = paste0("CASRN", 1:6), sep = "; ") %>%
  pivot_longer(cols = c(CASRN1:CASRN6), names_to = "cas", values_to = "CASRN", values_drop_na = TRUE) %>% 
  select(-cas) %>% 
  mutate(EPA_inert = "EPA_inert_approved")

# EPA list of chemicals cleared for use as pesticide inerts on or after Feb 1, 2024 posted on 
#    https://www.epa.gov/pesticide-registration/individual-inert-ingredient-database 
#scrape data table with rvest package on October 7, 2025 (site says last updated Sept 5, 2025)

pestsite <- read_html("https://www.epa.gov/pesticide-registration/individual-inert-ingredient-database")

pestinerts_postFeb2024 <- pestsite %>% 
  html_table() %>% 
  as.data.frame() %>% 
  slice(-1) %>% 
  separate(col = `CAS.Number`, into = paste0("CASRN", 1:3), sep = "; ") %>% 
  pivot_longer(cols = c(CASRN1:CASRN3), names_to = "cas", values_to = "CASRN", values_drop_na = TRUE) %>% 
  select(CASRN) %>% 
  unique()  %>% 
  mutate(EPA_inert = "EPA_inert_approved")

# inert pesticide ingredients removed from approved listing in 2016
#    Posted here on Dec 14, 2016: https://www.regulations.gov/document/EPA-HQ-OPP-2014-0558-0056
#    downloaded Aug 13, 2025
pestinerts_notapproved <- read.csv("EPA_2016_pestinert_approvalremoved.csv") %>% 
  rename("CASRN" = 2) %>% 
  select(CASRN, Chemical.Name) %>% 
  mutate(EPA_inert = "EPA_inert_notapproved")

pestinerts <- list(pestinerts_pre2024, pestinerts_postFeb2024, pestinerts_notapproved)  %>% 
  reduce(full_join, by = "CASRN") %>%
  #isobutyl acetate and isoamyl acetate are on both the pre-2024 approved list AND the 2016 not approved list; 
  #   not sure what that means, but neither are BC-Chems so not gonna worry about it
  #There are also 3 chemicals on the post-2024 approved list AND the 2016 not approved; 
  #   2024 more recent so should supersede 2016 delisting
  mutate(chemical = coalesce(Ingredient.Name, Chemical.Name), 
         #prioritize post-2024 approval, pre-2024 approval, then 2016 delisted
         EPA_inert = coalesce(EPA_inert.y, EPA_inert.x, EPA_inert)) %>% 
  select(CASRN, chemical, EPA_inert)


write_csv(pestinerts, "outputs/pest_inert_ingreds.csv")


#### FDA drug ingredients ####

# FDA Orange book of active ingredients in products downloaded Sept 26, 2025 from 
#    https://www.fda.gov/drugs/drug-approvals-and-databases/orange-book-data-files
#    site says content current as of Feb 14, 2025
drugactives <- read.delim("orangebook_products_20250926.txt", sep = "~") %>% 
  #this database doesn't give CASRNs or DTXSIDs, so the best we can do is match by ingredient name
  select(Ingredient, Type) %>% 
  #most drugs have multiple ingredients - separate each one
  separate(col = Ingredient, into = paste0("Drug", 1:13), sep = ";") %>% 
  pivot_longer(cols = c(Drug1:Drug13), names_to = "dr", values_to = "Drug", values_drop_na = TRUE) %>% 
  select(-dr) %>% 
  unique() %>% 
  mutate(Drug = str_trim(Drug)) %>% 
  mutate(preferred_name = tolower(Drug)) %>% 
  #fix a bunch of drug names spelled differently in lowercase_chemids so we can get CASRNs
  mutate(preferred_name = case_when(str_detect(preferred_name, "ethinyl") ~ '17alpha-ethinylestradiol', 
                                    preferred_name == "estradiol" ~ "17beta-estradiol",
                                    str_detect(preferred_name, "norlestrin") ~ "norlestrin",
                                    str_detect(preferred_name, "mitomycin") ~ "mitomycin c",
                                    str_detect(preferred_name, "doxorubicin") ~ "doxorubicin",
                                    str_detect(preferred_name, "griseofulvin") ~ "griseofulvin",
                                    str_detect(preferred_name, "azacitidine") ~ "5-azacytidine",
                                    str_detect(preferred_name, "indomethacin") ~ "1-(p-chlorobenzoyl)-5-methoxy-2-methyl-indole-3-acetic acid",
                                    str_detect(preferred_name, "hydroxyprogesterone caproate") ~ "17-((1-oxohexyl)oxy)pregn-4-ene-3,20-dione",
                                    str_detect(preferred_name, "disulfiram") ~ "tetraethylthiuram disulfide",
                                    str_detect(preferred_name, "phenylbutazone") ~ "4-butyl-1,2-diphenyl-3,5-pyrazolidinedione",
                                    str_detect(preferred_name, "methyltestosterone") ~ "17-methyltestosterone",
                                    TRUE ~ preferred_name)) %>% 
  left_join(lowercase_chemids, by = "preferred_name") %>% 
  select(CASRN, Type) %>% 
  pivot_wider(names_from = Type, values_from = Type) %>% 
  mutate(FDAdrug = case_when(str_detect(RX, "RX") & str_detect(OTC, "OTC") ~ "FDA_Rx_OTC",
                             str_detect(RX, "RX") ~ "FDA_Rx",
                             str_detect(OTC, "OTC") ~ "FDA_OTC",
                             str_detect(DISCN, "DISCN") ~ "FDA_DiscontinuedRx",
                             TRUE ~ "check")) %>% 
  select(CASRN, FDAdrug) %>% 
  filter(!is.na(CASRN) & CASRN != "") %>% 
  unique() 

# FDA's Inactive Ingredients Database downloaded Sep 26, 2025, website says content current as of July 18 2025
#   download site: https://www.fda.gov/drugs/drug-approvals-and-databases/inactive-ingredients-database-download
druginerts <- read.csv("IIR_OCOMM_20250718.csv") %>% 
  mutate(CASRN = ifelse(nchar(CAS_NUMBER) == 5,
                        str_replace(CAS_NUMBER, "(\\d{2})(\\d{2})(\\d{1})", "\\1-\\2-\\3"),
                        str_replace(CAS_NUMBER, "(\\d{3,5})(\\d{2})(\\d{1})", "\\1-\\2-\\3"))) %>%
  #fix a CASRN synonym for methylene blue
  mutate(CASRN = ifelse(CASRN == "7220-79-3", "61-73-4", CASRN),
         FDAinert = "FDA_Inactive") %>% 
  select(CASRN, FDAinert) %>% 
  unique()


#FDA list of Over-the-counter active ingredients as of April 7, 2010
#   downloaded from https://www.fda.gov/media/75750/download on April 3, 2025

#get chemical names from the pdf via string cleaning
otc_names <- pdf_text("OTC-Active-Ingredient-Alphabetical-Listing.pdf") %>%
  lapply(strsplit, "\n") %>%
  unlist() %>%
  str_split_i("[ \t]{3,}", 2) 
 
otc_df <- as.data.frame(otc_names)

#get identifiers from names using ctxR (EPA package accessing comptox dashboard)
register_ctx_api_key(key = '5cec4adc-baa0-43ce-8f5e-d7b0da88eb8f')
otc_ids <- chemical_equal_batch(otc_names)

otc_format <- as.data.frame(otc_ids[[1]]) %>% 
  rename(CASRN = 1) %>%
  unique() %>%
  mutate(OTC = "FDA_OTC_2010")

write.csv(otc_format, "outputs/OTC.csv")

#Merge together active, inert, and OTC drug ingredients
FDAdrugs <- list(drugactives, druginerts, otc_format) %>%
  reduce(full_join, by = "CASRN") %>% 
  unite("FDAdrug", FDAdrug, OTC, FDAinert, sep = ", ", na.rm = TRUE) %>% 
  unique()

write_csv(FDAdrugs, "outputs/FDAdrugs.csv")


#### FDA Substances added to food ####
# Downloaded from http://www.cfsanappsexternal.fda.gov/scripts/fdcc/?set=FoodSubstances
# Last updated Feb 13 2025; Downloaded Sep 26, 2025

foodsubstances <- read.csv("foodsubstances20250926.csv", skip = 4) %>% 
  rename(CASRN = `CAS.Reg.No..or.other.ID.`) %>% 
  mutate(FoodSource = case_when(str_detect(Substance, "EXCEPTIONS") ~ "FDA_prohib_with_exceptions",
                                str_detect(Substance, "PROHIBITED") ~ "FDA_prohibited", 
                                str_detect(Substance, "DELISTED") ~ "FDA_delisted", 
                                TRUE ~ "FDA")) %>% 
  mutate(CASRN = str_trim(CASRN)) %>% 
  select(CASRN, Substance, FoodSource)


#### Water disinfection byproducts ####
# Downloaded from CompTox dashboard Jan 18, 2023: https://comptox.epa.gov/dashboard/chemical-lists/DBP
# List of 622 chemicals published in Richardson book chapter 2011, updated in CompTox Mar 3, 2020

DBPlist <- read.csv("Chemical List DBP-2023-01-18.csv") %>% 
  select(CASRN, PREFERRED.NAME) %>% 
  rename(preferred_name = PREFERRED.NAME) %>% 
  mutate(DBP = "waterDBP")

# Add't'l chems gleaned from Richardson 2007, DOI: 10.1016/j.mrrev.2007.09.001
otherDBPs <- data.frame(c("76-06-2", "77439-76-0", "55-18-5"), 
                        c("Trichloronitromethane", "3-Chloro-4-(dichloromethyl)-5-hydroxy-2(5H)-furanone", 
                          "N-Nitrosodiethylamine")) %>%
  mutate(DBP = "waterDBP")

colnames(otherDBPs) <- c("CASRN", "preferred_name", "DBP")

DBPs <- full_join(DBPlist, otherDBPs)

####### Complete exposure sources #######
# Join, condense, and organize all exposure sources (some already crossed w/ BC-Chem list, some not)
ExposureSources <- list(CPDat_BCChems, ExpoCast_BCChems, PPIS_pest_ingreds, pestinerts, 
                        FDAdrugs, foodsubstances, DBPs) %>%
  reduce(full_join, by = "CASRN") %>%
  left_join(chemids, by = "CASRN") %>%  
  mutate(preferred_name = coalesce(preferred_name, preferred_name.x, preferred_name.y, 
                                   preferred_name.x.x, preferred_name.y.y, Substance, chemical),
         DTXSID = coalesce(DTXSID.y.y, DTXSID.x, DTXSID.y, DTXSID.x.x)) %>%
  select(CASRN, DTXSID, preferred_name, consumer:pharma, Consumer_exp:Pesticide_exp,
         FDAdrug, FoodSource, DBP, Pesticide_Approval, EPA_inert) %>%
  #need to add in BC-Chem list so we don't lose the naturally occurring dietary exposures not on above lists
  full_join(BCrelchems) %>% 
  unite(Consumer, c(consumer, Consumer_exp), sep = ", ", na.rm = TRUE) %>% 
  mutate(Consumer = ifelse(Consumer == "", "-", Consumer)) %>%
  unite(Diet, c(FoodSource, diet, Diet_exp), sep = ", ", na.rm = TRUE) %>% 
  mutate(Diet = case_when(str_detect(preferred_name, "Morin hydrate|Genistein|Enterolactone") ~ "flavonoid or phytoestrogen", 
                          str_detect(preferred_name, "Ptaquiloside|Ecdysone") ~ "bracken fern",
                          str_detect(preferred_name, "MeIQ|Trp-P-2") ~ "cooking byproduct",
                          str_detect(preferred_name, "Zearalenone|Ochratoxin A") ~ "mycotoxin",
                          Diet == "" ~ NA,
                          TRUE ~ Diet)) %>% 
  mutate(Pharma = coalesce(FDAdrug, pharma)) %>% 
  mutate(Pharma = ifelse(is.na(Pharma), "-", Pharma)) %>%
  unite(Pesticide, c(Pesticide_Approval, EPA_inert, pesticide, Pesticide_exp), sep = ", ", na.rm = TRUE) %>% 
  mutate(Pesticide = ifelse(Pesticide == "", "-", Pesticide)) %>%
  rename(Construction = construction) %>%
  unite(Drinking_Water, c(drinking_water, DBP), sep = ", ", na.rm = TRUE) %>%
  mutate(Drinking_Water = ifelse(Drinking_Water == "", "-", Drinking_Water)) %>%
  select(CASRN:preferred_name, Consumer, Diet, Drinking_Water, Construction, Pesticide, Pharma) %>% 
  mutate(across(.cols = Consumer:Construction, \(x) str_replace_na(x, replacement = "-"))) %>% 
  unique()

write_csv(ExposureSources, "outputs/ExposureSources.csv")


