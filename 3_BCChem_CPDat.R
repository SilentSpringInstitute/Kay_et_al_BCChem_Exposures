# AUTHOR: Jennifer Kay, with input from Rashmi Shakti
# PURPOSE: classify sources of exposure to BCChems using EPA's Chemicals and Products Database (CPDat)
#          CPDat data release v 4.1 (June 2025), ChemExpo v 0.1.1: https://comptox.epa.gov/chemexpo/get_data/
# last update: 2026-07-10
# written in version: 4.5.1

library(tidyverse)
library(stringr)

# Assign the working directory to location with input data files
setwd("C:/Silent Spring Dropbox/1. Central_Files/Articles_Abstracts/SSI-Articles/Updated breast cancer list 2021/Exposures Data Sources")

options(stringsAsFactors = FALSE)
options(scipen=999)

#### functions and inputs ####
#selecting the preferred name of a chemical and putting in missing CAS #s
add_missing_CAS <- function(l) {
fixed_l <- l %>% 
    mutate(preferred_name = ifelse(Curated.Chemical.Name == "", Raw.Chemical.Name, Curated.Chemical.Name),
           preferred_name = tolower(preferred_name)) %>% 
    left_join(lowercase_chemids, by = "preferred_name") %>% #add in missing CASRN/DTXSID
    mutate(CASRN = case_when(is.na(CASRN) & Curated.CAS == "" ~ Raw.CAS,
                             is.na(CASRN) ~ Curated.CAS,
                             TRUE ~ CASRN)) %>% 
    left_join(chemids, by = "CASRN")

return(fixed_l)
}

#data formatting
unredun <- function(l, cat) {
clean_l <- l %>%
    select(CASRN:preferred_name, any_of(c('consumer', 'diet', 'construction', 'industrial', 'pesticide', 'pharma', 'drinkingwater'))) %>%
    pivot_longer(cols = any_of(c('consumer', 'diet', 'construction', 'industrial', 'pesticide', 'pharma', 'drinkingwater')), names_to = "expsource", values_drop_na = TRUE) %>% 
    select(-expsource) %>% 
    distinct() %>% 
    pivot_wider(names_from = value, values_from = value)

return(clean_l)
}

## Combined MC + E/P-up + ER-agonist list of BC-relevant chemicals published in Kay et al EHP 2024 DOI: 10.1289/EHP13233
BCrelchems <- read.csv("BCRelList.csv") %>% select(CASRN:preferred_name)

## glossary matching CASRNs to DTXSIDs and chem names
# downloaded version 2021r1 on Jan 19, 2022 from CompTox Dashboard 
# https://epa.figshare.com/articles/dataset/Chemistry_Dashboard_Data_DSSTox_Identifiers_Mapped_to_CAS_Numbers_and_Names/5588566
chemids <- read.csv("DSSTox_Identifiers_and_CASRN_2021r1.csv") %>%
  rename(CASRN = casrn, DTXSID = dtxsid, preferred_name = preferredName) %>% 
  select(CASRN, DTXSID, preferred_name) %>% 
  # some characters show up weird for 1,2-benzenediol
  mutate(preferred_name = ifelse(CASRN == "120-80-9", "1,2-Benzenediol", preferred_name))

# need to make chemids glossary all lowercase for matching to list presence
lowercase_chemids <- mutate(chemids, preferred_name = tolower(preferred_name))


#### ChemExpo List Presence #### 
# Downloaded List Presence Data from https://comptox.epa.gov/chemexpo/get_data/ Sep 17, 2025
# CPDat data release v 4.1 (June 2025), ChemExpo v 0.1.1
listpres_orig <- read.csv("ChemExpo_bulk_list_presence_chemicals_20250917.csv")

#make a dataframe using the helpful bits from listpres_orig
listpres <- add_missing_CAS(listpres_orig) %>% 
  #Note: CASRN but no DTXSID or preferred_name.y = no EPA identifiers
  #Note: Thousands of things with names but not CASRNs can't be matched to EPA identifiers (all names are problematic for different reasons)
  select(CASRN, DTXSID, preferred_name.y, Reported.Function, Harmonized.Function, 
         Keyword.Set, Organization, Data.Document.Title, Data.Document.Subtitle) %>% 
  filter(CASRN != "" & !is.na(preferred_name.y)) %>% 
  #Kristin Isaacs (EPA) confirmed that "nondetect" keyword = chemical not present media listed
  filter(!str_detect(Keyword.Set, "nondetect|banned|prohibited") & 
           !str_detect(Data.Document.Title, "Withdrawn|Illicit|EPARs") &   # also delete illegal, withdrawn, and veterinary drugs
           # exclude UK, Belgian, & Canadian drinking water. Other entries from international sources could be imported
           !str_detect(Organization, "Inspectorate|Belgaqua|Health Canada"))   

#narrow down to just BCChems in listpres to make categorization easier/more focused
listpres_BCChemsonly <- inner_join(BCrelchems, listpres, by = c("CASRN", "DTXSID"))

#did a bunch of iteration to develop categorization schema and checked validity w/ Kristin Isaacs from EPA
BCChem_listpres_cats <- listpres_BCChemsonly %>% 
  mutate(consumer = ifelse(
    #if Data.Document.Title contains "High Concern," that means it's on a state's list 
    #   of chems of high concern and not an indicator of presence in any product
    !str_detect(Data.Document.Title, "High Concern") & 
    str_detect(Keyword.Set, "consumer|Personal|[Tt]oy|children|care|Arts") |
      str_detect(Keyword.Set, "appliance|Furniture|SCIL|[Hh]ome|smoking|Batteries") |
      str_detect(Keyword.Set, "Packaging|[Vv]ehicle|Cleaning") |
      str_detect(Data.Document.Title, "toy"), 
    "list_consumer", NA), 
    
    diet = ifelse(
      str_detect(Keyword.Set, "animal_products|baby_food|general_foods") |
        str_detect(Keyword.Set, "additives food|food_additive|EAFUS|dairy") |
        str_detect(Keyword.Set, "grain|fruits|legume|nuts|CEDI") |
        str_detect(Harmonized.Function, "nutrient"), 
      "list_diet", NA), 
    
    drinkingwater = ifelse(str_detect(Keyword.Set, "drinking_water"), "list_drinking_water", NA),
    
    construction = ifelse(str_detect(Keyword.Set, "Construction"), "list_construction", NA), 
    
    pesticide = ifelse(str_detect(Keyword.Set, "[Pp]esticide") |
                         str_detect(Reported.Function, "icide"), "list_pest", NA),
    
    pharma = ifelse(
      (str_detect(Keyword.Set, "[Pp]harma") &
         #exclude drugs used from other countries, since this paper is about the US and 
         #    any international drugs would have to go through FDA approval
         #also exclude things coded as pharmaceuticals in the 
         !str_detect(Keyword.Set, "Canada|Europe") &
         #Also exclude things in the 2019 Harmonized Tariff Schedule of the United States 
         #     Pharmaceutical Appendix because it lists many pesticides that are not
         #     human pharmaceuticals (including long-banned pesticides like dieldrin, DDT, and others)
         !str_detect(Data.Document.Subtitle, "Pharmaceutical Appendix")) |
        str_detect(Harmonized.Function, "[Pp]harma"), 
      "list_pharma", NA)) %>% 
  distinct() 

write_csv(BCChem_listpres_cats, "outputs/BCChem_listpres.csv")


#### ChemExpo Functional Use data ####
# Downloaded Function Data from https://comptox.epa.gov/chemexpo/get_data/ Sep 17, 2025
# CPDat data release v 4.1 (June 2025), ChemExpo v 0.1.1
functional_orig <- read.csv("ChemExpo_bulk_functional_uses_20250917.csv")

functional <- add_missing_CAS(functional_orig) %>% 
  #filter out things w/o EPA-recognized identifiers or that are prohibited/discontinued/not used
  filter(CASRN != "" & !is.na(preferred_name.y) & 
           !str_detect(preferred_name.y, "PROHIB") & 
           !str_detect(Data.Document.Title, "Prohib|do not use|[Dd]iscont|DISCONT")) %>%
  select(CASRN, DTXSID, preferred_name.y, Reported.Functional.Use:Component, 
         Data.Source, Data.Document.Title, Data.Type) 

functional_BCChemsonly <- inner_join(BCrelchems, functional, by = c("CASRN", "DTXSID")) %>% 
  select(-preferred_name.y)

#set up categorization scheme 
BCChem_functional_cats <- functional_BCChemsonly %>% 
  mutate(consumer = ifelse(
    #these are companies that sell products that can be purchased by consumers in stores or online
    #   or databases of chems used in products
    str_detect(Data.Source, "Cleaning|Church|Clorox|CosIng|Danish|Environ|IFRA") |
      str_detect(Data.Source, "Johnson|Method|Palmolive|Proctor|Published|RB|Safer")|
      str_detect(Data.Source, "Seventh|Simple|Sun|Turtle|Unilever|Vi-Jon"), 
    "func_consumer", NA),
    
    diet = ifelse(
      str_detect(Data.Document.Title, "Fl@vis|Food") | 
        str_detect(Harmonized.Functional.Use, "Food") |
        #USDA entries are either pesticides residues in food (included) or in drinking water/groundwater/untreated water (excluded)
      (str_detect(Data.Source, "USDA") & !str_detect(Data.Document.Title, "[Dd]rink|Ground|GROUND|Untreated")), 
      "func_diet", NA),
    
    construction = ifelse(
      #Health = Health Product Declaration Collaborative and Healthy Stuff (only HS BCChem entries are PVC carpet backing)
      str_detect(Data.Source, "Health|Tarkett"),
      "func_construction", NA),
    
    pesticide = ifelse(
      str_detect(Harmonized.Functional.Use, "Biocide") |
        str_detect(Reported.Functional.Use, "icide|insect") |
        str_detect(Data.Document.Title, "icide|DISINFECT|[Dd]isinfect|SANITIZ|[Ss]anitiz"),
      "func_pest", NA),
    
    pharma = ifelse(
      str_detect(Harmonized.Functional.Use, "Pharma") |
        str_detect(Reported.Functional.Use, "Dietary Supplement") |
        str_detect(Data.Document.Title, "MUCINEX|DELSYM|STREPSILS|LANACANE|AIRBORNE|CEPACOL|DIGESTIVE|SCHIFF"),
      "func_pharma", NA),
    
    drinkingwater = ifelse(str_detect(Data.Document.Title, "[Dd]rink|DRINK|Community"), "func_drinking_water", NA)) %>% 
  distinct() 

write_csv(BCChem_functional_cats, "outputs/BCChem_functional.csv")


#### ChemExpo Composition data ####
# Downloaded Function Data from https://comptox.epa.gov/chemexpo/get_data/ Sep 17, 2025
# CPDat data release v 4.1 (June 2025), ChemExpo v 0.1.1
composition_orig <- read.csv("ChemExpo_bulk_composition_chemicals_20250917.csv") 

# Downloaded Composition Data from https://comptox.epa.gov/chemexpo/get_data/ Mar 19, 2025
# composition_orig <- read.csv("ChemExpo_bulk_composition_chemicals_20250319.csv") 

composition <- add_missing_CAS(composition_orig) %>% 
  select(CASRN, DTXSID, preferred_name.y, Data.Source, Data.Document.Title, Data.Document.Subtitle, 
         Product.Name:PUC.Classification.Method, Component) 

composition_BCChemsonly <- inner_join(BCrelchems, composition, by = c("CASRN", "DTXSID")) %>% 
  #filter out things that are discontinued/not used
  filter(!str_detect(Data.Document.Title, "[Dd]iscont|DISCONT") & 
           #filter out things with "automatic" PUC classification, these were not curated and contain 
           #a bunch of errors - like cosmetics with the word "camera" classified as camera batteries
           !str_detect(PUC.Classification.Method, "Automatic") &
           # Laboratory supplies PUC makes lots of categorizations difficult, remove
           !str_detect(PUC.General.Category, "Laboratory")) %>% 
  select(-c(DTXSID, preferred_name.y)) %>% 
  unique()

BCChem_comp_cats <- composition_BCChemsonly %>% 
  mutate(consumer = ifelse(
    #these companies all make consumer products
    str_detect(Data.Source, "Church|Clorox|Environ|Johnson|Method|Palmolive|Proctor") |
      str_detect(Data.Source, "RB|Seventh|Simple|Sun|Turtle|Unilever|Vi-Jon") |
      #set conditions for these companies to only get consumer-grade products (others are industrial-grade)
      (str_detect(Data.Source, "Gojo") & PUC.Kind == "Formulation") |
      #note vehicle can't be a term for General.Category because many entries are for body repair - not something regular consumers would buy
      (str_detect(Data.Source, "Zep") & str_detect(PUC.General.Category, "Vehicle")) | 
      #ID PUCs specific to consumer products
      str_detect(PUC.General.Category, "Arts|house|Home|Furniture|Personal|Sports|yard") |
      #Pet PUC only works if Data.Source is not SIRI, those are animal agriculture & euthanasia
      (str_detect(PUC.General.Category, "Pet") & Data.Source != "SIRI") |
      #car in product family for boat & auto care, carpets, and body care 
      str_detect(PUC.Product.Family, "car|computer|ink") |
      #these products are home-use pesticides or bug sprays
      str_detect(Product.Name, "scotts|[Ff]lea") |
      #roach killers
      (str_detect(Product.Name, "[Rr]oach") & !str_detect(Product.Name, "approach")),
    "comp_consumer", NA),
    
    construction = ifelse(
      #Some personal care products from Environ. Working Group miscoded as PUC.Gen.Cat Construction, otherwise ok
      (str_detect(PUC.General.Category, "Construction") & !str_detect(Data.Source, "Environmental")) |
        #many "Home maintenance" things are construction materials that can be bought at hardware stores
        #but many personal care products are miscoded due to product name keywords, so exclude entries from Environmental Working Group
        (str_detect(PUC.General.Category, "Home maintenance") & 
           !str_detect(Data.Source, "Environmental") & 
           str_detect(PUC.Product.Family, "paint|caulk|adhesive|insulation|finish|concrete")) |
        #Health Product Declaration Collaborative is a construction industry resource, Tarkett makes construction materials
        str_detect(Data.Source, "Health Product|Tarkett") |
        #exclude Declare/Living Future furniture entries, all remaining are construction
        (str_detect(Data.Source, "Declare") & !str_detect(PUC.General.Category, "Furniture")), 
    "comp_construction", NA),
    
    pesticide = ifelse(
      str_detect(Data.Source, "ECRI") | #all ECRI entries are EPA-registered pesticides
        str_detect(PUC.General.Category, "Pesticides") |
        str_detect(PUC.Product.Family, "icide") |
        str_detect(PUC.Product.Type, "icide|disinfectant|sanitizer|antiseptic") ,
      "comp_pest", NA),
    
    pharma = ifelse(
      # Note, Cannot categorize by PUC.General.Category = Medical/dental. Mostly things used in dentistry
      #     (e.g. orthodontia, making tooth molds) and lots of errors (like gasoline and body oil) 
      # Note these entries include chemicals used in pharmaceutical manufacture and may be present as unintended impurities
      (str_detect(PUC.General.Category, "drug") & 
         #Exclude things miscoded with pharmaceutical PUC.Product.Family
         #According to internet searches, BPA, BPAF, trifluralin, benfluralin, fenarimol, 
         #    1-methoxy-2-propanol, N-isopropyl-N'-phenyl-p-phenylenediamine, oryzalin, 
         #    and styrene are NOT used in pharmaceuticals
       !str_detect(preferred_name, "Bisphenol|fluralin|Fenarimol|1-Methoxy|phenylene|Oryzalin|Styrene")),
      "comp_pharma", NA)) %>% 
  distinct()

write_csv(BCChem_comp_cats, "outputs/BCChem_composition.csv")


#### combine final clean versions of list presence, functional use, and composition ####
combo_list <- list(BCChem_listpres_cats, BCChem_functional_cats, BCChem_comp_cats)

combo <- combo_list %>% 
  lapply(unredun) %>%
  reduce(full_join, by = "CASRN") %>% 
  mutate(DTXSID = coalesce(DTXSID.x, DTXSID.y), 
         preferred_name = coalesce(preferred_name.x, preferred_name.y, preferred_name)) %>% 
  #create single columns for each type of exposure source 
  mutate(consumer = ifelse((!is.na(list_consumer) | !is.na(func_consumer) | !is.na(comp_consumer)), "CPDat", NA),
         diet = ifelse((!is.na(list_diet) | !is.na(func_diet)), "CPDat", NA),
         pesticide = ifelse((!is.na(list_pest) | !is.na(func_pest) | !is.na(comp_pest)), "CPDat", NA),
         pharma = ifelse((!is.na(list_pharma) | !is.na(func_pharma) | !is.na(comp_pharma)), "CPDat", NA), 
         construction = ifelse((!is.na(list_construction) | !is.na(func_construction) | !is.na(comp_construction)), "CPDat", NA),
         drinking_water = ifelse(!is.na(list_drinking_water) | !is.na(func_drinking_water), "CPDat", NA)) %>%
  select(CASRN, DTXSID, preferred_name, consumer, diet, drinking_water, construction, pesticide, pharma) %>% 
  distinct()

write_csv(combo, "outputs/CPDatcombined_list_func_comp.csv")

