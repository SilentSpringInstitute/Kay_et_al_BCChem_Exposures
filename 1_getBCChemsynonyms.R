# AUTHOR: Jennifer Kay
# PURPOSE: get synonyms for for breast cancer-relevant chemicals (BC-Chems) 
#          identified in Kay et al EHP 2024, DOI: 10.1289/EHP13233, PMCID: PMC10777819
# last update: 2026-07-17
# written in version: 4.5.1

library(tidyverse)
library(openxlsx)
library(stringr)
library(rlang)
library(ctxR)


# Assign the working directory to location with input data files
#make sure this working directory contains a folder called "outputs"
setwd("yourpathhere")

options(stringsAsFactors = FALSE)
options(scipen=999)

## List of BC-Chems published in Kay et al EHP 2024 DOI: 10.1289/EHP13233, Supp table 1 
#download from https://pmc.ncbi.nlm.nih.gov/articles/PMC10777819/
#Save combined supplemental table file ("CombinedSuppTables_rev2.xlsx") in working directory 

BCrelList <- read.xlsx("CombinedSuppTables_rev2.xlsx", sheet = 4, startRow = 2) %>% 
  filter(CASRN != "X") %>%
  #create a column to highlight chemicals that are mammary carcinogens (MC) or 
  #    higher-confidence endocrine disruptors (EDC+). These are priorities based on biological hazard
  mutate(`MC/EDC+` = case_when(MammaryTumorEvidence == "MC" & EDC == "EDC+" ~ "MC, EDC+",
                               MammaryTumorEvidence == "MC" ~ "MC",
                               EDC == "EDC+" ~ "EDC+",
                               .default = NA)) 


#get identifiers from names using ctxR (EPA package accessing comptox dashboard)
#requires unique API key, can obtain by emailing ccte_api@epa.gov
register_ctx_api_key(key = 'yourpersonalAPIkey')

bcchem_ctxrsyno <- get_chemical_synonym_batch(BCrelList$DTXSID) %>% 
  select(dtxsid, valid, good, other)


make_synonym_columns <- function(df, cols = c("valid","good","other")) {
  # Ensure cols exist
  cols <- intersect(cols, names(df))
  if (length(cols) == 0) stop("No columns to process")
  
  # Build list-of-character-vectors per row, cleaned
  syn_list <- pmap(select(df, all_of(cols)), function(...) {
    v <- list(...)       # list of the list-elements
    v <- unlist(v)       # flatten; NULLs dropped
    if (length(v) == 0) return(character(0))
    v <- as.character(v)
    # drop explicit "NULL" strings and NA
    v <- v[!is.na(v) & !(v %in% c("NULL","Null","null"))]
    # drop CASRN-like (digits & punctuation only)
    v <- v[!str_detect(v, "^[[:digit:][:punct:]]+$")]
    v <- str_trim(v)
    if (length(v) == 0) return(character(0))
    unique(v)
  })
  
  # max synonyms across rows (at least 1 to avoid zero-column edge)
  maxn <- max(1L, max(lengths(syn_list), na.rm = TRUE))
  
  # turn list into a data.frame/tibble with Synonym1...Synonym[maxn]
  syn_df <- map_dfr(syn_list, function(vec) {
    # pad to maxn with NA_character_
    if (length(vec) < maxn) vec <- c(vec, rep(NA_character_, maxn - length(vec)))
    vec <- vec[seq_len(maxn)]
    as_tibble(set_names(as.list(vec), paste0("Synonym", seq_len(maxn))))
  })
  
  bind_cols(df, syn_df)
}

bcchemsynonym <- make_synonym_columns(bcchem_ctxrsyno, cols = c("valid","good","other")) %>% 
  select(-c(valid:other)) 

bcchem_synonyms <- left_join(BCrelList, bcchemsynonym, by = c("DTXSID" = "dtxsid")) %>% 
  select(-c(MammaryTumorRefs:P4up_CR, AUC.Agonist, AUC.Antagonist)) %>% 
  mutate(across(.cols = c(DTXSID:Genotoxicity), \(x) na_if(x, "-"))) %>% 
  unique()
  

write.xlsx(bcchem_synonyms, "outputs/Table_S3_BC-Chemsynonyms.xlsx", na = "")
