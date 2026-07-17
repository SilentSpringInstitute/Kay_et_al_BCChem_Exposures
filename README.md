# Guiding risk reduction for breast cancer-relevant chemicals (BC-Chems): Chemical production volumes, sources, intake levels, emissions, and regulations
## Authors
Jennifer E. Kay1, Rashmi Shakti1, Jillian T. McEneaney1, Claudia Polsky2, Megan Schwarzman3,4, Ruthann A. Rudel1

1Silent Spring Institute, Newton, MA 
2University of California, Berkeley, School of Law, Berkeley, CA
3University of California, Berkeley, School of Public Health, Berkeley, CA
4University of California, San Francisco, Family and Community Medicine, San Francisco, CA

Corresponding author: Jennifer E. Kay, Silent Spring Institute, Newton, MA 02460, USA. kay@silentspring.org


### Programming language 
- R version 4.5.1

### Libraries
- tidyverse
- openxlsx
- stringr
- stringi
- rlang
- ctxR
- pdftools
- rvest
- RNHANES (install from the Silent Spring github "SilentSpringInstitute/RNHANES")
- pheatmap

### Inputs, outputs, and requirements
Input files should be saved in the parent working directory folder. Links to download most input files are provided in scripts and full citations can be found in the manuscript. Four input files that cannot be easily downloaded have been shared in this repository (NHANES analyte codes and the Clean Air Act list of Hazardous Air Pollutants with chemical identifiers). Create an output folder in the working directory to write files created in scripts. Several scripts require an API key to query the EPA Comptox Chemicals Dashboard with the ctxR package. APIs key can be requested by emailing ccte_api@epa.gov

### Running scripts
There are 9 R scripts associated with this publication:
- 1_getBCChemsynonyms.R: compiles a list of synonyms for BC-Chems using the ctxR package to access the CompTox Chemicals Dashboard
- 2_BCChem_prodvols_releases.R: compiles production volumes for 2019 from TSCA Chemical Data Reporting, quantifies cumulative industrial releases in the US from the 2024 Toxics Release Inventory, and quantifies cumulative air emissions in the US from the 2020 National Emissions Inventory. Required to run scripts 7 and 8.
- 3_BCChem_CPDat.R: classifies BC-Chems as present in consumer products, food, pesticides, drinking water, construction materials, or pharmaceuticals based on bulk data downloads from the EPA Chemicals and Products Database. Required to run scripts 4 and 7.
- 4_BCChem_exposuresources.R: additional classification of exposure sources for BCChems using EPA ExpoCast predictions, pesticide ingredient lists, and water disinfection byproduct lists; and FDA databases of drug ingredients and substances added to food. Required to run script 7.
- 5_BCChem_intakes_NHANES.R: compiles predicted median and upper-95th-credible interval on the median daily intake levels from EPA SEEM modeling; calculates detection frequencies and median and 95th percentile levels of NHANES analytes that map to BCChems. Required to run scripts 7 and 8.
- 6_BCChem_regulations.R: compiles lists of chemicals in the TSCA Inventory, TRI, Clean Air Act list of HAPs, SDWA National Priority Drinking Water Regulations, and Proposition 65. Required to run script 7.
- 7_BCChem_pv_sources_releases_levels_regs.R: compiles production volumes, environmental releases, exposure sources, predicted daily intake levels, and regulatory listings for BC-Chems; and creates supplemental tables for subsets of BC-Chems that meet different prioritization criteria. Must run scripts 2 through 6 first.
- 8_BCChem_highlights.R: data processing to arrive at numbers reported in the manuscript. Must run scripts 2 through 7 first.
- 9_RagerUnderstudiedBCexposures.R: compiles production volume, environmental release, predicted intake, and regulations data for 145 chemicals identified as being breast cancer-relevant by Julia Rager's laboratory. 
