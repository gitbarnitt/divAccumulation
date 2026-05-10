rm(list=ls())

# install neonUtilities from GitHub, should be installed at this point
#install_github("NEONScience/NEON-utilities/neonUtilities", dependencies=TRUE)

# load neonUtilities and other required packages 
library (neonUtilities)
library(devtools)
library(plyr)
library(dplyr)
library(stringr)
library(ggplot2)
#get NEON Plants library
library(neonPlants)
library(geoNEON)
library(lubridate)

####div data
dataProductID=as.character('DP1.10058.001')

div <- loadByProduct(dpID=dataProductID,
                     startdate = '2010-01', 
                     enddate = '2024-12',  
                     #site = sites,
                     #site = 'BLAN',
                     package = "expanded",
                     release = "current",
                     check.size = FALSE,
                     token = Sys.getenv('NEON_PAT')) # remove this line if you don't have a token, though everyone is encouraged to get one

# Turn all tables in the list to dataframe (DF) in the global environment, where name of table = name of DF. This is helpful because most functions require a DF as input. The list itself is still preserved when this command is run, for those few functions that actually need lists.
list2env(div, envir=.GlobalEnv)

data_stacked <- stackPlantPresence(
  divDataList = div)

##join unknown sp that have been updated
#something strange with one record, causing problems
div_morphospecies$morphospeciesID[div_morphospecies$siteID == "DSNY" & div_morphospecies$taxonID == "CYRE5" & div_morphospecies$morphospeciesID == 'Harold_2019'] <- "harold_KVM_2019"
div_morphospecies$identificationQualifier[div_morphospecies$siteID == 'JERC' & div_morphospecies$morphospeciesID == 'Duskull_2021'] <- 'cf. species'
div_morphospecies$identificationQualifier[div_morphospecies$siteID == 'JERC' & div_morphospecies$morphospeciesID == 'Angrypogon_2021'] <- 'cf. species'
div_morphospecies$taxonID[div_morphospecies$morphospeciesID == 'Red tipped poa_2018' & div_morphospecies$taxonID == 'POACEA'] <- 'ANMOA3'
div_morphospecies$scientificName[div_morphospecies$morphospeciesID == 'Red tipped poa_2018' & div_morphospecies$scientificName == 'Poaceae sp.'] <- 'Anthoxanthum monticola (Bigelow) Veldkamp ssp. alpinum (Sw. ex Willd.) Soreng'
div_morphospecies$identificationQualifier[div_morphospecies$siteID == 'JERC' & div_morphospecies$morphospeciesID == 'Hitchhikers guide_2019'] <- 'cf. variety'

div_morphospecies$taxonID[div_morphospecies$morphospeciesID == 'Lechea number 1_2021' & div_morphospecies$taxonID == 'LECHE'] <- 'LEMI'
div_morphospecies$scientificName[div_morphospecies$morphospeciesID == 'Lechea number 1_2021' & div_morphospecies$scientificName == 'Lechea sp.'] <- 'Lechea minor L.'

#claude version of join
#clean up duplicate like records on morph table
div_morphospecies <- div_morphospecies %>%
  select(siteID, morphospeciesID, taxonID, scientificName, 
         identificationQualifier, morphospeciesCreatedDate) %>%
  mutate(morphospeciesCreatedDate = ymd(morphospeciesCreatedDate)) %>%
  group_by(siteID, morphospeciesID) %>%
  arrange(desc(morphospeciesCreatedDate), !is.na(identificationQualifier), 
          .by_group = TRUE) %>%
  slice(1) %>%
  ungroup()

#join
divStacked <- data_stacked %>%
  left_join(
    div_morphospecies %>% 
      select(siteID, morphospeciesID, taxonID, scientificName, identificationQualifier),
    by = c("siteID", "morphospeciesID"),
    suffix = c("", "_morph")
  ) %>%
  mutate(
    taxonID = coalesce(taxonID_morph, taxonID),
    scientificName = coalesce(scientificName_morph, scientificName),
    identificationQualifier = coalesce(identificationQualifier_morph, identificationQualifier)
  ) %>%
  select(-ends_with("_morph"))

#some filtering:

divStacked <- divStacked %>%
  filter(plotType == "distributed")

divStacked <- divStacked %>%
  filter(targetTaxaPresent == "Y")


saveRDS(divStacked, "C:/Users/dbarnett/OneDrive - Battelle Ecology/optimizationAccumulation/data/accumData.rds")

write.csv(divStacked, "C:/Users/dbarnett/OneDrive - Battelle Ecology/optimizationAccumulation/data/accumData.csv", row.names = FALSE)
