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





###eval morphs###
#evaluate many to many
checkMorphs <- div_morphospecies %>%
  group_by(siteID, morphospeciesID) %>%
  filter(n() > 1) %>%
  arrange(siteID, morphospeciesID, morphospeciesCreatedDate) 

checkMorphs

# Same siteID + morphospeciesID, different years in the morph table
collides <- div_morphospecies %>%
  mutate(year = year(morphospeciesCreatedDate)) %>%
  group_by(siteID, morphospeciesID) %>%
  summarise(n_years = n_distinct(year), 
            years = paste(sort(unique(year)), collapse = ","),
            .groups = "drop") %>%
  filter(n_years > 1)

collides


###year date###

# Cross-check year extracted from eventID against year extracted from endDate
# in the raw 1m2 plant diversity data.

library(dplyr)
library(stringr)

# Extract years two ways
year_check <- div_1m2Data %>%
  mutate(
    year_from_endDate = as.integer(format(endDate, "%Y")),
    # eventID format is expected to be "SITE.bout.year"
    year_from_eventID = as.integer(str_extract(eventID, "\\d{4}$"))
  )

# Summary of how often they match, mismatch, or are missing
year_check %>%
  mutate(
    status = case_when(
      is.na(year_from_endDate) & is.na(year_from_eventID) ~ "both NA",
      is.na(year_from_endDate)                            ~ "endDate NA only",
      is.na(year_from_eventID)                            ~ "eventID NA only",
      year_from_endDate == year_from_eventID              ~ "match",
      TRUE                                                ~ "mismatch"
    )
  ) %>%
  count(status) %>%
  mutate(pct = round(100 * n / sum(n), 3)) %>%
  print()

# If there are mismatches, show them grouped to see if they cluster
mismatches <- year_check %>%
  filter(
    !is.na(year_from_endDate),
    !is.na(year_from_eventID),
    year_from_endDate != year_from_eventID
  )

cat("\nNumber of mismatched rows:", nrow(mismatches), "\n\n")

if (nrow(mismatches) > 0) {
  # How are mismatches distributed across sites and years?
  cat("Mismatches by site:\n")
  mismatches %>%
    count(siteID, year_from_endDate, year_from_eventID) %>%
    arrange(desc(n)) %>%
    print(n = 50)
  
  # Are mismatches clustered in specific bouts or eventIDs?
  cat("\nMismatches by eventID (top 20):\n")
  mismatches %>%
    count(eventID, year_from_endDate) %>%
    arrange(desc(n)) %>%
    head(20) %>%
    print()
  
  # What's the magnitude of the difference?
  cat("\nDifference distribution (eventID year - endDate year):\n")
  mismatches %>%
    mutate(diff = year_from_eventID - year_from_endDate) %>%
    count(diff) %>%
    print()
  
  # Are mismatches concentrated near year boundaries (e.g., late-season
  # sampling that crosses calendar years)?
  cat("\nMonth distribution of endDate for mismatched rows:\n")
  mismatches %>%
    mutate(endDate_month = as.integer(format(endDate, "%m"))) %>%
    count(endDate_month) %>%
    print()
}

# Also useful: are there cases where eventID parsing fails entirely?
cat("\nRows where eventID does not end in 4 digits:\n")
year_check %>%
  filter(is.na(year_from_eventID), !is.na(eventID)) %>%
  count(eventID) %>%
  arrange(desc(n)) %>%
  head(20) %>%
  print()


# Extract years two ways
year_check <- div_10m2Data100m2Data %>%
  mutate(
    year_from_endDate = as.integer(format(endDate, "%Y")),
    # eventID format is expected to be "SITE.bout.year"
    year_from_eventID = as.integer(str_extract(eventID, "\\d{4}$"))
  )

# Summary of how often they match, mismatch, or are missing
year_check %>%
  mutate(
    status = case_when(
      is.na(year_from_endDate) & is.na(year_from_eventID) ~ "both NA",
      is.na(year_from_endDate)                            ~ "endDate NA only",
      is.na(year_from_eventID)                            ~ "eventID NA only",
      year_from_endDate == year_from_eventID              ~ "match",
      TRUE                                                ~ "mismatch"
    )
  ) %>%
  count(status) %>%
  mutate(pct = round(100 * n / sum(n), 3)) %>%
  print()

# If there are mismatches, show them grouped to see if they cluster
mismatches <- year_check %>%
  filter(
    !is.na(year_from_endDate),
    !is.na(year_from_eventID),
    year_from_endDate != year_from_eventID
  )

cat("\nNumber of mismatched rows:", nrow(mismatches), "\n\n")

if (nrow(mismatches) > 0) {
  # How are mismatches distributed across sites and years?
  cat("Mismatches by site:\n")
  mismatches %>%
    count(siteID, year_from_endDate, year_from_eventID) %>%
    arrange(desc(n)) %>%
    print(n = 50)
  
  # Are mismatches clustered in specific bouts or eventIDs?
  cat("\nMismatches by eventID (top 20):\n")
  mismatches %>%
    count(eventID, year_from_endDate) %>%
    arrange(desc(n)) %>%
    head(20) %>%
    print()
  
  # What's the magnitude of the difference?
  cat("\nDifference distribution (eventID year - endDate year):\n")
  mismatches %>%
    mutate(diff = year_from_eventID - year_from_endDate) %>%
    count(diff) %>%
    print()
  
  # Are mismatches concentrated near year boundaries (e.g., late-season
  # sampling that crosses calendar years)?
  cat("\nMonth distribution of endDate for mismatched rows:\n")
  mismatches %>%
    mutate(endDate_month = as.integer(format(endDate, "%m"))) %>%
    count(endDate_month) %>%
    print()
}

# Also useful: are there cases where eventID parsing fails entirely?
cat("\nRows where eventID does not end in 4 digits:\n")
year_check %>%
  filter(is.na(year_from_eventID), !is.na(eventID)) %>%
  count(eventID) %>%
  arrange(desc(n)) %>%
  head(20) %>%
  print()


###more validation###
library(dplyr)

# 1. Confirm nlcdClass is stable per plot across years.
#    If it isn't, NEON has updated the NLCD attribution mid-stream and we
#    need to talk about it before proceeding.
nlcd_drift <- divStacked %>%
  distinct(siteID, plotID, nlcdClass) %>%
  count(siteID, plotID) %>%
  filter(n > 1)

cat("Plots with multiple nlcdClass values across years:", nrow(nlcd_drift), "\n\n")
if (nrow(nlcd_drift) > 0) {
  cat("Distribution by site:\n")
  nlcd_drift %>%
    count(siteID, name = "n_drifting_plots") %>%
    arrange(desc(n_drifting_plots)) %>%
    print(n = Inf)
  
  cat("\nA few example drifting plots:\n")
  divStacked %>%
    semi_join(nlcd_drift %>% select(siteID, plotID), by = c("siteID", "plotID")) %>%
    distinct(siteID, plotID, nlcdClass) %>%
    arrange(siteID, plotID) %>%
    head(20) %>%
    print()
}

# 2. Confirm we have the cohort paper 2 used: 46 sites, 2013-2024.
divStacked %>%
  mutate(year = as.integer(format(as.Date(NA), "%Y"))) %>%   # placeholder; use endDate from raw if you have it
  distinct(siteID) %>%
  arrange(siteID) %>%
  pull(siteID) -> sites_present

cat("Number of sites in stacked data:", length(sites_present), "\n")
cat("D08 Dead Lake (DELA) present?:", "DELA" %in% sites_present, "\n")

# Year range — switch to using endDate if you stack it back in, or pull from
# the raw div_1m2Data if it's still available
if ("endDate" %in% names(divStacked)) {
  yr_range <- range(as.integer(format(divStacked$endDate, "%Y")), na.rm = TRUE)
  cat("Year range in data:", yr_range[1], "to", yr_range[2], "\n")
}

###site year bout number consistency checks###
# How many bouts per year at each site? Look for inconsistency.
divStacked %>%
  mutate(year = as.integer(stringr::str_extract(eventID, "\\d{4}$"))) %>%
  distinct(siteID, year, boutNumber) %>%
  count(siteID, year, name = "n_bouts") %>%
  group_by(siteID) %>%
  summarise(
    years    = n(),
    min_bouts = min(n_bouts),
    max_bouts = max(n_bouts),
    n_bout_modes = n_distinct(n_bouts),
    .groups = "drop"
  ) %>%
  filter(n_bout_modes > 1) %>%
  arrange(desc(n_bout_modes), siteID) %>%
  print(n = Inf)


library(dplyr)
library(tidyr)
library(stringr)

# Per (site, year) bout structure: which bout numbers exist, how many bouts
bout_structure <- divStacked %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  distinct(siteID, year, boutNumber) %>%
  arrange(siteID, year, boutNumber)

# 1. Which sites ever had more than one bout in a year?
multi_bout_site_years <- bout_structure %>%
  count(siteID, year, name = "n_bouts") %>%
  filter(n_bouts > 1)

cat("Site-years with more than one bout:\n")
print(multi_bout_site_years, n = Inf)

# 2. For those site-years, list the actual bout numbers present.
#    This is what tells us whether the "extra" bout is bout 1 (extra early
#    season) or bout 2 (extra late season), since some sites have done both.
cat("\nBout numbers present per multi-bout site-year:\n")
multi_bout_detail <- bout_structure %>%
  semi_join(multi_bout_site_years, by = c("siteID", "year")) %>%
  group_by(siteID, year) %>%
  summarise(
    bouts_present = paste(sort(unique(boutNumber)), collapse = ","),
    n_bouts       = n_distinct(boutNumber),
    .groups       = "drop"
  ) %>%
  arrange(siteID, year)
print(multi_bout_detail, n = Inf)

# 3. Wider table: site as rows, years as columns, cell = bouts present.
#    Easier to scan for "this site went from 1 bout to 2 bouts in year X".
cat("\nBout structure as wide table (rows = site, cols = year):\n")
bout_wide <- bout_structure %>%
  group_by(siteID, year) %>%
  summarise(
    bouts_present = paste(sort(unique(boutNumber)), collapse = ","),
    .groups       = "drop"
  ) %>%
  pivot_wider(
    names_from  = year,
    values_from = bouts_present,
    values_fill = "-"
  ) %>%
  arrange(siteID)
print(bout_wide, n = Inf, width = Inf)

# 4. Of all site-years (across the whole record) where the *first detection
#    in the year* is something other than boutNumber == 1, flag those.
#    These are the cases where an "early" extra bout was added before the
#    standard one.
cat("\nSite-years where the lowest bout number is not 1:\n")
unusual_first_bout <- bout_structure %>%
  group_by(siteID, year) %>%
  summarise(
    first_bout = min(boutNumber),
    all_bouts  = paste(sort(unique(boutNumber)), collapse = ","),
    .groups    = "drop"
  ) %>%
  filter(first_bout != 1)
print(unusual_first_bout, n = Inf)

# 5. Total counts by site so we can see how rare each pattern is
cat("\nSummary by site:\n")
summary_by_site <- bout_structure %>%
  group_by(siteID, year) %>%
  summarise(
    bouts_present = paste(sort(unique(boutNumber)), collapse = ","),
    n_bouts       = n_distinct(boutNumber),
    .groups       = "drop"
  ) %>%
  group_by(siteID) %>%
  summarise(
    years_total       = n(),
    years_one_bout    = sum(n_bouts == 1),
    years_two_bouts   = sum(n_bouts == 2),
    years_three_plus  = sum(n_bouts >= 3),
    distinct_patterns = n_distinct(bouts_present),
    patterns          = paste(sort(unique(bouts_present)), collapse = " | "),
    .groups           = "drop"
  ) %>%
  filter(years_two_bouts + years_three_plus > 0) %>%
  arrange(desc(years_two_bouts + years_three_plus))
print(summary_by_site, n = Inf, width = Inf)


library(dplyr)
library(stringr)

# Sites with bimodal-by-design two-bout sampling
bimodal_sites <- c("SRER", "JORN", "OAES")

# All site-years with multiple bouts, restricted to non-design sites,
# broken down by plot
suspicious_bouts <- divStacked %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  filter(!siteID %in% bimodal_sites) %>%
  distinct(siteID, year, plotID, boutNumber) %>%
  group_by(siteID, year, plotID) %>%
  summarise(
    bouts_present = paste(sort(unique(boutNumber)), collapse = ","),
    n_bouts       = n_distinct(boutNumber),
    .groups       = "drop"
  )

# Within each (site, year) that had multiple bouts, how many plots
# actually had multiple bouts? Was it the whole site or just a few plots?
cat("For non-design sites with multi-bout years, plot-level breakdown:\n\n")
suspicious_bouts %>%
  group_by(siteID, year) %>%
  summarise(
    plots_total            = n(),
    plots_multi_bout       = sum(n_bouts > 1),
    plots_single_bout      = sum(n_bouts == 1),
    multi_bout_plot_count  = list(plotID[n_bouts > 1]),
    .groups                = "drop"
  ) %>%
  filter(plots_multi_bout > 0) %>%
  arrange(siteID, year) %>%
  rowwise() %>%
  mutate(example_plots = paste(head(multi_bout_plot_count, 5), collapse = ",")) %>%
  ungroup() %>%
  select(-multi_bout_plot_count) %>%
  print(n = Inf, width = Inf)


library(dplyr)
library(stringr)

# Sites with bimodal-by-design two-bout sampling
bimodal_sites <- c("SRER", "JORN", "OAES")

# All site-years with multiple bouts, restricted to non-design sites,
# broken down by plot
suspicious_bouts <- divStacked %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  filter(!siteID %in% bimodal_sites) %>%
  distinct(siteID, year, plotID, boutNumber) %>%
  group_by(siteID, year, plotID) %>%
  summarise(
    bouts_present = paste(sort(unique(boutNumber)), collapse = ","),
    n_bouts       = n_distinct(boutNumber),
    .groups       = "drop"
  )

# Within each (site, year) that had multiple bouts, how many plots
# actually had multiple bouts? Was it the whole site or just a few plots?
cat("For non-design sites with multi-bout years, plot-level breakdown:\n\n")
suspicious_bouts %>%
  group_by(siteID, year) %>%
  summarise(
    plots_total            = n(),
    plots_multi_bout       = sum(n_bouts > 1),
    plots_single_bout      = sum(n_bouts == 1),
    multi_bout_plot_count  = list(plotID[n_bouts > 1]),
    .groups                = "drop"
  ) %>%
  filter(plots_multi_bout > 0) %>%
  arrange(siteID, year) %>%
  rowwise() %>%
  mutate(example_plots = paste(head(multi_bout_plot_count, 5), collapse = ",")) %>%
  ungroup() %>%
  select(-multi_bout_plot_count) %>%
  print(n = Inf, width = Inf)


library(dplyr)
library(stringr)

# What bout numbers actually exist at GRSM by year and plot?
divStacked %>%
  filter(siteID == "GRSM") %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  distinct(year, plotID, boutNumber) %>%
  arrange(plotID, year, boutNumber) %>%
  group_by(year, boutNumber) %>%
  summarise(n_plots = n_distinct(plotID), .groups = "drop") %>%
  arrange(year, boutNumber) %>%
  print(n = Inf)


library(dplyr)
library(stringr)

divStacked %>%
  filter(siteID == "CPER") %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  distinct(year, plotID) %>%
  count(year, name = "n_plots") %>%
  print(n = Inf)


library(dplyr)
library(stringr)

cper_2013_plots <- divStacked %>%
  filter(siteID == "CPER") %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  filter(year == 2013) %>%
  distinct(plotID, plotType, nlcdClass) %>%
  arrange(plotID)

cat("CPER 2013 plots:\n")
print(cper_2013_plots, n = Inf)

cat("\nTotal:", nrow(cper_2013_plots), "plots\n")

# Cross-check: which of these continued to be sampled in later years?
cper_post_2013 <- divStacked %>%
  filter(siteID == "CPER") %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  filter(year > 2013) %>%
  distinct(plotID) %>%
  pull(plotID)

cper_2013_status <- cper_2013_plots %>%
  mutate(sampled_after_2013 = plotID %in% cper_post_2013)

cat("\nOf the 2013 plots, how many continued post-2013:\n")
cper_2013_status %>%
  count(sampled_after_2013) %>%
  print()

cat("\n2013 plots that were dropped after 2013:\n")
cper_2013_status %>%
  filter(!sampled_after_2013) %>%
  print(n = Inf)

# And: were there plots added after 2013 that didn't exist in 2013?
cper_pre_2014 <- cper_2013_plots$plotID
cper_added <- divStacked %>%
  filter(siteID == "CPER") %>%
  mutate(year = as.integer(str_extract(eventID, "\\d{4}$"))) %>%
  filter(year > 2013, !plotID %in% cper_pre_2014) %>%
  distinct(plotID, year) %>%
  group_by(plotID) %>%
  summarise(first_year = min(year), .groups = "drop") %>%
  arrange(first_year, plotID)

cat("\nPlots first sampled at CPER after 2013:\n")
print(cper_added, n = Inf)

nlcdArea <- read.csv('C:/Users/dbarnett/OneDrive - Battelle Ecology/optimizationAccumulation/data/nlcdCoverBySite.csv')

saveRDS(nlcdArea, 'C:/Users/dbarnett/OneDrive - Battelle Ecology/optimizationAccumulation/data/nlcdCoverBySite.rds')


nlcdArea %>% count(nlcdYear)
 
library(dplyr)

vintage_by_site <- nlcdArea %>%
  group_by(siteID) %>%
  summarise(
    n_strata        = n(),
    vintages        = paste(sort(unique(nlcdYear)), collapse = " | "),
    n_vintages      = n_distinct(nlcdYear),
    .groups         = "drop"
  )

cat("Sites with multiple NLCD vintages:\n")
vintage_by_site %>% filter(n_vintages > 1) %>% print(n = Inf)

cat("\nVintage distribution at site level (one row per site):\n")
vintage_by_site %>% count(vintages, name = "n_sites") %>% print()

nlcdArea %>%
  filter(nlcdYear == "NEON NLCD corrected") %>%
  distinct(siteID) %>%
  print()
