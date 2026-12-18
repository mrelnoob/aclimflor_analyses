# ---------------------------------------------------------------------------- #
############## *-------------------------------------------------* #############
############### Import and cleaning of the NFI and trait data ##################
############## *-------------------------------------------------* #############
# ---------------------------------------------------------------------------- #

# This script contains the code to import and clean the National Forest Inventory (NFI) 
# data as well as the trait data used in this study.





################# ******************************************** #################
# --------------------------------- #
##### 1. Importing raw NFI data #####
# --------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 1.1. General import -------------------------------------------------
# ---------------------------------------------------------------------------- #

### To easily access NFI metadata_______________________________________________
source(here::here("R/imput_metadata_2025.R"))
get.NFImetadata_2025("def5") # Function to query NFI metadata (it has several arguments, 
# if needed).


### To load NFI datasets________________________________________________________
zip_file <- here::here("data/export_dataifn_2005_2025.zip")

read.NFIdataset <- function (filename, zipfile) { # Custom function to import NFI files 
  # from the ZIP file!
  dt <- tibble::as.tibble(read.table(unz(zipfile, paste0(filename, ".csv")), 
                                     header = TRUE, 
                                     sep = ";", dec = ".", encoding = "UTF-8"))
  dt |> dplyr::select(!X) |> # Remove the X variable (error in the importation).
    dplyr::rename_with(tolower) |> # Change column names to lowercases. 
    dplyr::mutate(dplyr::across(where(is.character), factor)) |> 
    dplyr::mutate(campagne = as.factor(campagne), # These two variables are always present 
                  # in the files, so they can be converted here.
                  idp = as.factor(idp)) -> dt
  return(dt)
}

nfi_plots <- read.NFIdataset("PLACETTE", zip_file)
nfi_flora <- read.NFIdataset("FLORE", zip_file)
# nfi_trees <- read.NFIdataset("ARBRE", zip_file)
nfi_ecology <- read.NFIdataset("ECOLOGIE", zip_file)
# nfi_covers <- read.NFIdataset("COUVERT", zip_file)





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 1.2. Initial formatting and selections ------------------------------
# ---------------------------------------------------------------------------- #
# ____________________________
### .... 1.1.1. Plot data ----
# ____________________________

### ...... 1.1.1.1. Import ---------------------------------------------------
# ============================================================================ #

### To add the elevation data___________________________________________________
tt <- readRDS(file = here::here("data/altitudes_IFN_2002_2025.rds"))
tt |> dplyr::mutate(idp = as.factor(idp)) -> tt
nfi_plots <- dplyr::left_join(x = nfi_plots, y = tt,
                              by = "idp", keep = TRUE,
                              relationship = "many-to-many") # To allow for multiple joins.

nfi_plots |> dplyr::mutate(
  datepoint = as.Date(datepoint),
  visite = as.factor(visite),
  rad13 = as.factor(rad13),
  elevation = altiExacte,
  plisi = as.factor(plisi),
  cslisi = as.factor(cslisi),
  tm2 = as.factor(tm2),
  tform = as.factor(tform),
  andain = as.factor(andain),
  sfo = as.factor(sfo),
  dc = as.factor(dc),
  cam = as.factor(cam),
  incid = factor(incid, ordered = TRUE, levels = c("0", "1", "2", "3", "4"))) |>
  dplyr::rename(idp = idp.x) |> 
  dplyr::select(campagne:ser, elevation, # ID and location variables (+ visite).
                csa, integr, uta1, utip, incid, dc, # Selection variables.
                plisi, cslisi, tm2, tform, andain, # Landscape variables.
                sver, sfo, # Forest structure variables.
                cam) -> nfi_plots # Forest closure variables.



### ...... 1.1.1.1. STEP_1. Plot selection based on plot variables -----------
# ============================================================================ #

nfi_plots |> dplyr::filter(visite == 1, # Selects plots with complete survey protocol.
                           !is.na(elevation), # Drops plots with no elevation.
                           csa %in% c(1, 2, 3, 4L, 5), # Drops plots in heath, meadows, and
                           # unvegetated landcovers.
                           !(dc %in% c(1, 2, 3, 4)) # Drops plots that were clear-cut in the
                           # last 5 years.
) -> nfi_plots1
summary(nfi_plots1) # It yields 116,538 plots. Some IDP (i.e. IDs) start with numbers that 
# do not match the given campaign year (y). Those are plots that were not wooded 5 years
# ago but now are wooded, and so they have now been sampled (in year y) but are given the
# IDP for the first part of the campaign (y-5).



# _______________________________
### .... 1.1.2. Ecology data ----
# _______________________________

### ...... 1.1.2.1. Import ---------------------------------------------------
# ============================================================================ #

nfi_ecology |> dplyr::mutate(
  dateeco = as.Date(x = dateeco),
  obsdate = as.factor(obsdate),
  obsveget = as.factor(obsveget),
  obstopo = as.factor(obstopo),
  topo = as.factor(topo),
  obsriv = as.factor(obsriv),
  obsriv2 = as.factor(obsriv2),
  typriv = as.factor(typriv),
  obschemin = as.factor(obschemin),
  tsol = as.factor(tsol),
  obsprof = as.factor(obsprof),
  roche = as.factor(roche),
  obshydr = as.factor(obshydr)) |> 
  dplyr::select(
    campagne, idp, # ID variables.
    dateeco, obsdate, obsveget, obstopo, mousse, # Selection variables.
    obsriv, obsriv2, typriv, obschemin, # Landscape variables.
    lign1, lign2, # Forest structure variables.
    topo, expo, masque, msud, pent2, # Topographical variables.
    tsol, prof1, prof2, obsprof, text1, text2, obspedo, roche, affroc, cai40, 
    pgley, obshydr, # Pedological variables.
  ) -> nfi_ecology



### ...... 1.1.2.2. STEP_2. Plot selection based on ecology variables --------
# ============================================================================ #

nfi_plots2 <- dplyr::left_join(x = nfi_plots1, y = nfi_ecology, 
                               by = "idp", keep = TRUE,
                               relationship = "one-to-one") # To tell {dplyr} that each row in X
# should only match one row in y.


### Selecting plots as a function of elevation and date_________________________
nfi_plots2 |> tidyr::separate(dateeco, c('year', 'month', 'day'), sep = "-") |> 
  dplyr::mutate(dplyr::across(where(is.character), factor))-> nfi_plots2


nfi_plots2 |> dplyr::filter(
  (elevation < 1000 &
     month %in% c("04", "05", "06", "07", "08", "09", "10")) |
    (elevation >= 1000 & elevation < 2000 &
       month %in% c("05", "06", "07", "08", "09")) |
    (elevation >= 2000 &
       month %in% c("06", "07", "08"))
) -> nfi_plots2


### Selecting plots as a function of other criteria_____________________________
nfi_plots2 |> dplyr::filter(
  !(obsdate %in% c(1, 2, 3)), # Drops plots that were frozen, snow-clad or flooded.
  !(obsveget %in% c(1, 2, 6)), # Drops plots that were disturbed by a fire, a storm, or a 
  # flood.
) -> nfi_plots2


### Marginal formatting_________________________________________________________
nfi_plots2 |> 
  dplyr::select(-visite, -idp.y, -obsdate) |> 
  dplyr::rename(idp = idp.x,
                x_coord = xl,
                y_coord = yl) |> 
  dplyr::mutate(dplyr::across(dplyr::where(is.factor), 
                              ~ forcats::fct_recode(.x, NULL = ""))) -> nfi_plots2 # The
# last line of code transforms all empty cells (in factor variables) into NA (= NULL). For
# character variables, the {forcats} function should be replaced by: dplyr::na_if(.x, "").
# The ".x" part means that the sub-function part of the function should be applied to
# all selected columns or groups. 



# _________________________________
### .... 1.1.3. Floristic data ----
# _________________________________

### To handle the variables involved in the initial exclusion criteria__________
nfi_flora |> dplyr::mutate(
  cd_ref = as.factor(cd_ref),
  abond = factor(abond, ordered = TRUE, levels = c("0", "1", "2", "3", "4", "5")),
) |> 
  dplyr::select(!inco_flor) -> nfi_flora



### ...... 1.1.3.1. Filtering floristic data belonging to selected plots -----
# ============================================================================ #

tt <- nfi_plots2$idp
nfi_flora |> dplyr::filter(idp %in% tt) -> nfi_flora2
summary(nfi_flora2) # It yields ca. 1,552,000 plant observations.
length(unique(nfi_flora2$idp)) # Belonging to 65,238 unique plots.
length(unique(nfi_flora2$cd_ref)) # With 3309 unique taxa.





########### *-----------------------------------------------------* ############
############### *********************************************** ################
# ---------------------------------------------------- #
##### 2. Importing and cleaning species trait data #####
# ---------------------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.1. Harmonising NFI flora taxonomy ---------------------------------
# ---------------------------------------------------------------------------- #
# _______________________________________________________________
### .... 2.1.1. Assigning species names to floristic records ----
# _______________________________________________________________

### ...... 2.1.1.1. Importing and filtering TAXREF ---------------------------
# ============================================================================ #

taxref <- tibble::as.tibble(readr::read_delim(unz(
  description = here::here("data/TAXREFv13.zip"), filename = "TAXREFv13.txt")))
# TaxRef is the official French taxonomic reference database. As NFI data are based on the
# the 13th version, we use TaxRef v13.
taxref |> dplyr::filter(REGNE == "Plantae" | REGNE == "Fungi") |> 
  dplyr::select(!c(LB_AUTEUR, NOM_COMPLET_HTML, NOM_VERN:URL)) |> 
  dplyr::mutate(dplyr::across(dplyr::everything(), factor)) -> taxref 
summary(taxref)



### ...... 2.1.1.2. Joining species name to floristic observations -----------
# ============================================================================ #

nfi_flora2$valid_name <- taxref$LB_NOM[match(nfi_flora2$cd_ref, taxref$CD_NOM)] # For each 
# species observed in the NFI data (coded with 'cd_ref'), we assign the official short name 
# ('LB_NOM') associated with the unique TaxRef code ('CD_NOM').
nfi_flora2$inpn_group <- taxref$GROUP2_INPN[match(nfi_flora2$cd_ref, taxref$CD_NOM)]
summary(nfi_flora2) # There are over 120,000 bryophytes or lichens (e.g. Cladonia sp., the
# reindeer lichen; 'cd_ref == 190873'). 



# _____________________________________________________
### .... 2.1.2. Taxonomic resolution with {taxify} ----
# _____________________________________________________

taxify::install_backbones(backbones = c("col", "gbif", "euromed", "fungorum")) # To install 
# the {taxify} backbones: Catalogue of Life, GBIF, Euro+Med PlantBase, Species Fungorum Plus.

nfi_flora2$valid_name |> droplevels() |> levels() -> taxref_nfi_names # 3309 taxa.

nfi_taxify <- taxify::taxify(x = taxref_nfi_names, 
                             backbone = c("euromed", "col", "gbif", "fungorum"), # To force 
                             # {taxify} to prioritise the matching with Euro+Med PlantBase.
                             region = "Europe", range = "present")
nfi_taxify_anomalies <- taxify::inspect(nfi_taxify) # Gives 251 anomalies that need to be 
# checked (rare errors occur).


### Applying manual corrections for wrongful name resolutions___________________
tt <- nfi_taxify
tt[tt$input_name == "Abies bornmuelleriana", 
   "accepted_name"] <- "Abies nordmanniana" # Homotypic synonym.
tt[tt$input_name == "Allium coloratum", 
   "accepted_name"] <- "Allium schoenoprasum" # Homotypic synonym.
tt[tt$input_name == "Astragalus sempervirens subsp. sempervirens", 
   "accepted_name"] <- "Astragalus sempervirens subsp. sempervirens" # Curiousity.
tt[tt$input_name == "Clinopodium nepeta subsp. sylvaticum", 
   "accepted_name"] <- "Clinopodium menthifolium" # Homotypic synonym.
tt[tt$input_name == "Malva sylvestris var. sylvestris", 
   "accepted_name"] <- "Malva sylvestris aggr." # Aggregated species.
tt[tt$input_name == "Noccaea montana subsp. montana", 
   "accepted_name"] <- "Noccaea montana aggr." # Aggregated species.
tt[tt$input_name == "Potentilla erecta subsp. erecta", 
   "accepted_name"] <- "Potentilla erecta aggr." # Aggregated species.
tt[tt$input_name == "Scrophularia oblongifolia", 
   "accepted_name"] <- "Scrophularia umbrosa" # Homotypic synonym.
# Taxa noted as "homotypic synonym" are usually replacing subspecies or varieties that do 
# not exist in the EIVE but for which an homotypic synonym exist for the parental (higher 
# order) taxon. In other cases, the taxon seems to be listed as an "aggregated species". 


### Applying manual corrections for wrongful name resolutions (2nd batch)_______
# This 2nd batch of corrections is actually the fruit of an iterative checking process 
# following the trait enrichment (cf. next section).
tt[tt$input_name == "Allium oporinanthum", 
   "accepted_name"] <- "Allium oleraceum aggr." # Aggregated species.
tt[tt$input_name == "Aquilegia bernardii", 
   "accepted_name"] <- "Aquilegia alpina" # Homotypic synonym.
tt[tt$input_name == "Arenaria tetraquetra", 
   "accepted_name"] <- "Arenaria aggregata" # Homotypic synonym.
tt[tt$input_name == "Carex austroalpina", 
   "accepted_name"] <- "Carex ferruginea aggr." # Aggregated species.
tt[tt$input_name == "Carex mabilliana", 
   "accepted_name"] <- "Carex halleriana" # Homotypic synonym.
tt[tt$input_name == "Cerastium stenopetalum", 
   "accepted_name"] <- "Cerastium arvense aggr." # Aggregated species.
tt[tt$input_name == "Cerinthe tenuiflora", 
   "accepted_name"] <- "Cerinthe glabra" # Homotypic synonym.
tt[tt$input_name == "Circaea x intermedia",
   "accepted_name"] <- "Circaea ×intermedia" # Difference between "x " and "×".
tt[tt$input_name == "Colchicum longifolium",
   "accepted_name"] <- "Colchicum neapolitanum" # Homotypic synonym.
tt[tt$input_name == "Colchicum multiflorum",
   "accepted_name"] <- "Colchicum autumnale aggr." # Aggregated species.
tt[tt$input_name == "Cytisus ardoinoi",
   "accepted_name"] <- "Cytisus ardoinii" # Misspelled taxon.
tt[tt$input_name == "Dianthus pyrenaicus",
   "accepted_name"] <- "Dianthus deltoides" # Homotypic synonym.
tt[tt$input_name == "Festuca ochroleuca subsp. ochroleuca",
   "accepted_name"] <- "Festuca ovina aggr." # Aggregated species.
tt[tt$input_name == "Galium arenarium",
   "accepted_name"] <- "Galium mollugo aggr." # Aggregated species.
tt[tt$input_name == "Genista lobelii",
   "accepted_name"] <- "Genista aspalathoides" # Homotypic synonym.
tt[tt$input_name == "Hieracium fragile",
   "accepted_name"] <- "Hieracium glaucinum" # Homotypic synonym.
tt[tt$input_name == "Hieracium glaucinum subsp. fragile",
   "accepted_name"] <- "Hieracium glaucinum" # Supraspecies.
tt[tt$input_name == "Larix x marschlinsii",
   "accepted_name"] <- "Larix ×marschlinsii" # Hybrid status in the database.
tt[tt$input_name == "Ophrys arachnitiformis",
   "accepted_name"] <- "Ophrys ×arachnitiformis" # Hybrid status in the database.
tt[tt$input_name == "Phedimus stellatus",
   "accepted_name"] <- "Sedum stellatum" # Homotypic synonym.
tt[tt$input_name == "Potamogeton x zizii",
   "accepted_name"] <- "Potamogeton ×angustifolius" # Difference between "x " and "×".
tt[tt$input_name == "Reseda jacquinii",
   "accepted_name"] <- "Reseda phyteuma" # Homotypic synonym.
tt[tt$input_name == "Rosa x pervirens",
   "accepted_name"] <- "Rosa ×pervirens" # Difference between "x " and "×".
tt[tt$input_name == "Salvia x sylvestris",
   "accepted_name"] <- "Salvia ×sylvestris" # Difference between "x " and "×".
tt[tt$input_name == "Saxifraga cuneifolia subsp. robusta",
   "accepted_name"] <- "Saxifraga cuneifolia" # No subspecies.
tt[tt$input_name == "Seseli longifolium subsp. longifolium",
   "accepted_name"] <- "Seseli longifolium aggr." # Aggregated species.
tt[tt$input_name == "Taraxacum officinale",
   "accepted_name"] <- "Taraxacum sect. Taraxacum" # Aggregated species.
tt[tt$input_name == "Thymelaea calycina",
   "accepted_name"] <- "Thymelaea tinctoria" # Homotypic synonym.
# All remaining taxa without EIVE values are either exotic species, bryophytes or, in rare cases,
# rare species that are missing in the EIVE database.
nfi_taxify1 <- tt





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.2. Adding EIVE data -----------------------------------------------
# ---------------------------------------------------------------------------- #
# ____________________________________________________
### .... 2.2.1. Importing the actual EIVE dataset ----
# ____________________________________________________

# # The actual pairing with EIVE values will be done using {taxify} but we still load the original
# # EIVE data in order to correct for pairing errors (cf. below).
# eive <- readr::read_csv2(file = here::here("data/EIVE_dengler2023.csv"),
#                          col_types = readr::cols(
#                            TaxonConcept = readr::col_factor(),
#                            UUID = readr::col_factor(),
#                            TaxonRank = readr::col_factor(),
#                            AccordingTo = readr::col_factor()))
# summary(eive)
#
# # The EIVE database doesn't share the same nomenclature than TaxRef for hybrids, as EIVE uses
# # the multiplication symbol ('×', short-cut is alt+0215) with usually no space after (but there
# # are many exceptions), while TaxRef uses the regular 'x' symbol with always a space after. It
# # is clear that it creates mismatches among databases, even with {taxify}.
# eive |> dplyr::filter(grepl(' ×', x = TaxonConcept, ignore.case = T)) -> ttt
# nfi_flora2 |> dplyr::filter(grepl(' x', x = valid_name, ignore.case = T)) |>
#   droplevels() -> ttt
# as.data.frame(levels(ttt$valid_name)) -> ttt
# rm(ttt)

# # So we have to harmonise that:
# eive |> dplyr::mutate(TaxonConcept =
#                       stringr::str_replace_all(TaxonConcept, " ×", " x ")) -> eive



# __________________________________________________________________
### .... 2.2.2. Adding EIVE, Zanne and LEDA data using {taxify} ----
# __________________________________________________________________

nfi_taxify1 |> 
  taxify::add_zanne() |> # Adding the woodiness value from Zanne et al. (2014).
  taxify::add_eive(cols = "all") |> # Adding traits from the EIVE database (Dengler et al., 2023).
  taxify::add_leda() -> nfi_taxify2 # Adding traits from the LEDA database (Kleyer et al., 2008).

# Counting missing values for temperature EIVE values:
nfi_taxify2 |> dplyr::filter(is.na(eive_temperature)) |> 
  dplyr::filter(life_form != "moss" &
                  life_form != "liverwort" &
                  grepl(" ", x = accepted_name, ignore.case = T)) |>
  dplyr::select(input_name, matched_name, accepted_name, backbone, 
                life_form, eive_temperature) -> tt # 695 taxa in total, but only 79 that do not 
# belong to bryophytes and monotypic names (e.g. family or genus name alone). Most are exotic 
# species or rare taxa (e.g. subspecies). A few were also mispelled taxa (e.g. hybrids). All 
# were checked and, when possible, the name of the closest synonym or supraspecies was assigned
# (cf. 2nd batch of assignment in the previous sections).





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.3. Adding ClimPlant data ------------------------------------------
# ---------------------------------------------------------------------------- #
# _________________________________________________________
### .... 2.3.1. Importing the actual ClimPlant dataset ----
# _________________________________________________________

climplant <- readr::read_csv(file = here::here("data/climplant_summaryfile_V2.0.csv"), 
                             na = "#N/A")
climplant |> dplyr::rename(species = ...1) |> 
  dplyr::rename_with(tolower) |>
  dplyr::select(species:yearmean95) |> 
  dplyr::filter(species != "Polygonatum officinale") -> climplant
summary(climplant) 
# "Polygonatum officinale" is removed as it is considered a synonym of "Polygonatum odoratum" 
# and it causes problems with {taxify} as both exist in the data (see next section).



# ______________________________________________________
### .... 2.3.2. Initial ClimPlant join to NFI flora ----
# ______________________________________________________

### Initial data enrichment_____________________________________________________
nfi_taxify3 <- taxify::add_data(x = nfi_taxify2, 
                                data = climplant, species_col = "species")
## IMPORTANT NOTE: {taxify} has rather cryptic error messages. To work properly, the 'species'
# column has to be a character vector and NOT a factor! Moreover, the following error:
# "Error : 1 species in data resolved to the same accepted name but have different trait values.
# Examples: 'Polygonatum odoratum'" means that TWO (or more) taxa from the new dataset have 
# been resolved to (= share) the same species name, here 'Polygonatum odoratum'. But the problem 
# is NOT the latter taxon, it is 'Polygonatum officinale' that has been found to be a synonym
# of the latter. So you have to drop it. It took me hours to finally understand all that!


### Checking unmatched records__________________________________________________
nfi_taxify3 |> dplyr::filter(!is.na(yearmeanmean)) |>
  dplyr::select(accepted_name,yearmeanmean) -> ttt # 794 NFI taxa with ClimPlant temperatures.
ttt2 <- climplant$species[!climplant$species %in% ttt$accepted_name]
# To create a list of the ClimPlant taxa that had no match in the NFI surveys. There are 391
# unmatched taxa, which is rather surprising. A quick check showed a few absent species (e.g.
# taxa from eastern Europe) but mostly species that are recorded in the NFI data as subspecies.
# {taxify} is thus unable to match subspecies with their parental species when using the 
# taxify::add_data() function. 



# ___________________________________________
### .... 2.3.3. Corrected ClimPlant join ----
# ___________________________________________

### Taxifying unmatched records_________________________________________________
tt <- taxify::taxify(x = ttt2,
                     backbone = c("euromed", "col", "gbif", "fungorum"),
                     region = "Europe", range = "present")

climplant_taxify_anomalies <- taxify::inspect(tt) # Gives 20 anomalies that need to be checked.

tt |> dplyr::select(input_name, accepted_name) |> 
  dplyr::rename(species = input_name) -> tt

dplyr::left_join(x = climplant, y = tt, by = "species") |> 
  dplyr::mutate(
    species = dplyr::case_when(
      is.na(accepted_name) ~ species,
      !is.na(accepted_name) ~ accepted_name
    )
  ) -> climplant2


### Updated enrichment (round 2)________________________________________________
nfi_taxify3 <- taxify::add_data(x = nfi_taxify2, 
                                data = climplant2, species_col = "species")
# Checking results:
nfi_taxify3 |> dplyr::filter(!is.na(yearmeanmean)) |>
  dplyr::select(accepted_name,yearmeanmean) -> ttt # Still 794 NFI taxa with ClimPlant temp.
ttt2 <- climplant2$species[!climplant2$species %in% ttt$accepted_name]
# Now only 382 ClimPlant records are still unmatched in the NFI data. Most of them are either
# truly absent from the NFI data or belong to unmatched subspecies.


### Updating ClimPlant names for unmatched subspecies__________________________
missing_matches <- tibble::tibble(species = unique(ttt2)) |> # 'ttt2' must be a simple vector!
  dplyr::mutate(subspecies = purrr::map(species, ~ nfi_taxify3$accepted_name[
    stringr::str_detect(nfi_taxify3$accepted_name, 
                        stringr::regex(stringr::str_escape(.x), ignore_case = TRUE))])) |>
  tidyr::unnest_longer(subspecies) # To unlist the resulting column.
# To summarise, this chunk creates a tibble with two columns: 
#   - 'species' = the list of unmatched ClimPlant taxa.
#   - 'subspecies' = all the accepted names of 'nfi_taxify3' that partially match the names found
#      in 'species'. If several subspecies are present for the same species, the species name
#      is repeated in the 'species' column. 

dplyr::full_join(x = climplant2, y = missing_matches, by = "species") |> 
  dplyr::mutate(
    species = dplyr::case_when(
      is.na(subspecies) ~ species,
      !is.na(subspecies) ~ subspecies)) -> climplant3
# The simplest solution I found was to replace the Climplant species names with their subspecies
# names when they have one in NFI data. Now I can use the new "climplant3" to enrich the NFI
# floristic data once again without subspecies-species mismatches. Of course, some values will
# be the same for different subspecies.


### Updated enrichment (round 3)________________________________________________
nfi_taxify3 <- taxify::add_data(x = nfi_taxify2, 
                                data = climplant3, species_col = "species")
# Checking results:
nfi_taxify3 |> dplyr::filter(!is.na(yearmeanmean)) |>
  dplyr::select(accepted_name,yearmeanmean) -> ttt # 962 NFI taxa with ClimPlant temperatures.
ttt2 <- climplant3$species[!climplant3$species %in% ttt$accepted_name]
# Now only 237 ClimPlant records are still unmatched in the NFI data. Most of them are species
# exotic to France, hydrophytes or mountain species. But I still found at least 6 problematic
# unmatch taxa that I will manually assign.


### Updated enrichment (round 4)________________________________________________
# For Atropa bella-donna ==> Atropa belladonna:
nfi_taxify3[nfi_taxify3$accepted_name == "Atropa belladonna",
            c("yearmeanmean", "yearmeanmedian", "yearmean05", "yearmean95")] <- c(9.7525472,
                                                                                  9.58657296,
                                                                                  5.283371618,
                                                                                  15.477624)
# For Epilobium angustifolium ==> Chamaenerion angustifolium subsp. angustifolium:
nfi_taxify3[nfi_taxify3$accepted_name == "Chamaenerion angustifolium subsp. angustifolium",
            c("yearmeanmean", "yearmeanmedian", "yearmean05", "yearmean95")] <- c(6.4588659,
                                                                                  6.89512499,
                                                                                  -1.134394134,
                                                                                  13.281723)
# For Peucedanum alsaticum ==> Xanthoselinum alsaticum subsp. alsaticum:
nfi_taxify3[nfi_taxify3$accepted_name == "Xanthoselinum alsaticum subsp. alsaticum",
            c("yearmeanmean", "yearmeanmedian", "yearmean05", "yearmean95")] <- c(8.4635083,
                                                                                  8.2079236,
                                                                                  4.130196633,
                                                                                  13.668934)
# For Potentilla erecta aggr. ==> Potentilla erecta aggr.:
nfi_taxify3[nfi_taxify3$accepted_name == "Potentilla erecta aggr.",
            c("yearmeanmean", "yearmeanmedian", "yearmean05", "yearmean95")] <- c(6.9516713,
                                                                                  6.8865420,
                                                                                  0.274141369,
                                                                                  15.042098)
# For Pulsatilla vulgaris ==> Anemone pulsatilla:
nfi_taxify3[nfi_taxify3$accepted_name == "Anemone pulsatilla",
            c("yearmeanmean", "yearmeanmedian", "yearmean05", "yearmean95")] <- c(8.1660166,
                                                                                  8.4006853,
                                                                                  5.665834411,
                                                                                  10.283500)
# For Salvia nemorosa ==> Salvia ×sylvestris:
nfi_taxify3[nfi_taxify3$accepted_name == "Salvia ×sylvestris",
            c("yearmeanmean", "yearmeanmedian", "yearmean05", "yearmean95")] <- c(8.3586375,
                                                                                  8.3677227,
                                                                                  4.250399876,
                                                                                  12.386782)
# Checking results:
nfi_taxify3 |> dplyr::filter(!is.na(yearmeanmean)) |>
  dplyr::select(accepted_name,yearmeanmean) -> ttt # 968 NFI taxa with ClimPlant temperatures.
ttt2 <- climplant3$species[!climplant3$species %in% ttt$accepted_name]
# So in fine, there are 968 NFI taxa that have ClimPlant temperatures (and 231 unmatched 
# records; note that 'ttt2' indicates 236 because it doesn't count the 5 taxa above for which 
# we assigned values to different names).





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.4. Adding EcoPlant data -------------------------------------------
# ---------------------------------------------------------------------------- #
# ________________________________________________________
### .... 2.4.1. Importing the actual EcoPlant dataset ----
# ________________________________________________________

ecoplant <- readr::read_csv2(file = here::here("data/ecoplant_iv_2026.csv"))

ecoplant |> dplyr::rename_with(tolower) |>
  dplyr::select(nom_taxref_13, t_tmoy_gegout_2006, t_tmin01_gegout_2006) |> 
  dplyr::filter(!is.na(t_tmoy_gegout_2006) | !is.na(t_tmin01_gegout_2006)) -> ecoplant
summary(ecoplant) 



# _____________________________________________________
### .... 2.4.2. Initial EcoPlant join to NFI flora ----
# _____________________________________________________

### Initial data enrichment_____________________________________________________
nfi_taxify4 <- taxify::add_data(x = nfi_taxify3, 
                                data = ecoplant, species_col = "nom_taxref_13")


### Checking unmatched records__________________________________________________
nfi_taxify4 |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) |>
  dplyr::select(accepted_name,t_tmoy_gegout_2006) -> ttt # 521 NFI taxa with EcoPlant temp.
ecoplant |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) -> tt
ttt2 <- tt$nom_taxref_13[!tt$nom_taxref_13 %in% ttt$accepted_name]
# To create a list of the EcoPlant taxa that had no match in the NFI surveys. There are 129
# unmatched taxa, which is rather surprising. A quick check showed that we clearly have the 
# same subspecies problem as for ClimPlant data.



# __________________________________________
### .... 2.4.3. Corrected EcoPlant join ----
# __________________________________________

### Taxifying unmatched records_________________________________________________
tt <- taxify::taxify(x = ttt2,
                     backbone = c("euromed", "col", "gbif", "fungorum"),
                     region = "Europe", range = "present")
ecoplant_taxify_anomalies <- taxify::inspect(tt) # Gives 32 anomalies that need to be 
# checked.

# Some {taxify} suggestions are wrong, so I change them:
tt$accepted_name[tt$input_name == 
                   "Poterium sanguisorba subsp. balearica"] <- 
  "Sanguisorba minor subsp. balearica"
tt$accepted_name[tt$input_name == 
                   "Alnus alnobetula"] <- "Alnus alnobetula subsp. alnobetula"
tt$accepted_name[tt$input_name == 
                   "Betonica officinalis"] <- "Betonica officinalis subsp. officinalis"
tt$accepted_name[tt$input_name == 
                   "Dianthus balbisii"] <- "Dianthus balbisii subsp. balbisii"
tt$accepted_name[tt$input_name == 
                   "Phalaris arundinacea"] <- "Phalaris arundinacea subsp. arundinacea"

tt |> dplyr::select(input_name, accepted_name) |>
  dplyr::rename(nom_taxref_13 = input_name) -> tt

dplyr::left_join(x = ecoplant, y = tt, by = "nom_taxref_13") |>
  dplyr::mutate(
    nom_taxref_13 = dplyr::case_when(
      is.na(accepted_name) ~ nom_taxref_13,
      !is.na(accepted_name) ~ accepted_name
    )
  ) -> ecoplant2


### Updated enrichment (round 2)________________________________________________
nfi_taxify4 <- taxify::add_data(x = nfi_taxify3,
                                data = ecoplant2, species_col = "nom_taxref_13")
# Checking results:
nfi_taxify4 |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) |>
  dplyr::select(accepted_name,t_tmoy_gegout_2006) -> ttt # 523 NFI taxa with EcoPlant temp.
ecoplant2 |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) -> tt
ttt2 <- tt$nom_taxref_13[!tt$nom_taxref_13 %in% ttt$accepted_name]
# To create a list of the EcoPlant taxa that had no match in the NFI surveys. There are 100
# unmatched taxa, which is rather surprising. A quick check showed that we clearly have the 
# same subspecies problem as for ClimPlant data.


### Updating ClimPlant names for unmatched subspecies__________________________
missing_matches <- tibble::tibble(nom_taxref_13 = unique(ttt2)) |>
  dplyr::mutate(subspecies = purrr::map(nom_taxref_13, ~ nfi_taxify4$accepted_name[
    stringr::str_detect(nfi_taxify4$accepted_name,
                        stringr::regex(stringr::str_escape(.x), ignore_case = TRUE))])) |>
  tidyr::unnest_longer(subspecies) 

dplyr::full_join(x = ecoplant2, y = missing_matches, by = "nom_taxref_13") |>
  dplyr::mutate(
    nom_taxref_13 = dplyr::case_when(
      is.na(subspecies) ~ nom_taxref_13,
      !is.na(subspecies) ~ subspecies)) -> ecoplant3
# Removing problematic double records:
ecoplant3 |> 
  dplyr::filter_out(subspecies == "Senecio ovatus subsp. ovatus") |>  
  dplyr::filter_out(nom_taxref_13 == "Solidago virgaurea subsp. virgaurea" &
                      is.na(accepted_name)) -> ecoplant3


### Updated enrichment (round 3)________________________________________________
nfi_taxify4 <- taxify::add_data(x = nfi_taxify3,
                                data = ecoplant3, species_col = "nom_taxref_13")
# Checking results:
nfi_taxify4 |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) |>
  dplyr::select(accepted_name,t_tmoy_gegout_2006) -> ttt # 627 NFI taxa with EcoPlant temp.
ecoplant3 |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) -> tt
ttt2 <- tt$nom_taxref_13[!tt$nom_taxref_13 %in% ttt$accepted_name]
# Now only 13 EcoPlant taxa are still unmatched.


### Updated enrichment (round 4)________________________________________________
# For Epilobium angustifolium ==> Chamaenerion angustifolium subsp. angustifolium:
nfi_taxify4[nfi_taxify4$accepted_name == "Chamaenerion angustifolium subsp. angustifolium",
            c("t_tmoy_gegout_2006", "t_tmin01_gegout_2006")] <- c(3, -11)
# For Helleborus viridis ==> Helleborus viridis subsp. occidentalis:
nfi_taxify4[nfi_taxify4$accepted_name == "Helleborus viridis",
            c("t_tmoy_gegout_2006", "t_tmin01_gegout_2006")] <- c(6.3, -3.6)
# For Inula conyza ==> Pentanema squarrosum:
nfi_taxify4[nfi_taxify4$accepted_name == "Pentanema squarrosum",
            c("t_tmoy_gegout_2006", "t_tmin01_gegout_2006")] <- c(16, 7)
# For Poa pratensis ==> Poa angustifolia:
nfi_taxify4[nfi_taxify4$accepted_name == "Poa angustifolia",
            c("t_tmoy_gegout_2006", "t_tmin01_gegout_2006")] <- c(16, 7)

# Checking results:
nfi_taxify4 |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) |>
  dplyr::select(accepted_name,t_tmoy_gegout_2006) -> ttt # 631 NFI taxa with EcoPlant temp.
ecoplant3 |> dplyr::filter(!is.na(t_tmoy_gegout_2006)) -> tt
ttt2 <- tt$nom_taxref_13[!tt$nom_taxref_13 %in% ttt$accepted_name]
# Now only 12 EcoPlant taxa are still unmatched, but they simply don't exist in the NFI data.





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.5. Cleaning and formatting ----------------------------------------
# ---------------------------------------------------------------------------- #

nfi_taxify4 |> 
  dplyr::select(-matched_name, -taxon_id, -accepted_id, 
                -(authorship:backbone_version), -taxon_group,
                -(qualifier:hybrid_type), -(uuid:accordingto), -raunkiaer_variable,
                -data_accepted_name, -subspecies, -data_subspecies) |> 
  tibble::as.tibble() -> nfi_taxify_final

nfi_taxify_final |> 
  dplyr::relocate(raunkiaer_life_form:floating_capacity_1week_pct, .after = life_form) |> 
  dplyr::relocate(eiveres_n_nw3:eiveres_n_n, .after = eive_nutrients) |> 
  dplyr::relocate(eiveres_r_nw3:eiveres_r_n, .after = eive_reaction) |> 
  dplyr::relocate(eiveres_l_nw3:eiveres_l_n, .after = eive_light) |> 
  dplyr::relocate(eiveres_m_nw3:eiveres_m_n, .after = eive_moisture) |> 
  dplyr::relocate(eiveres_t_nw3:eiveres_t_n, .after = eive_temperature) |> 
  dplyr::rename(eive_nut_nw = eiveres_n_nw3) |> 
  dplyr::rename(eive_nut_ref = eiveres_n_n) |> 
  dplyr::rename(eive_ph = eive_reaction) |> 
  dplyr::rename(eive_ph_nw = eiveres_r_nw3) |> 
  dplyr::rename(eive_ph_ref = eiveres_r_n) |> 
  dplyr::rename(eive_light_nw = eiveres_l_nw3) |> 
  dplyr::rename(eive_light_ref = eiveres_l_n) |> 
  dplyr::rename(eive_moist_nw = eiveres_m_nw3) |> 
  dplyr::rename(eive_moist_ref = eiveres_m_n) |> 
  dplyr::rename(eive_temp_nw = eiveres_t_nw3) |> 
  dplyr::rename(eive_temp_ref = eiveres_t_n) |> 
  dplyr::rename(climplant_temperature = yearmeanmean) |> 
  dplyr::rename(climplant_temp_median = yearmeanmedian) |> 
  dplyr::rename(climplant_temp_5p = yearmean05) |> 
  dplyr::rename(climplant_temp_95p = yearmean95) |> 
  dplyr::rename(ecoplant_temperature = t_tmoy_gegout_2006) |> 
  dplyr::rename(ecoplant_temp_min01 = t_tmin01_gegout_2006) -> nfi_taxify_final

rm(climplant, climplant_taxify_anomalies, climplant2,
   ecoplant, ecoplant_taxify_anomalies, ecoplant2,
   missing_matches, tt, ttt, ttt2, taxref_nfi_names,
   nfi_taxify, nfi_taxify_anomalies, nfi_taxify1, nfi_taxify2, nfi_taxify3, nfi_taxify4)





########### *-----------------------------------------------------* ############
################# ******************************************** #################
# ---------------------------------------------------------- #
##### 3. Preparations to extract temperature time series #####
# ---------------------------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 3.1. Preparing data for ClimateEU data extraction -------------------
# ---------------------------------------------------------------------------- #
# ________________________________________________________
### .... 3.1.1. Selecting columns for the input table ----
# ________________________________________________________

nfi_plots2 |> 
  dplyr::select(idp, dep, y_coord, x_coord, elevation) -> nfi_xyz
# The ClimateEU software requires input tables that have 5 columns: 2 ID columns, latitude, 
# longitude and elevation, in that specific order. In also means that the NFI coordinates 
# in Lambert 93 (projected coordinates) need to be converted to WGS84 (geographic coordinates).



# _____________________________________________________
### .... 3.1.2. Converting XY coordinates to WGS84 ----
# _____________________________________________________

### ...... 3.1.2.1. Creating a SpatVector object for {terra} -----------------
# ============================================================================ #

longlat <- cbind(nfi_xyz$x_coord, nfi_xyz$y_coord) # Unlike ClimateEU, terra requires a matrix
# with X then Y (and not Y then X).

xyz_pts <- terra::vect(x = longlat, # The object to be turned into a `SpatVector`.
                   atts = nfi_xyz, # A data.frame with the attributes.
                   crs = "EPSG:2154") # To define Lambert93 as current CRS.
xyz_pts # As in {sf} objects, it contains a geometry, dimensions, extent and a CRS.



### ...... 3.1.2.2. Transforming CRS (Lambert93 into WGS84) ------------------
# ============================================================================ #
xyz_pts <- terra::project(x = xyz_pts, "epsg:4326") # Conversion to the 2D version of WGS84 with
# decimal degrees XY.


### Converting results back into a dataframe____________________________________
nfi_xyz2 <- cbind(data.frame(xyz_pts), terra::crds(xyz_pts))

nfi_xyz2 |> tibble::as.tibble() |> 
  dplyr::select(-(y_coord:x_coord)) |> 
  dplyr::relocate(x, .after = dep) |> 
  dplyr::relocate(y, .after = dep) |> 
  dplyr::rename(lat_wgs84 = y,
                long_wgs84 = x) -> nfi_xyz2





########### *-----------------------------------------------------* ############
############### *********************************************** ################
# ------------------------------------- #
##### 4. Exporting cleaned datasets #####
# ------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 4.1. NFI sub-datasets -----------------------------------------------
# ---------------------------------------------------------------------------- #


# ### Exporting the filtered NFI floristic records________________________________
# readr::write_csv2(x = nfi_flora2, 
#                   file = here::here("output", "tables", "nfi_flora_clean.csv"))
# 
# 
# ### Exporting the filtered and enriched NFI plots_______________________________
# readr::write_csv2(x = nfi_plots2, 
#                   file = here::here("output", "tables", "nfi_plots_clean.csv"))
# 
# 
# ### Exporting the plots XYZ coordinates (for the extracting climate data)_______
# readr::write_csv(x = nfi_xyz2,
#                   file = here::here("output", "tables", "nfi_xyz_wgs84.csv"))
# 
# 
# 
# 
# ### Exporting the filtered and enriched NFI plots_______________________________
# readr::write_csv2(x = nfi_taxify_final, 
#                   file = here::here("output", "tables", "nfi_traits_clean.csv"))
# summary(nfi_taxify_final)





########### *-----------------------------------------------------* ############
############### *********************************************** ################
##### SEARCH CODES #####
# nfi_taxify |> dplyr::filter(grepl("Festuca p", x = input_name, ignore.case = T)) |>
#   dplyr::select(input_name, matched_name, accepted_name)
# 
# eive |> dplyr::filter(grepl("arachnitiformis", x = TaxonConcept, ignore.case = T)) |>
#   dplyr::select(TaxonConcept, TaxonRank, AccordingTo,
#                 'EIVEres-T', 'EIVEres-T.nw3', 'EIVEres-T.n')
# 
# taxref |> dplyr::filter(grepl("Pinus nigra var. calabrica", x = LB_NOM, ignore.case = T)) |>
#   dplyr::select(CD_NOM, CD_TAXSUP, CD_SUP, CD_REF, RANG, LB_NOM)
# taxref |> dplyr::filter(CD_REF == "613561") |>
#   dplyr::select(CD_NOM, CD_TAXSUP, CD_SUP, CD_REF, RANG, LB_NOM)
# 
# taxref |> dplyr::filter( # To search for a string in a given column.
#   grepl('Betula pendula', LB_NOM)) -> tt
# taxref |> dplyr::filter( # To search for a string in any column.
#   dplyr::if_any(.cols = dplyr::everything(), ~ grepl('Bryophytes', .))) -> tt

