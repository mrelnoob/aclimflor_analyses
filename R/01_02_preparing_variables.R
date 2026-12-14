# ---------------------------------------------------------------------------- #
############## *-------------------------------------------------* #############
################ Preparing response variables and predictors ###################
############## *-------------------------------------------------* #############
# ---------------------------------------------------------------------------- #


################# ******************************************** #################
# -------------------------- #
##### 1. Getting started #####
# -------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 1.1. Importing cleaned datasets -------------------------------------
# ---------------------------------------------------------------------------- #

## Importing the plot dataset___________________________________________________
nfi_plots <- readr::read_csv2(file = here::here("output/tables/nfi_plots_clean.csv"))
nfi_plots |> 
  dplyr::mutate(dplyr::across(where(is.character), factor)) |> 
  dplyr::select(-campagne.y) |> 
  dplyr::rename(campagne = campagne.x) -> nfi_plots


## Importing the floristic dataset______________________________________________
nfi_flora <- readr::read_csv2(file = here::here("output/tables/nfi_flora_clean.csv"),
                              col_types = readr::cols(cd_ref = readr::col_factor(),
                                                      valid_name = readr::col_factor(),
                                                      inpn_group = readr::col_factor()))
nfi_flora |> 
  dplyr::rename(input_name = valid_name) -> nfi_flora

## Importing the taxa traits dataset____________________________________________
nfi_traits <- readr::read_csv2(file = here::here("output/tables/nfi_traits_clean.csv"))
nfi_traits |> 
  dplyr::mutate(dplyr::across(where(is.character), factor)) -> nfi_traits

# Assigning EIVE values to "Atropa belladonna" which was belatedly found as being unmatched.
nfi_traits[nfi_traits$accepted_name == "Atropa belladonna",
          c("eive_light", "eive_light_nw", "eive_light_ref", 
            "eive_temperature",  "eive_temp_nw", "eive_temp_ref", 
            "eive_moisture", "eive_moist_nw", "eive_moist_ref", 
            "eive_ph", "eive_ph_nw", "eive_ph_ref", 
            "eive_nutrients", "eive_nut_nw", "eive_nut_ref")] <- as.list(c(5.8, 4.5, 18, 
                                                                           4.3, 3.5, 18, 
                                                                           4.5, 2.4, 23, 
                                                                           7.4, 4.2, 21, 
                                                                           8.1, 4.3, 18))





################# ******************************************** #################
# -------------------------------------- #
##### 2. Computing and comparing CTI #####
# -------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.1. Computing CTI (community temperature indices) ------------------
# ---------------------------------------------------------------------------- #
# _________________________________
### .... 2.1.1. Preparing data ----
# _________________________________

### Joining floristic and trait data____________________________________________
nfi_flora <- dplyr::left_join(x = nfi_flora, y = nfi_traits, 
                               by = "input_name", 
                               relationship = "many-to-one") # To tell {dplyr} that each row 
# in Y can have multiple matches in X.


### Data cleaning and formatting________________________________________________
# Dropping most bryophytes:
nfi_flora |> 
  dplyr::filter(!inpn_group %in% c("Mousses", 
                                   "Hépatiques et Anthocérotes", 
                                   "Autres")) -> nfi_flora



# __________________________________________
### .... 2.1.2. Some summary statistics ----
# __________________________________________
nfi_flora |> 
  dplyr::group_by(accepted_name) |> 
  dplyr::summarise(
    idp = dplyr::first(idp), 
    accepted_name = dplyr::first(accepted_name), 
    rank = dplyr::first(rank), 
    raunkiaer_life_form = dplyr::first(raunkiaer_life_form), 
    eive_temperature = dplyr::first(eive_temperature), 
    climplant_temperature = dplyr::first(climplant_temperature), 
    ecoplant_temperature = dplyr::first(ecoplant_temperature)) |> 
  dplyr::filter(rank %in% c("species", "subspecies", "variety", "form")) |> 
  summary()
# Without explicit bryophytes, fungi and higher order taxa (above species), the kept NFI 
# records contains 2652 unique taxa, for which we have:
#   - 2586 EIVE-based species temperature indices (STI) [only 66 NA, linked to exotic species].
#   - 957 ClimPlant-based STI [1695 NA].
#   - 586 EcoPlant-based STI [2066 NA].


nfi_traits |> 
  dplyr::filter(is.na(eive_temperature) & !is.na(ecoplant_temperature)) |> 
  dplyr::select(input_name, accepted_name, 
                eive_temperature, climplant_temperature, ecoplant_temperature, life_form)
# Furthermore, there are no cases for which a ClimPlant STI is reported while an EIVE STI is 
# not, but there are 35 species that have an EcoPlant STI and no EIVE ones. 


nfi_flora |> dplyr::group_by(idp) |> 
  dplyr::summarise(nb_species = dplyr::n(),
                   nb_na_sti_eive = sum(is.na(eive_temperature)),
                   nb_na_sti_climplant = sum(is.na(climplant_temperature)),
                   nb_na_sti_ecoplant = sum(is.na(ecoplant_temperature))) -> nfi_counts
# There 65201 plots remaining.
nfi_plots <- dplyr::right_join(x = nfi_plots, y = nfi_counts, 
                              by = "idp", 
                              relationship = "one-to-one")
nfi_plots |> dplyr::relocate(datepoint, .after = idp) |>
  dplyr::relocate(elevation, .after = y_coord) |> 
  dplyr::relocate(nb_species:nb_na_sti_ecoplant, .after = ser) -> nfi_plots
rm(nfi_counts)



# ________________________________________________
### .... 2.1.2. Computing relative abundances ----
# ________________________________________________

# As NFI abundance data is categorical, we have to convert the 5 cover classes into a numeric
# cover approximation and compute relative abundances per plots in order to calculate 
# abundance-weighted CTI.
nfi_flora |> 
  dplyr::mutate(abundance = dplyr::case_when(
    abond == 1 ~ 2.5,
    abond == 2 ~ 12.5,
    abond == 3 ~ 37.5,
    abond == 4 ~ 62.5,
    abond == 5 ~ 87.5
  )) |> 
  dplyr::relocate(abundance, .after = abond) -> nfi_flora

nfi_flora |> 
  dplyr::group_by(idp) |> 
  dplyr::summarise(total_abund = sum(abundance))

### KEEP ONLY non-phanerophytes????

summary(nfi_traits)
summary(nfi_flora)
colnames(nfi_flora)







########### *-----------------------------------------------------* ############
############### *********************************************** ################

###### TO DO LIST #####
# (2) Group by IDP.
# (3) Summarise to compute CTIs (across methods, with or without ABOND, and NW).
# (4) NFI_traits ==> group by UNIQUE name, and compare STI correlation among methods (EIVE...).
# (5) Extract MAT from ClimateEU.
# (6) Extract time since DISTURBANCE??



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