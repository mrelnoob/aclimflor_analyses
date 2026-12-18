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
nfi_plots <- readr::read_csv2(file = here::here("output/tables/nfi_plots_clean.csv"),
                              col_types = readr::cols(idp = readr::col_factor()))
nfi_plots |> 
  dplyr::mutate(dplyr::across(where(is.character), factor)) |> 
  dplyr::select(-campagne.y) |> 
  dplyr::rename(campagne = campagne.x) -> nfi_plots


## Importing the floristic dataset______________________________________________
nfi_flora <- readr::read_csv2(file = here::here("output/tables/nfi_flora_clean.csv"),
                              col_types = readr::cols(idp = readr::col_factor(),
                                                      cd_ref = readr::col_factor(),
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





########### *-----------------------------------------------------* ############
################# ******************************************** #################
# ---------------------------------------------------------------------- #
##### 2. Computing and comparing CTI (community temperature indices) #####
# ---------------------------------------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.1. Preparing data -------------------------------------------------
# ---------------------------------------------------------------------------- #

# As NFI abundance data is categorical, we have to convert the 5 cover classes into a numeric
# cover approximation and compute relative abundances per plots in order to calculate 
# abundance or (rather) cover-weighted CTI.
nfi_flora |> 
  dplyr::mutate(cover = dplyr::case_when(
    abond == 1 ~ 2.5,
    abond == 2 ~ 12.5,
    abond == 3 ~ 37.5,
    abond == 4 ~ 62.5,
    abond == 5 ~ 87.5
  )) |> 
  dplyr::relocate(cover, .after = abond) -> nfi_flora



# _____________________________________________________
### .... 2.1.1. Joining floristic and trait tables ----
# _____________________________________________________

nfi_flora <- dplyr::left_join(x = nfi_flora, y = nfi_traits, 
                               by = "input_name", 
                               relationship = "many-to-one") # To tell {dplyr} that each row 
# in Y can have multiple matches in X.



# _______________________________________________________
### .... 2.1.2. Filtering undergrowth floristic data ----
# _______________________________________________________

### Dropping bryophytes and monotypes taxa (i.e. genera, families)______________
nfi_flora |> 
  dplyr::filter(!inpn_group %in% c("Mousses", "Hépatiques et Anthocérotes", "Autres")) |> 
  dplyr::filter(rank %in% c("species", "subspecies", "variety", "form")) -> nfi_flora


### Dropping records belonging to upper strata__________________________________
nfi_flora |> 
  dplyr::filter(!campagne %in% c("2005", "2006")) |> # During the 2005 and 2006, floristic 
  # records include large trees as well as smaller ones. 
  dplyr::filter(canopy_height_m < 4 | raunkiaer_life_form == "Liana") -> nfi_lower_flora
nfi_lower_flora$accepted_name |> droplevels() |> levels() |> length() # 1483 remaining taxa.
# As the NFI floristic data contain records from all vegetation strata (depending on the year),
# and as there is not information regarding the associated strata, we have to find tricks to
# separate the undergrowth vegetation from the tree stratum. The problem is that there are many
# missing values for the various variables we could use to filter observations, e.g.: life
# form, canopy height. Furthermore, we cannot simply drop phanerophytes or woody species, as
# many of them are actually very short species that experience the same microclimate as 
# herbaceous species. So, for now, we kept the species whose MAX height is < 4 m as well as
# liana species (that can be very long but on the ground).
# This way, we keep 1483 taxa. 


### Dropping woody taxa and phanerophytes_______________________________________
nfi_lower_flora |> 
  dplyr::filter(raunkiaer_life_form != "Phanerophyte") |> # NOTE: it also drops NA!
  dplyr::filter(woodiness != "woody") -> nfi_herba_flora
nfi_herba_flora$accepted_name |> droplevels() |> levels() |> length() # 904 remaining taxa.


### Counting species and missing STI data_______________________________________
nfi_lower_flora |> dplyr::group_by(idp) |> 
  dplyr::summarise(nb_species = dplyr::n(),
                   nb_na_sti_eive = sum(is.na(eive_temperature)),
                   nb_na_sti_climplant = sum(is.na(climplant_temperature)),
                   nb_na_sti_ecoplant = sum(is.na(ecoplant_temperature))) -> nfi_counts
nfi_lower_plots <- dplyr::right_join(x = nfi_plots, y = nfi_counts, 
                               by = "idp", 
                               relationship = "one-to-one") # There 57516 plots remaining.
nfi_lower_plots |> dplyr::relocate(datepoint, .after = idp) |>
  dplyr::relocate(elevation, .after = y_coord) |> 
  dplyr::relocate(nb_species:nb_na_sti_ecoplant, .after = ser) -> nfi_lower_plots

nfi_herba_flora |> dplyr::group_by(idp) |> 
  dplyr::summarise(nb_species = dplyr::n(),
                   nb_na_sti_eive = sum(is.na(eive_temperature)),
                   nb_na_sti_climplant = sum(is.na(climplant_temperature)),
                   nb_na_sti_ecoplant = sum(is.na(ecoplant_temperature))) -> nfi_counts
nfi_herba_plots <- dplyr::right_join(x = nfi_plots, y = nfi_counts, 
                                     by = "idp", 
                                     relationship = "one-to-one") # There 54505 plots remaining.
nfi_herba_plots |> dplyr::relocate(datepoint, .after = idp) |>
  dplyr::relocate(elevation, .after = y_coord) |> 
  dplyr::relocate(nb_species:nb_na_sti_ecoplant, .after = ser) -> nfi_herba_plots
rm(nfi_counts)



# __________________________________________
### .... 2.1.3. Some summary statistics ----
# __________________________________________

# nfi_flora |>
#   dplyr::group_by(accepted_name) |>
#   dplyr::summarise(
#     idp = dplyr::first(idp),
#     accepted_name = dplyr::first(accepted_name),
#     rank = dplyr::first(rank),
#     raunkiaer_life_form = dplyr::first(raunkiaer_life_form),
#     eive_temperature = dplyr::first(eive_temperature),
#     climplant_temperature = dplyr::first(climplant_temperature),
#     ecoplant_temperature = dplyr::first(ecoplant_temperature)) |>
#   summary()
# # Without explicit bryophytes, fungi and higher order taxa (parental species), the kept NFI
# # records contains 2652 unique taxa, for which we have:
# #   - 2586 EIVE-based species temperature indices (STI) [only 66 NA, linked to exotic species].
# #   - 957 ClimPlant-based STI [1695 NA].
# #   - 586 EcoPlant-based STI [2066 NA].
# 
# nfi_lower_flora |>
#   dplyr::group_by(accepted_name) |>
#   dplyr::summarise(
#     idp = dplyr::first(idp),
#     accepted_name = dplyr::first(accepted_name),
#     rank = dplyr::first(rank),
#     raunkiaer_life_form = dplyr::first(raunkiaer_life_form),
#     eive_temperature = dplyr::first(eive_temperature),
#     climplant_temperature = dplyr::first(climplant_temperature),
#     ecoplant_temperature = dplyr::first(ecoplant_temperature)) |>
#   summary()
# # For the undergrowth vegetation, we have 1483 unique taxa, with:
# #   - 1482 EIVE-based STI [only 1 NA].
# #   - 828 ClimPlant-based STI [655 NA].
# #   - 392 EcoPlant-based STI [1091 NA].
# 
# nfi_herba_flora |>
#   dplyr::group_by(accepted_name) |>
#   dplyr::summarise(
#     idp = dplyr::first(idp),
#     accepted_name = dplyr::first(accepted_name),
#     rank = dplyr::first(rank),
#     raunkiaer_life_form = dplyr::first(raunkiaer_life_form),
#     eive_temperature = dplyr::first(eive_temperature),
#     climplant_temperature = dplyr::first(climplant_temperature),
#     ecoplant_temperature = dplyr::first(ecoplant_temperature)) |>
#   summary()
# # For the undergrowth vegetation, we have 904 unique taxa, with:
# #   - 904 EIVE-based STI [0 NA].
# #   - 593 ClimPlant-based STI [311 NA].
# #   - 255 EcoPlant-based STI [649 NA].
# 
# nfi_traits |>
#   dplyr::filter(is.na(eive_temperature) & !is.na(ecoplant_temperature)) |>
#   dplyr::select(input_name, accepted_name,
#                 eive_temperature, climplant_temperature, ecoplant_temperature, life_form)
# # Furthermore, there are no cases for which a ClimPlant STI is reported while an EIVE STI is
# # not, but there are 35 species that have an EcoPlant STI and no EIVE ones.





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.2. Computing weighted and unweighted CTI --------------------------
# ---------------------------------------------------------------------------- #

# To create two functions to compute the weighted and unweighted CTI, which are nothing more
# than community weighted means. These function include an argument enabling to return NA if
# any variable used in the formula has a NA proportion >= 40% (by default):
cti_wmean <- function(temp_var, weighting, max_na_prop = 0.4) {
  if (mean(is.na(temp_var) | is.na(weighting)) >= max_na_prop) {
    return(NA_real_)
  }
  # This 2nd test is required if one sets max_na_prop = 1, as sum() function returns 0 if all
  # observations are NA, as the sum of an empty vector is 0 and not NA (= silent trap).
  if (all(is.na(temp_var))) {
    return(NA_real_)
  }
  sum(temp_var * weighting, na.rm = TRUE) / sum(weighting, na.rm = TRUE)
}

cti_unwmean <- function(temp_var, max_na_prop = 0.4) {
  if (mean(is.na(temp_var)) >= max_na_prop) {
    return(NA_real_)
  }
  mean(temp_var, na.rm = TRUE)
}



# ______________________________________________
### .... 2.2.1. For the lower stratum flora ----
# ______________________________________________

nfi_lower_flora |>
  dplyr::group_by(idp) |>
  dplyr::summarise(
    cti_covw_eive_lower = cti_wmean(eive_temperature, cover), # COVW : cover-weighted.
    cti_invnw_eive_lower = cti_wmean(eive_temperature, 1/eive_temp_nw), # INVNW : inverse niche 
    # width weighted.
    cti_covinvnw_eive_lower = cti_wmean(eive_temperature, cover * (1/eive_temp_nw)),
    cti_unw_eive_lower = cti_unwmean(eive_temperature), # UNW : un-weighted.
    
    cti_covw_clp_lower = cti_wmean(climplant_temperature, cover), # CLP = ClimPlant
    cti_invnw_clp_lower = cti_wmean(climplant_temperature,
                                    1/(climplant_temp_95p - climplant_temp_5p)),
    cti_covinvnw_clp_lower = cti_wmean(climplant_temperature,
                                       cover * (1/(climplant_temp_95p - climplant_temp_5p))),
    cti_unw_clp_lower = cti_unwmean(climplant_temperature),
    
    cti_covw_ecp_lower = cti_wmean(ecoplant_temperature, cover), # ECP = EcoPlant
    cti_unw_ecp_lower = cti_unwmean(ecoplant_temperature)
  ) -> nfi_lower_cti
summary(nfi_lower_cti) # 1237 NA for CLP and 3730 for ECP (270 and 368 when the prop. is > 66%).



# ___________________________________________
### .... 2.2.2. For the herbaceous flora ----
# ___________________________________________

nfi_herba_flora |>
  dplyr::group_by(idp) |>
  dplyr::summarise(
    cti_covw_eive_herba = cti_wmean(eive_temperature, cover), # COVW : cover-weighted.
    cti_invnw_eive_herba = cti_wmean(eive_temperature, 1/eive_temp_nw), # INVNW : inverse niche 
    # width weighted.
    cti_covinvnw_eive_herba = cti_wmean(eive_temperature, cover * (1/eive_temp_nw)),
    cti_unw_eive_herba = cti_unwmean(eive_temperature), # UNW : un-weighted.
    
    cti_covw_clp_herba = cti_wmean(climplant_temperature, cover), # CLP = ClimPlant
    cti_invnw_clp_herba = cti_wmean(climplant_temperature,
                                    1/(climplant_temp_95p - climplant_temp_5p)),
    cti_covinvnw_clp_herba = cti_wmean(climplant_temperature,
                                       cover * (1/(climplant_temp_95p - climplant_temp_5p))),
    cti_unw_clp_herba = cti_unwmean(climplant_temperature),
    
    cti_covw_ecp_herba = cti_wmean(ecoplant_temperature, cover), # ECP = EcoPlant
    cti_unw_ecp_herba = cti_unwmean(ecoplant_temperature)
  ) -> nfi_herba_cti
summary(nfi_herba_cti) # 630 NA for CLP and 4656 for ECP.



# ________________________________________________
### .... 2.2.3. Joining and exporting results ----
# ________________________________________________

### Creating a CTI only table (e.g. to create figure)___________________________
nfi_cti <- dplyr::left_join(x = nfi_lower_cti, y = nfi_herba_cti, 
                                     by = "idp", 
                                     relationship = "one-to-one")


### Enriching the plot tables___________________________________________________
nfi_herba_plots <- dplyr::left_join(x = nfi_herba_plots, y = nfi_herba_cti, 
                            by = "idp", 
                            relationship = "one-to-one")
nfi_lower_plots <- dplyr::left_join(x = nfi_lower_plots, y = nfi_lower_cti, 
                            by = "idp", 
                            relationship = "one-to-one")
rm(nfi_herba_cti, nfi_lower_cti)


### Exporting the CTI table_____________________________________________________
# readr::write_csv2(x = nfi_cti, 
#                   file = here::here("output", "tables", "nfi_cti.csv"))





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 2.3. Analysing correlations among CTI -------------------------------
# ---------------------------------------------------------------------------- #

GGally::ggcorr(nfi_cti[2:ncol(nfi_cti)], 
                          method = c("pairwise.complete.obs", "spearman"), 
                          label = TRUE, # To have the coefficient values within the plot.
                          label_alpha = TRUE, # For label transparency.
                          label_round = 2, # For the number of digits.
                          label_color = "khaki1",
                          name = paste("Spearman's", "\U03C1"),
                          low = "cyan4", mid = "white", high = "tomato2",
                          layout.exp = 5,
                          angle = 0,
                          hjust = 1, 
                          fontface = "bold")





########### *-----------------------------------------------------* ############
################# ******************************************** #################
# ----------------------------------------------------- #
##### 3. Producing proxies for important covariates #####
# ----------------------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 3.1. Data preparation -----------------------------------------------
# ---------------------------------------------------------------------------- #
# __________________________________________
### .... 3.1.1. Combining sub-variables ----
# __________________________________________

# As the NFI variables tend to change in the course of time, some of them change name and
# definition at some point or another. To be able to use them across years, we have to combine
# them and, usually, simplify them. 

### To easily access NFI metadata_______________________________________________
source(here::here("R/imput_metadata_2025.R"))


### For land use variables______________________________________________________
nfi_plots |> 
  dplyr::mutate(
    usage = dplyr::case_when(
      uta1 == "0" ~ "wood production",
      uta1 == "2" ~ "park and leisure",
      uta1 == "3" ~ "military",
      uta1 == "5" ~ "regulated area",
      uta1 == "6" ~ "agricultural",
      uta1 == "8" ~ "soil and water protection",
      uta1 %in% c("9", "X") ~ "none",
      uta1 == "A" ~ "network line",
      utip == "A" ~ "agricultural",
      utip == "X" ~ "wood production"
      )) -> nfi_plots


### For forest cover area variables_____________________________________________
nfi_plots |> 
  dplyr::mutate(
    forest_type = dplyr::case_when(
      tm2 == "1" ~ "thicket",
      tm2 == "2" ~ "copse",
      tm2 == "3" ~ "wood",
      tform == "1" ~ "copse",
      tform == "2" ~ "wood")) -> nfi_plots


### For hydrographical variables________________________________________________
nfi_plots |> 
  dplyr::mutate(
    water_vicinity = dplyr::case_when(
      obsriv == "0" ~ "none",
      obsriv == "1" & is.na(obsriv2) ~ "undefined",
      obsriv2 %in% c("1", "2") ~ "pond or lake",
      obsriv2 == "3" ~ "wetland",
      obsriv2 == "4" ~ "stream",
      obsriv2 %in% c("5", "6") ~ "river",
      typriv %in% c("1", "2") ~ "pond or lake",
      typriv == "3" ~ "wetland",
      typriv == "4" ~ "stream",
      typriv %in% c("5", "6") ~ "river",
      is.na(obsriv) & is.na(obsriv2) & is.na(typriv) ~ "none"
      )) -> nfi_plots


### For topographical variables_________________________________________________
# nfi_plots |> 
#   dplyr::mutate(
#     TOPO = dplyr::case_when(
#       obsriv == "0" ~ "none",
#       is.na(obsriv) & is.na(obsriv2) & is.na(typriv) ~ "none"
#       )) -> tt

get.NFImetadata_2025("masque", units = FALSE) # Function to query NFI metadata.

summary(nfi_plots$obsriv2)
tt |> dplyr::filter(is.na(water_vicinity)) -> ttt
summary(tt$campagne)

colnames(nfi_plots)


# ---------------------------------------------------------------------------- #
##### .. 3.XX. Proxy of the canopy structure ----------------------------------
# ---------------------------------------------------------------------------- #
# __________________________________________
### .... 3.XX.1. XXX ----
# __________________________________________



########### *-----------------------------------------------------* ############
################# ******************************************** #################
# -------------------------------------------- #
##### XX. Producing temperature time series #####
# -------------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. XX.1. Preparing data for ClimateEU data extraction -------------------
# ---------------------------------------------------------------------------- #



########### *-----------------------------------------------------* ############
############### *********************************************** ################

###### TO DO LIST #####
# (1) Extract MAT from ClimateEU.
# (2) Extract time since DISTURBANCE??
# (3) Produce proxies for STRUCTURE and TOPO and EXPO ???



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