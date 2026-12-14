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
  dplyr::mutate(dplyr::across(where(is.character), factor)) -> nfi_plots


## Importing the floristic dataset______________________________________________
nfi_flora <- readr::read_csv2(file = here::here("output/tables/nfi_flora_clean.csv"),
                              col_types = readr::cols(cd_ref = readr::col_factor(),
                                                      valid_name = readr::col_factor(),
                                                      inpn_group = readr::col_factor(),
                                                      abond = readr::col_factor(
                                                        ordered = TRUE,
                                                        levels = c("1", "2", "3", "4", "5"))))


## Importing the taxa traits dataset____________________________________________
nfi_traits <- readr::read_csv2(file = here::here("output/tables/nfi_traits_clean.csv"))
nfi_traits |> 
  dplyr::mutate(dplyr::across(where(is.character), factor)) -> nfi_traits

summary(nfi_traits)
nfi_traits |> dplyr::filter(accepted_name == "Plantago subulata")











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



###### TO DO LIST #####
# (1) AAA