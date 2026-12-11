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
