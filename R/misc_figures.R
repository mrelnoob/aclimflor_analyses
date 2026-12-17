# ---------------------------------------------------------------------------- #
############## *-------------------------------------------------* #############
######################## Miscellaneous graphical outputs #######################
############## *-------------------------------------------------* #############
# ---------------------------------------------------------------------------- #


################# ******************************************** #################
# -------------------------------------------- #
##### 1. Plots related to data preparation #####
# -------------------------------------------- #
##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 1.1. Average plot elevation per year --------------------------------
# ---------------------------------------------------------------------------- #

## Importing the plot dataset___________________________________________________
nfi_plots <- readr::read_csv2(file = here::here("output/tables/nfi_plots_clean.csv"),
                              col_types = readr::cols(idp = readr::col_factor()))
nfi_plots |> 
  dplyr::mutate(dplyr::across(where(is.character), factor)) |> 
  dplyr::select(-campagne.y) |> 
  dplyr::rename(campagne = campagne.x) -> nfi_plots


## Preparing data_______________________________________________________________
nfi_plots |> dplyr::group_by(campagne) |> 
  dplyr::summarise(mean_elevation = mean(elevation, na.rm = TRUE)) -> aaa

aaa |> dplyr::mutate(
  group = dplyr::case_when(
    campagne <= 2015 ~ "Before 2016",
    campagne > 2015 ~ "After 2016"
    )
  ) -> bbb

# dplyr::filter(campagne.x > 2015) |>
# dplyr::summarise(average = mean(mean_elevation, na.rm = TRUE))


## Actual plotting______________________________________________________________
my_plot <- ggplot2::ggplot(data = bbb, # Creates an empty canva for the penguins data.
                mapping = ggplot2::aes(x = campagne,
                                       y = mean_elevation)) +  # To indicate which variables are 
  # to be plotted (at the global level).
  ggplot2::geom_point(size = 3, mapping = ggplot2::aes(color = group)) + 
  ggplot2::labs(color = "") + # To choose the legend title.
  ggplot2::geom_hline(yintercept = 474, colour = "orange2", linewidth = 1.2) + 
  ggplot2::geom_hline(yintercept = 439, colour = "black", linewidth = 1.2) + 
  ggplot2::labs(title = "Mean elevation of NFI plots between 2005 and 2025",
                subtitle = "Only for plots retained for further analyses",
                x = "NFI campain (year)", y = "Elevation a.s.l. (m)") +
  ggthemes::scale_color_colorblind() # Colours adapted to colourblind people.
# NOTE that you could also leave the ggplot() arguments empty and specify data and mappings in 
# each individual geom function.


## Exporting the plot___________________________________________________________
ggplot2::ggsave(my_plot, 
                filename = "yearly_plot_elevation.png",
                path = here::here("output/plots/"),
                device = "png",
                width = 7, height = 5, units = "in")





##### __________________________ #####
# ---------------------------------------------------------------------------- #
##### .. 1.2. CTI correlation matrix -----------------------------------------
# ---------------------------------------------------------------------------- #

## Importing the CTI dataset____________________________________________________
nfi_cti <- readr::read_csv2(file = here::here("output/tables/nfi_cti.csv"),
                              col_types = readr::cols(idp = readr::col_factor()))


## Actual plotting with {ggcorrplot}____________________________________________
# # To compute the correlation matrix:
# res.cor.cti <- round(stats::cor(nfi_cti[2:ncol(nfi_cti)], use = "complete.obs", 
#                                 method = "spearman"), 2)
# # To compute a matrix of correlation p-values:
# res.pcor.cti <- ggcorrplot::cor_pmat(x = nfi_cti[2:ncol(nfi_cti)], method = "spearman")
# 
# res.corplot <- ggcorrplot::ggcorrplot(corr = res.cor.cti, 
#                                       outline.col = "palevioletred3",
#                                       ggtheme = ggplot2::theme_classic,
#                                       colors = c("turquoise4", "white", "coral1"),
#                                       p.mat = res.pcor.cti,
#                                       insig = "blank", # To empty non-significant correlations (note that it
#                                       # doesn't work with mixed layout, i.e. with both upper and lower methods).
#                                       cell.grid = TRUE, # To have numbers within cells and not at crossings.
#                                       upper.method = "square",
#                                       lower.method = "number",
#                                       lab_size = 4, # To set the size of labels (including numbers).
#                                       legend.title = "Spearman \ncorrelation \ncoefficient")
# # This code forces ggcorplot() to remove the variable names written on the diagonal:
# for (i in seq_along(res.corplot$layers)) {
#   l <- res.corplot$layers[[i]]
#   if (inherits(l$geom, "GeomText") && is.null(l$mapping$colour)) {
#     l$mapping$label <- quote("")   # No more text within the diagonal.
#   }
# }
# res.corplot


## Actual plotting with {GGally}________________________________________________
my_plot <- GGally::ggcorr(nfi_cti[2:ncol(nfi_cti)], 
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


## Exporting the plot___________________________________________________________
ggplot2::ggsave(my_plot, 
                filename = "CTI_correlation_matrix.png",
                path = here::here("output/plots/"),
                device = "png",
                width = 14, height = 8, units = "in")











