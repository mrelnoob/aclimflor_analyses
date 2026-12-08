##### FIGURES for presentations ######

nfi_plots2 |> dplyr::group_by(campagne.x) |> 
  dplyr::summarise(mean_elevation = mean(elevation, na.rm = TRUE)) -> aaa

aaa |> dplyr::mutate(
  campagne.x = as.numeric(levels(campagne.x))) |> 
  dplyr::mutate(
    group = dplyr::case_when(
      campagne.x <= 2015 ~ "Before 2016",
      campagne.x > 2015 ~ "After 2016",
    )
  ) -> aa


# dplyr::filter(campagne.x > 2015) |>
# dplyr::summarise(average = mean(mean_elevation, na.rm = TRUE))

ggplot2::ggplot(data = aa, # Creates an empty canva for the penguins data.
                mapping = ggplot2::aes(x = campagne.x,
                                       y = mean_elevation)) +  # Indicates which variables to plot (at
  # the global level).
  ggplot2::geom_point(size = 3, mapping = ggplot2::aes(color = group)) + 
  ggplot2::geom_hline(yintercept = 474, colour = "gold", linewidth = 1.5) + 
  ggplot2::geom_hline(yintercept = 439, colour = "black", linewidth = 1.5) + 
  ggplot2::labs(title = "Mean elevation of NFI plots between 2005 and 2025",
                subtitle = "Only for plots retained for further analyses",
                x = "NFI campain (year)", y = "Elevation a.s.l. (m)") +
  ggthemes::scale_color_colorblind() # Colours adapted to colourblind people.
# NOTE that you could also leave the ggplot() arguments empty and specify data and mappings in each
# individual geom function.
