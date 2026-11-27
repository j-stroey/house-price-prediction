# Loading packages:
pacman::p_load(tidyverse, randomForest, glmnet, sf, rio, ggtext, glue)

# Setting seed for reprodicability
set.seed(123)

# Plot colors
bse_blue <- "#00849B"
jonas_blue <- "#292CEB"
jonas_orange <- "#CB710C"
jonas_green <- "#047719"
jonas_purple <- "#883AA7"
jonas_teal <- "#087E83"
jonas_red <- "#B83246"

jonas_colors <- c(
  blue = jonas_blue,
  orange = jonas_orange,
  green = jonas_green,
  purple = jonas_purple,
  teal = jonas_teal,
  red = jonas_red
)

# Default theme for all ggplots in this session
ggplot2::theme_set(
  ggplot2::theme_bw(base_size = 12, base_family = "mono") +
    ggplot2::theme(
      plot.title = ggtext::element_markdown(family = "mono", face = "plain"),
      plot.subtitle = ggtext::element_markdown(),
      plot.caption = ggtext::element_markdown(),
      plot.title.position = "plot",
      axis.title.x = ggtext::element_markdown(),
      axis.title.y = ggtext::element_markdown(),
      legend.title = ggtext::element_markdown(),
      legend.text = ggtext::element_markdown(),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
)
