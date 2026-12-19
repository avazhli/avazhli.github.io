# theme_japandi.R
# A ggplot2 theme and color palette that match the website's Japandi style.
# Use it in each project's setup chunk with:  source("theme_japandi.R")
# (adjust the path, e.g. "../theme_japandi.R", if the .qmd is in a subfolder)

library(ggplot2)

# Palette taken from the site's colors
japandi_colors <- c(
  sage       = "#A4A291",
  wood       = "#8B6F4E",
  terracotta = "#C28E7A",
  olive      = "#464831",
  beige      = "#D7C9B6",
  coffee     = "#734E30"
)

# Custom theme: ivory "card" background, so plots read well in light AND dark mode
theme_japandi <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background  = element_rect(fill = "#F2EFE9", color = NA),
      panel.background = element_rect(fill = "#F2EFE9", color = NA),
      panel.grid.major = element_line(color = "#D7C9B6", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#3A3A3A"),
      plot.title       = element_text(face = "bold", size = rel(1.2)),
      plot.subtitle    = element_text(color = "#8B6F4E"),
      plot.caption     = element_text(color = "#8B6F4E", hjust = 0),
      legend.position  = "bottom",
      plot.margin      = margin(12, 12, 12, 12)
    )
}

# Make it the default for every plot in the document
theme_set(theme_japandi())

# Shortcuts for discrete color / fill scales
scale_fill_japandi  <- function(...) scale_fill_manual(values = unname(japandi_colors), ...)
scale_color_japandi <- function(...) scale_color_manual(values = unname(japandi_colors), ...)
