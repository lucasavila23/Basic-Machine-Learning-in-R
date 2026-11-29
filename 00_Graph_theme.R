# 00_Graph_theme.R - One graph style for the whole project (EDA + modelling)
# source("00_Graph_theme.R") at the top of each script.

library(ggplot2)
library(ggthemes)  # theme_economist()
library(scales)

dir.create("graphs/EDA", recursive = TRUE, showWarnings = FALSE)
dir.create("graphs/Modeling", recursive = TRUE, showWarnings = FALSE)

# Fixed colors: bad is always red, good is always blue (checked for colorblind separation)
risk_colors = c(bad = "#E3120B", good = "#006BA2")

theme_project = function() {
  theme_economist() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0, margin = margin(b = 4)),
      plot.subtitle = element_text(size = 10, hjust = 0, margin = margin(b = 8)),
      plot.caption = element_text(size = 8, hjust = 0, colour = "grey30", margin = margin(t = 12)),
      axis.title = element_text(size = 10, face = "bold"),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y = element_text(margin = margin(r = 8)),
      axis.text = element_text(size = 9),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_text(size = 10, face = "bold"),
      legend.text = element_text(size = 10),
      strip.text = element_text(face = "bold", size = 10, hjust = 0),
      plot.margin = margin(15, 20, 12, 15)  # room on every side so nothing is cut
    )
}

fill_risk = function() scale_fill_manual("Credit risk", values = risk_colors)
color_risk = function() scale_colour_manual("Credit risk", values = risk_colors)

# Save every graph the same way: high resolution, fixed size, Economist background
save_graph = function(plot, folder, name, width = 8, height = 5) {
  ggsave(file.path("graphs", folder, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "#d5e4eb")
}
