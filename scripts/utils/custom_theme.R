custom_theme <- theme_minimal(base_family = "Arial") +
  theme(
    axis.text = element_text(size = 12, color = "black"),
    axis.title.x = element_text(size = 12, margin = margin(t = 10)),
    axis.title.y = element_text(size = 12, margin = margin(r = 10)),
    legend.position = "bottom",
    legend.text = element_text(size = 8),
    plot.margin = margin(20, 20, 20, 20),  # Increase margins
    panel.grid.major = element_blank(),
    panel.grid.major.y = element_line(color = "gray90", size = 0.25),
    panel.grid.minor = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black"),  # Bottom spine
    axis.line.y = element_line(color = "black"),  # Left spine
    axis.ticks = element_line(color = "black", size = 0.3),  # Tick lines
    axis.ticks.length = unit(3, "pt"),  # Tick length
    axis.text.x = element_text(size = 8),  # X-axis tick label font size
    axis.text.y = element_text(size = 8),   # Y-axis tick label font size
    legend.key.height = unit(10, "pt"), 
    legend.spacing.y = unit(2, "pt")
  )

#  color scale
custom_colors <- scale_color_manual(
  values = c(
    "in_natura_ingredientes_culinario" = "#1b9e77",  # green
    "processados" = "#d95f02",                       # orange
    "ultraprocessados" = "#990000"                    # dark red
  ),
  labels = c(
    "in_natura_ingredientes_culinario" = "In Natura e Ingredientes",
    "processados" = "Processados",
    "ultraprocessados" = "Ultraprocessados"
  )
)