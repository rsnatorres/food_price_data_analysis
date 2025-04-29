# Header ------------------------
source("_packages.R")

source("scripts/utils/custom_theme.R")

working_dir <- Sys.getenv("WORKING_DIR")
data_dir    <- Sys.getenv("DATA_DIR")
images_dir  <- Sys.getenv("IMAGES_DIR")

# List all .dta files in the data dir
dta_files <- list.files(pattern = "\\.dta$")
dta_files

file_path <- file.path(data_dir,
 "banco_tendencia_2018-2024_25_03_25_TCaldeira.dta")
df <- haven::read_dta(file_path)

df_ts <- ts(df[, c("in_natura_ingredientes_culinario", "processados", "ultraprocessados")],
            start = c(2018, 1), frequency = 12)
df_ts
# Header ------------------------






# Create a data frame from the ts object
df_plot <- as.data.frame(df_ts)

# Add date sequence based on ts time index
df_plot$date <- seq(as.Date("2018-01-01"), by = "month", length.out = nrow(df_plot))

# Reshape to long format for ggplot
df_long <- pivot_longer(df_plot, cols = -date, names_to = "categoria", values_to = "preco")


# Y-axis & x-axis limits
y_min <- 0.92 * min(df_long$preco, na.rm = TRUE)
y_max <- 1.08 * max(df_long$preco, na.rm = TRUE)
x_min <- min(df_long$date)
x_max <- max(df_long$date)


# Dates
inicio_pandemia <- ymd("2020-03-11")
fim_pandemia <- ymd("2023-05-05")
evento_especial <- ymd("2018-05-21")
pandemia_center <- inicio_pandemia + (fim_pandemia - inicio_pandemia) / 2


ggplot(df_long, aes(x = date, y = preco, color = categoria)) +
  geom_line(size = 1) +
  
  # Highlight pandemic
  annotate("rect",
           xmin = inicio_pandemia, xmax = fim_pandemia,
           ymin = -Inf, ymax = +Inf,
           alpha = 0.3, fill = "gray") +
  
  # Pandemic label
  annotate("text",
           x = pandemia_center,
           y = 0.95 * y_max,
           label = "Pandemic",
           size = 4, family = "Arial", color = "black") +
  
  # Event line and annotation
  geom_vline(xintercept = as.numeric(evento_especial),
             linetype = "dashed", color = "black") +
  
  annotate("text",
           x = evento_especial + days(40),
           y = y_max * 0.98,
           label = "Truck Drivers \n Strike",
           hjust = 0,
           size = 3, family = "Arial", color = "black") +
  
  
  # Manual colors here!
  scale_color_manual(
    values = c(
      "in_natura_ingredientes_culinario" = "#1b9e77",  # green
      "processados" = "#d95f02",                       # orange
      "ultraprocessados" = "#990000"                   # reddish-pink # mudar
    ),
    labels = c(
      "in_natura_ingredientes_culinario" = "In Natura e Ingredientes",
      "processados" = "Processados",
      "ultraprocessados" = "Ultraprocessados"
    )
  ) +
  
  
  scale_x_date(date_breaks = "1 year", date_labels = "%Y",
               limits = c(ymd("2018-01-01"), ymd("2025-02-28")), 
               expand = c(0, 0)) +
  
  scale_y_continuous(
    limits = c(y_min, y_max),
    breaks = seq(floor(y_min), ceiling(y_max), by = 3)
  ) +
  
  labs(
    x = "Year",
    y = "Real Price (R$/KG)",
    color = NULL
  ) +
  
  theme_minimal(base_family = "Arial") +
  theme(
    axis.text = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 12, margin = margin(t = 10)),  # Top padding (pushes title away from x-axis ticks)
    axis.title.y = element_text(size = 12, margin = margin(r = 10)),
    legend.position = "bottom",
    legend.text = element_text(size = 10),
    # Add margins
    plot.margin = margin(20, 20, 20, 20),  # Increase margins (top, right, bottom, left)
    
    # Remove grid lines
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    
    
    # Show only left and bottom axes
    panel.border = element_blank(),  # Remove default border
    axis.line.x = element_line(color = "black"),  # Bottom spine
    axis.line.y = element_line(color = "black"),   # Left spine
    # Enable major ticks
    axis.ticks = element_line(color = "black", size = 0.3),  # tick lines
    axis.ticks.length = unit(3, "pt")                        # tick length
  )


# Build the full file path
file_path <- file.path(images_dir, "food_price_grand_groups.png")


# Save the plot
ggsave(filename = file_path,
       dpi = 300,           # High resolution
       width = 7,           
       height = 4,          
       units = "in",
       bg = "white")




## Seasonality
in_natura <- df_ts[, 'in_natura_ingredientes_culinario']
processados <- df_ts[, 'processados']
ultraprocessados <- df_ts[, 'ultraprocessados']


acf(in_natura, lag.max=36, main='ACF', xlab='Lags', ylab='')
pacf(in_natura, lag.max=36, main='PACF', xlab='Lags', ylab='') # high peack in first lag --> suggests non-stationarity
acf(processados, lag.max=36, main='ACF', xlab='Lags', ylab='')
pacf(processados, lag.max=36, main='PACF', xlab='Lags', ylab='') 
acf(ultraprocessados, lag.max=36, main='ACF', xlab='Lags', ylab='')
pacf(ultraprocessados, lag.max=36, main='PACF', xlab='Lags', ylab='') 
# ACF: series are decreasing smoothly suggesting unit root
# ACF: also there is no oscilation or peaks in ACF suggesting non-seasonality


#### ATENTION: These decomposition assumes seasonality exists in the data
plot(decompose(in_natura)) # aditivo
plot(stl(in_natura, s.window='periodic')) # multiplicativo