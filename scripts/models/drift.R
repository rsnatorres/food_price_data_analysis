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






################### Time Series Modelling ##############
# For some theory and practice applications in R look at https://otexts.com/fpp3/index.html


# Convert row names to a date column
# Create a lookup vector to translate Portuguese months
meses <- c("jan" = 1, "fev" = 2, "mar" = 3, "abr" = 4, "mai" = 5, "jun" = 6,
           "jul" = 7, "ago" = 8, "set" = 9, "out" = 10, "nov" = 11, "dez" = 12)
df <- df %>%
  mutate(
    mes_num = meses[mês],
    date = make_date(year = ano, month = mes_num),
    ym = yearmonth(date) # this one will be required for NAIVE modeling
  )



# now we can convert it into a tssible format
# Step 2: Create tsibble with yearmonth index
df_tsibble <- df %>% # Convert date to yearmonth
  as_tsibble(index = ym) 
  

# checks
index(df_tsibble)
colnames(df_tsibble)
has_gaps(df_tsibble)  # check time regularity: should return False
interval(df_tsibble) # check time regularity: should return '1M' (1 month)


#### Benchmark methods ####
# benchmark methods can be consulted in https://otexts.com/fpp3/simple-methods.html

### Model 01: # TSLM: trend series linear model
model <- df_tsibble %>%
  model( 
    trend_model = TSLM(in_natura_ingredientes_culinario ~ trend())
  )
# check model results
model %>% 
  glance()
# plot forecast
model %>%
  forecast(h = "2 years") %>%
  autoplot(df_tsibble)


class(df_tsibble$ym)

# plot 01: Plotting with ggplot - In Natura

fcast <- df_tsibble %>%
  model(NAIVE(in_natura_ingredientes_culinario ~ drift())) %>%
  forecast(h = "2 years") %>%
  hilo(level = 95) %>% # getting confidence intervals
  unpack_hilo(`95%`) %>% # this creates columns `lower` and `upper`
  mutate(date = as.Date(ym)) # conversion needed for ggplot native date


fcast


conflicts()


colnames(fcast)
class(fcast)

fcast$`95%_lower`
fcast$.mean
fcast$`95%_upper`
fcast$date
df_tsibble$date



#joining the fcast into the df_tsibble
# The forecast database

fcast_df <- fcast |>
  as_tibble() |>
  dplyr::select(date, .mean, `95%_lower`, `95%_upper`) |>
  rename(
    mean = .mean,
    lower = `95%_lower`,
    upper = `95%_upper`
  ) |>
  mutate(type = "forecast",
         var = 'In Natura')

fcast_df


# The observed database
observed_df <- df_tsibble |>
  as_tibble() |>
  dplyr::select(date, in_natura_ingredientes_culinario) |>
  rename(
    mean = in_natura_ingredientes_culinario
  ) |>
  mutate(
    lower = NA,
    upper = NA,
    type = "observed",
    var = 'In Natura'
  )

observed_df

df_combined <- bind_rows(observed_df, fcast_df)

df_combined$date
class(df_combined$date)


df_combined

df_combined_tidy <- df_combined %>%
  pivot_longer(c(mean, lower, upper),
               #names_to = '',
               values_to = 'values')

df_combined_tidy





##### Loop 
columns = c('in_natura_ingredientes_culinario', 'processados', 'ultraprocessados')


# Function to generate forecast and tidy output for a single column
forecast_var <- function(var_name) {
  # Dynamically create formula: y ~ drift()
  fml <- as.formula(paste0(var_name, " ~ drift()"))
  
  # Fit + forecast
  fcast <- df_tsibble %>%
    model(NAIVE(!!fml)) %>%
    forecast(h = "2 years") %>%
    hilo(level = 95) %>%
    unpack_hilo(`95%`) %>%
    mutate(date = as.Date(ym)) # assuming 'ym' is your date column
  
  # Forecast data
  fcast_df <- fcast |>
    as_tibble() |>
    dplyr::select(date, .mean, `95%_lower`, `95%_upper`) |>
    rename(
      mean = .mean,
      lower = `95%_lower`,
      upper = `95%_upper`
    ) |>
    mutate(
      type = "forecast",
      var = var_name
    )
  
  # Observed data
  observed_df <- df_tsibble |>
    as_tibble() |>
    dplyr::select(date, !!sym(var_name)) |>
    rename(mean = !!sym(var_name)) |>
    mutate(
      lower = NA,
      upper = NA,
      type = "observed",
      var = var_name
    )
  
  # Combine and tidy
  bind_rows(observed_df, fcast_df) %>%
    pivot_longer(c(mean, lower, upper), values_to = "values")
}

# Apply to all variables and combine
df_combined_tidy <- map_dfr(columns, forecast_var)

df_combined_tidy



#### ggplot benchmark models ----
ggplot(df_combined_tidy, aes(x = date, y = values)) +
  # Observed values
  geom_line(data = df_combined_tidy %>%
              filter(name=='mean',
                     type=='observed',
                     ),
            aes(color=interaction(var, type))) +
  
  # Forecast mean
  geom_line(data = df_combined_tidy %>%
              filter(name=='mean',
                     type=='forecast',
              ),
            aes(color=interaction(var, type)),
            linetype='dotted') + 


  # Forecast interval --> need to convert to wide to plot ribbons
  geom_ribbon(data = df_combined_tidy %>%
                filter(name %in% c("lower", "upper"),
                       type == "forecast") %>%
                dplyr::select(date, var, name, values) %>%
                pivot_wider(names_from = name, values_from = values),
              aes(x = date, 
                  ymin = lower, 
                  ymax = upper, 
                  fill = "Confidence Interval 95%"),
                  alpha = 0.2, inherit.aes = FALSE) +
  
    facet_wrap(~var, 
               ncol=1, 
               scales='fixed',
               labeller = as_labeller(c(
                 "in_natura_ingredientes_culinario" = "Unprocessed or minimally processed foods and culinary ingredients",
                 "processados" = "Processed foods",
                 "ultraprocessados" = "Ultra-processed foods products"
               ))) +
  
  
  
  # Custom colors and labels for the lines
  scale_color_manual(
    values = c(
      "in_natura_ingredientes_culinario.observed" = "#1b9e77",
      "in_natura_ingredientes_culinario.forecast" = "#1b9e77",
      "processados.observed" = "#e67e22",
      "ultraprocessados.observed" = "#c0392b",
      
      "processados.forecast" = "#e67e22",
      "ultraprocessados.forecast" = "#c0392b"
    ),
    labels = c(
      "in_natura_ingredientes_culinario.observed" = "Unprocessed or minimally processed foods \n and culinary ingredients (Observed)",
      "in_natura_ingredientes_culinario.forecast" = "Unprocessed or minimally processed foods \n and culinary ingredients (Forecasted)",
      "processados.observed" = "Processed foods (Observed)",
      "processados.forecast" = "Processed foods (Forecasted)",
      "ultraprocessados.observed" = "Ultraprocessed food products \n (Observed)",
      "ultraprocessados.forecast" = "Ultraprocessed food products \n (Forecasted)"
    ),
    breaks = c(
      "in_natura_ingredientes_culinario.observed",
      "in_natura_ingredientes_culinario.forecast",
      "processados.observed",
      "processados.forecast",
      "ultraprocessados.observed",
      "ultraprocessados.forecast"
    )
  ) +
  
  # Confidence interval fill
  scale_fill_manual(
    values = c("Confidence Interval 95%" = "gray60"),
    labels = c("Confidence Interval 95%")
  ) +
  
  # Scales
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    limits = c(ymd("2018-01-01"), ymd("2027-01-31")),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
  breaks = seq(14, 26, by = 2),       # major ticks
  minor_breaks = seq(14, 26, by = 1)  # minor ticks
  ) +

  # Labels
  labs(
    x = "Year",
    y = "Food Price (R$/Kg)",

  ) +
  custom_theme +
  guides(
    color = guide_legend(
      order = 1,
      ncol = 2,
      byrow = TRUE,
      title = NULL
    ),
    fill = guide_legend(
      order = 2,
      title = NULL,
      override.aes = list(alpha = 0.2)  # Ensures fill ribbon shows correctly
    )
  ) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",  # Stack the guides vertically
    legend.box.just = "center",  # Center-align the whole legend block
  )
  #theme(strip.text = element_blank()) # tirar títulos das facets




file_path <- file.path(images_dir, "benchmark_forecast_food_grand_groups_price.png")

ggsave(filename = file_path,
       dpi = 300,           # High resolution (300 is standard for print)
       width = 5.5,           # In inches
       height = 6,          # Adjust as needed
       units = "in",        
       bg = "white")  
