
##################### Test code for loop #########
columns = c('in_natura_ingredientes_culinario', 'processados', 'ultraprocessados')


fcast <- df_tsibble %>%
  model(NAIVE(in_natura_ingredientes_culinario ~ drift())) %>%
  forecast(h = "2 years")

# getting confidence intervals
fcast <- fcast %>%
  hilo(level = 95) %>%
  unpack_hilo(`95%`)  # this creates columns `lower` and `upper`

fcast <- fcast %>%
  mutate(date = as.Date(ym)) # conversion needed for ggplot native date


#joining the fcast into the df_tsibble
# The forecast database 
fcast_df <- fcast |>
  as_tibble() |>
  select(date, .mean, `95%_lower`, `95%_upper`) |>
  rename(
    mean = .mean,
    lower = `95%_lower`,
    upper = `95%_upper`
  ) |>
  mutate(type = "forecast",
         var = 'In Natura')


# The observed database
observed_df <- df_tsibble |>
  as_tibble() |>
  select(date, in_natura_ingredientes_culinario) |>
  rename(
    mean = in_natura_ingredientes_culinario
  ) |>
  mutate(
    lower = NA,
    upper = NA,
    type = "observed",
    var = 'In Natura'
  )


df_combined <- bind_rows(observed_df, fcast_df)

df_combined_tidy <- df_combined %>%
  pivot_longer(c(mean, lower, upper),
               #names_to = '',
               values_to = 'values')

df_combined_tidy



df_combined_tidy %>%
  filter(name == "mean", type == "observed") %>%
  ggplot(aes(x = date, y = values)) +
  geom_line(color = "steelblue", size = 1) +
  facet_wrap(~ var, ncol = 1, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Observed Mean Values Over Time",
    x = "Date",
    y = "Mean Value"
  )


### GGPLOT

ggplot(df_combined_tidy, aes(x = date, y = values)) +
  geom_line(data = df_combined_tidy %>% 
              filter(name == "mean", 
                     type == "observed",
                     #var == 'processados'
              )) +
  facet_wrap(~ var, ncol = 1, scales = "free_y") +
  theme_minimal()



ggplot(df_combined_tidy, aes(x = date, y = values)) +
  # Observed values
  geom_line(data = df_combined_tidy %>%
              filter(name=='mean',
                     type=='observed',
              )) +
  facet_wrap(~var, ncol=1, scales='free_y') +
  theme_minimal()




df_combined_tidy %>%
  filter(name=='lower',
         type=='forecast',
  )


######## Old code for individual charts ##############


### Chart
ggplot() +
  # Observed values
  geom_line(data = subset(df_combined, date <= ymd("2024-12-31")),
            aes(x = date, y = in_natura_ingredientes_culinario, 
                color = "Observed")) +
  
  # Forecast mean
  geom_line(data = df_combined,
            aes(x = date, y = in_natura_ingredientes_culinario, 
                color = "Forecast"), linetype = 'dotted') +
  
  # Forecast interval
  geom_ribbon(data = df_combined,
              aes(x = date, ymin = lower, 
                  ymax = upper, fill = "Confidence Interval 95%"),
              alpha = 0.2, inherit.aes = FALSE) +
  
  # colors:
  scale_color_manual(
    name = NULL,
    values = c(
      "Observed" = "#1b9e77",  # Green
      "Forecast" = "#1b9e77"    # Green
    ),
    breaks = c("Observed", "Forecast")  # controls the legend order
  ) +
  scale_fill_manual(
    name = NULL,
    values = c("Confidence Interval 95%" = "gray50")  # Light gray ribbon
  ) +
  
  # Scales
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    limits = c(ymd("2018-01-01"), ymd("2027-01-31")),
    expand = c(0, 0)
  ) +
  
  # Labels
  labs(
    #title = "Projeção do consumo de alimentos",
    x = "Year",
    y = "Food Price (R$/Kg)",
    #color = "Série",
    #fill = "Intervalo"
  ) +
  custom_theme 


ggsave("forecast_in_natura_ingredientes_culinario.png",
       dpi = 300,           # High resolution (300 is standard for print)
       width = 7,           # In inches
       height = 4,          # Adjust as needed
       units = "in",        
       bg = "white")        # Prevent transparent background (optional)










# plot 02: Plotting with ggplot - PROCESSADOS

fcast <- df_tsibble %>%
  model(NAIVE(processados ~ drift())) %>%
  forecast(h = "2 years")

# getting confidence intervals
fcast <- fcast %>%
  hilo(level = 95) %>%
  unpack_hilo(`95%`)  # this creates columns `lower` and `upper`

fcast <- fcast %>%
  mutate(date = as.Date(ym)) # conversion needed for ggplot native date

colnames(fcast)

fcast$`95%_lower`
fcast$.mean
fcast$`95%_upper`
fcast$date
df_tsibble$date


#joining the fcast into the df_tsibble
fcast_df <- fcast |>
  as_tibble() |>
  select(date, .mean, `95%_lower`, `95%_upper`) |>
  rename(
    processados = .mean,
    lower = `95%_lower`,
    upper = `95%_upper`
  ) |>
  mutate(type = "forecast")

fcast_df

observed_df <- df_tsibble |>
  as_tibble() |>
  select(date, processados) |>
  mutate(
    #prediction_in_natura_ingredientes_culinario = NA,
    lower = NA,
    upper = NA,
    type = "observed"
  )

observed_df

df_combined <- bind_rows(observed_df, fcast_df)

df_combined$date
class(df_combined$date)




df_combined


### Chart
ggplot() +
  # Observed values
  geom_line(data = subset(df_combined, date <= ymd("2024-12-31")),
            aes(x = date, y = processados, 
                color = "Observed")) +
  
  # Forecast mean
  geom_line(data = df_combined,
            aes(x = date, y = processados, 
                color = "Forecast"), linetype = 'dotted') +
  
  # Forecast interval
  geom_ribbon(data = df_combined,
              aes(x = date, ymin = lower, 
                  ymax = upper, fill = "Confidence Interval 95%"),
              alpha = 0.2, inherit.aes = FALSE) +
  
  # colors:
  scale_color_manual(
    name = NULL,
    values = c(
      "Observed" = "#d95f02",  # Green
      "Forecast" = "#d95f02"    # Green
    ),
    breaks = c("Observed", "Forecast")  # controls the legend order
  ) +
  scale_fill_manual(
    name = NULL,
    values = c("Confidence Interval 95%" = "gray50")  # Light gray ribbon
  ) +
  
  # Scales
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    limits = c(ymd("2018-01-01"), ymd("2027-01-31")),
    expand = c(0, 0)
  ) +
  
  # Labels
  labs(
    #title = "Projeção do consumo de alimentos",
    x = "Year",
    y = "Food Price (R$/Kg)",
    #color = "Série",
    #fill = "Intervalo"
  ) +
  custom_theme 


ggsave("forecast_processados.png",
       dpi = 300,           # High resolution (300 is standard for print)
       width = 7,           # In inches
       height = 4,          # Adjust as needed
       units = "in",        
       bg = "white")        # Prevent transparent background (optional)







# plot 03: Plotting with ggplot - ULTRAPROCESSADOS

fcast <- df_tsibble %>%
  model(NAIVE(ultraprocessados ~ drift())) %>%
  forecast(h = "2 years")

# getting confidence intervals
fcast <- fcast %>%
  hilo(level = 95) %>%
  unpack_hilo(`95%`)  # this creates columns `lower` and `upper`

fcast <- fcast %>%
  mutate(date = as.Date(ym)) # conversion needed for ggplot native date

colnames(fcast)

fcast$`95%_lower`
fcast$.mean
fcast$`95%_upper`
fcast$date
df_tsibble$date


#joining the fcast into the df_tsibble
fcast_df <- fcast |>
  as_tibble() |>
  select(date, .mean, `95%_lower`, `95%_upper`) |>
  rename(
    ultraprocessados = .mean,
    lower = `95%_lower`,
    upper = `95%_upper`
  ) |>
  mutate(type = "forecast")

fcast_df

observed_df <- df_tsibble |>
  as_tibble() |>
  select(date, ultraprocessados) |>
  mutate(
    #prediction_in_natura_ingredientes_culinario = NA,
    lower = NA,
    upper = NA,
    type = "observed"
  )

observed_df

df_combined <- bind_rows(observed_df, fcast_df)

df_combined$date
class(df_combined$date)




df_combined


### Chart
ggplot() +
  # Observed values
  geom_line(data = subset(df_combined, date <= ymd("2024-12-31")),
            aes(x = date, y = ultraprocessados, 
                color = "Observed")) +
  
  # Forecast mean
  geom_line(data = df_combined,
            aes(x = date, y = ultraprocessados, 
                color = "Forecast"), linetype = 'dotted') +
  
  # Forecast interval
  geom_ribbon(data = df_combined,
              aes(x = date, ymin = lower, 
                  ymax = upper, fill = "Confidence Interval 95%"),
              alpha = 0.2, inherit.aes = FALSE) +
  
  # colors:
  scale_color_manual(
    name = NULL,#'Ultraprocessed'
    values = c(
      "Observed" = "#990000",  # Green
      "Forecast" = "#990000"    # Green
    ),
    breaks = c("Observed", "Forecast")  # controls the legend order
  ) +
  scale_fill_manual(
    name = NULL,
    values = c("Confidence Interval 95%" = "gray50")  # Light gray ribbon
  ) +
  
  # Scales
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    limits = c(ymd("2018-01-01"), ymd("2027-01-31")),
    expand = c(0, 0)
  ) +
  
  # Labels
  labs(
    #title = "Projeção do consumo de alimentos",
    x = "Year",
    y = "Food Price (R$/Kg)",
    #color = "Série",
    #fill = "Intervalo"
  ) +
  custom_theme 


ggsave("forecast_ultraprocessados.png",
       dpi = 300,           # High resolution (300 is standard for print)
       width = 7,           # In inches
       height = 4,          # Adjust as needed
       units = "in",        
       bg = "white")        # Prevent transparent background (optional)











########### Plotting ACFS #############

acf_to_df <- function(series, max.lag = 26, type = "Original") {
  acf_result <- acf(series, lag.max = max.lag, plot = FALSE)
  
  # If series is a ts object, multiply lags by frequency to get actual lag numbers
  lag_vals <- if (is.ts(series)) {
    acf_result$lag * frequency(series)
  } else {
    acf_result$lag
  }
  
  data.frame(
    lag = as.numeric(lag_vals),
    acf = acf_result$acf,
    ci = qnorm((1 + 0.95)/2)/sqrt(acf_result$n.used),  # 95% CI
    Type = type
  )
}

plot_acf <- function(data, title_main = "") {
  ggplot(data, aes(x = lag, y = acf)) +
    geom_hline(yintercept = 0, color = "gray60") +
    geom_hline(aes(yintercept = ci), linetype = "dashed", color = "gray40") +
    geom_hline(aes(yintercept = -ci), linetype = "dashed", color = "gray40") +
    geom_segment(aes(xend = lag, yend = 0), color = "black") +
    geom_point(color = "black") +
    scale_x_continuous(
      breaks = c(0, 12, 24),  # Highlight 0, 12, and 24
      labels = c("0", "12", "24"),  # Add corresponding labels
      expand = c(0, 0)  # Remove extra space on the axis
    ) +
    labs(title = title_main, x = "Lags", y = "Autocorrelations") +
    theme(
      axis.title.x = element_text(size = 14),  # Adjust x-axis label size
      axis.title.y = element_text(size = 14),  # Adjust y-axis label size
      axis.text.x = element_text(size = 12),   # Adjust x-axis tick label size
      axis.text.y = element_text(size = 12),   # Adjust y-axis tick label size
      plot.title = element_text(size = 16, hjust = 0.5),  # Center the main title
      strip.text = element_text(size = 14),  # Adjust facet labels size
      plot.subtitle = element_text(size = 14)  # Subtitle size
    ) +
    custom_theme +
    facet_wrap(~Type, #scales = "free_x", 
               ncol = 2, strip.position = "top")  # Show x-axis for each facet
}

# Combine the data from different series
data_combined <- bind_rows(
  acf_to_df(in_natura, type = "In Natura"),
  acf_to_df(diff(in_natura), type = "In Natura (Differenced)"),
  acf_to_df(processados, type = "Processed"),
  acf_to_df(diff(processados), type = "Processed (Differenced)"),
  acf_to_df(ultraprocessados, type = "Ultraprocessed"),
  acf_to_df(diff(ultraprocessados), type = "Ultraprocessed (Differenced)")
)

# Plot with facets and reduced vertical spacing
plot_acf(data_combined) +
  theme(
    panel.spacing = unit(2, "lines")  # Adjust vertical space between facets
  )




