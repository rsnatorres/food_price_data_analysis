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

df_ts <- ts(df[, c("in_natura_ingredientes_culinario", "processados", "ultraprocessados")], # nolint
            start = c(2018, 1), frequency = 12)
df_ts
# Header ------------------------





### Testing Models Machine ----------
in_natura <- df_ts[, "in_natura_ingredientes_culinario"]
processados <- df_ts[, "processados"]
ultraprocessados <- df_ts[, "ultraprocessados"]


# In natura
plot(in_natura)
adf.test(in_natura)
summary(ur.df(in_natura, type = c("trend"), lags = 4, selectlags =  "BIC"))


par(mfrow = c(2,1))
## ACF
acf(in_natura, lag.max=36, main = "ACF", xlab="lags", ylab="autocorrelations")

## PACF 
pacf(in_natura, lag.max=36, main = "PACF", xlab="lags", ylab="autocorrelations")

## ACF (dif)
acf(diff(in_natura), lag.max=36, main = "ACF", xlab="lags", ylab="autocorrelations")

## PACF (dif) 
pacf(diff(in_natura), lag.max=36, main = "PACF", xlab="lags", ylab="autocorrelations")

## Model
mod1 <- Arima(in_natura, order = c(1,1,0)); mod1
mod2 <- Arima(in_natura, order = c(0,1,1)); mod2
mod3 <- Arima(in_natura, order = c(1,1,1)); mod3
mod4 <- Arima(in_natura, order = c(0,1,1), seasonal=list(order=c(1,1,0), period=12)); mod4
mod5 <- Arima(in_natura, order = c(0,1,1), seasonal=list(order=c(0,1,1), period=12)); mod5
mod6 <- Arima(in_natura, order = c(0,1,1), seasonal=list(order=c(1,1,1), period=12)); mod6
mod7 <- Arima(in_natura, order = c(0,1,1), seasonal=list(order=c(0,1,0), period=12)); mod7

AIC(mod1, mod2, mod3, mod4, mod5, mod6, mod7)
BIC(mod1, mod2, mod3, mod4, mod5, mod6, mod7)

mod.chosen <- mod5

# model choosed: ARIMA(0,1,1)
fc_mod <- forecast::forecast(mod.chosen, h = 24)
plot(fc_mod,
     showgap=F,
     fcol="red",
     flty="dashed")

# estimation
summary(mod.chosen)


# diagnosis
coeftest(mod.chosen)
tsdiag(mod.chosen)
res <- residuals(mod.chosen) # change the model here!
Box.test(res, lag=12, type="Ljung-Box") # H0: non serial autocorrelation
ArchTest(mod.chosen$residuals) # H0: no ARCH effects
jarque.bera.test(res)



# Processados
plot(processados)
adf.test(processados)
summary(ur.df(processados, type = c("trend"), lags = 4, selectlags =  "BIC"))

par(mfrow = c(2,1))
## ACF
acf(processados, lag.max=36, main = "ACF", xlab="lags", ylab="autocorrelations")

## PACF 
pacf(processados, lag.max=36, main = "PACF", xlab="lags", ylab="autocorrelations")

## ACF (dif)
acf(diff(processados), lag.max=36, main = "ACF", xlab="lags", ylab="autocorrelations")

## PACF (dif) 
pacf(diff(processados), lag.max=36, main = "PACF", xlab="lags", ylab="autocorrelations")

## Model
mod1 <- Arima(processados, order = c(1,1,0)); mod1
mod2 <- Arima(processados, order = c(0,1,1)); mod2
mod3 <- Arima(processados, order = c(1,1,1)); mod3
mod4 <- Arima(processados, order = c(0,1,1), seasonal=list(order=c(1,1,0), period=12)); mod4
mod5 <- Arima(processados, order = c(0,1,1), seasonal=list(order=c(0,1,1), period=12)); mod5
mod6 <- Arima(processados, order = c(0,1,1), seasonal=list(order=c(1,1,1), period=12)); mod6
mod7 <- Arima(processados, order = c(0,1,2), seasonal=list(order=c(1,1,2), period=12)); mod7

AIC(mod1, mod2, mod3, mod4, mod5, mod6, mod7)
BIC(mod1, mod2, mod3, mod4, mod5, mod6, mod7)

mod.chosen <- mod5

# model choosed: ARIMA(0,1,1)
fc_mod <- forecast(mod.chosen, h = 24)
plot(fc_mod,
     showgap=F,
     fcol="red",
     flty="dashed")

# estimation
summary(mod.chosen)

# diagnosis
coeftest(mod.chosen)
tsdiag(mod.chosen)
res <- residuals(mod.chosen) # change the model here!
Box.test(res, lag=12, type="Ljung-Box") # H0: non serial autocorrelation
ArchTest(mod.chosen$residuals) # H0: no ARCH effects
jarque.bera.test(res)




# Ultraprocessados
plot(ultraprocessados)
adf.test(ultraprocessados)
summary(ur.df(ultraprocessados, type = c("trend"), lags = 4, selectlags =  "BIC"))

par(mfrow = c(2,1))
## ACF
acf(ultraprocessados, lag.max=36, main = "ACF", xlab="lags", ylab="autocorrelations")

## PACF 
pacf(ultraprocessados, lag.max=36, main = "PACF", xlab="lags", ylab="autocorrelations")

## ACF (dif)
acf(diff(ultraprocessados), lag.max=36, main = "ACF", xlab="lags", ylab="autocorrelations")

## PACF (dif) 
pacf(diff(ultraprocessados), lag.max=36, main = "PACF", xlab="lags", ylab="autocorrelations")

## Model
mod1 <- Arima(ultraprocessados, order = c(1,1,0)); mod1
mod2 <- Arima(ultraprocessados, order = c(0,1,1)); mod2
mod3 <- Arima(ultraprocessados, order = c(1,1,1)); mod3
mod4 <- Arima(ultraprocessados, order = c(0,1,1), seasonal=list(order=c(1,1,0), period=12)); mod4
mod5 <- Arima(ultraprocessados, order = c(0,1,1), seasonal=list(order=c(0,1,1), period=12)); mod5
mod6 <- Arima(ultraprocessados, order = c(0,1,1), seasonal=list(order=c(1,1,1), period=12)); mod6
mod7 <- Arima(ultraprocessados, order = c(1,1,2), seasonal=list(order=c(1,1,1), period=12)); mod7


AIC(mod1, mod2, mod3, mod4, mod5, mod6, mod7)
BIC(mod1, mod2, mod3, mod4, mod5, mod6, mod7)


mod.chosen <- mod5

# model choosed: ARIMA(0,1,1)
fc_mod <- forecast(mod.chosen, h = 24)
plot(fc_mod,
     showgap=F,
     fcol="red",
     flty="dashed")

# estimation
summary(mod.chosen)

# diagnosis
coeftest(mod.chosen)
tsdiag(mod.chosen)
res <- residuals(mod.chosen) # change the model here!
Box.test(res, lag=12, type="Ljung-Box") # H0: non serial autocorrelation
ArchTest(mod.chosen$residuals) # H0: no ARCH effects
jarque.bera.test(res)






# diagnosis comparison
mod.chosen <- Arima(in_natura, order = c(0,1,1), seasonal=list(order=c(0,1,1), period=12)); mod5
res <- residuals(mod.chosen) # change the model here!
Box.test(res, lag=12, type="Ljung-Box") # H0: non serial autocorrelation
ArchTest(mod.chosen$residuals) # H0: no ARCH effects
jarque.bera.test(res)

mod.chosen <- Arima(processados, order = c(0,1,1), seasonal=list(order=c(0,1,1), period=12)); mod5
res <- residuals(mod.chosen) # change the model here!
Box.test(res, lag=12, type="Ljung-Box") # H0: non serial autocorrelation
ArchTest(mod.chosen$residuals) # H0: no ARCH effects
jarque.bera.test(res)

mod.chosen <- Arima(ultraprocessados, order = c(0,1,1), seasonal=list(order=c(0,1,1), period=12)); mod5
res <- residuals(mod.chosen) # change the model here!
Box.test(res, lag=12, type="Ljung-Box") # H0: non serial autocorrelation
ArchTest(mod.chosen$residuals) # H0: no ARCH effects
jarque.bera.test(res)





##### Plot ACFs ######
acf_to_df <- function(series, max.lag = 26) {
  acf_result <- acf(series, lag.max = max.lag, plot = FALSE)
  
  lag_vals <- if (is.ts(series)) {
    acf_result$lag * frequency(series)
  } else {
    acf_result$lag
  }
  
  data.frame(
    lag = as.numeric(lag_vals),
    acf = acf_result$acf,
    ci = qnorm((1 + 0.95)/2)/sqrt(acf_result$n.used)  # 95% CI
  )
}

plot_acf <- function(data, title_main = "", title_sub = "") {
  ggplot(data, aes(x = lag, y = acf)) +
    geom_hline(yintercept = 0, color = "gray60") +
    geom_hline(aes(yintercept = ci), linetype = "dashed", color = "gray40") +
    geom_hline(aes(yintercept = -ci), linetype = "dashed", color = "gray40") +
    geom_segment(aes(xend = lag, yend = 0), color = "black") +
    geom_point(color = "black", size=1) +
    scale_x_continuous(breaks = seq(0, max(data$lag), by = 12)) +
    labs(title = title_main, subtitle = title_sub, x = "Lags", y = "Autocorrelations") +
    custom_theme +
    theme(
      axis.title.x = element_text(size = 10),  
      axis.title.y = element_text(size = 10),  
     # axis.text.x = element_text(size = 12),  
     # axis.text.y = element_text(size = 12),   
      plot.title = element_text(size = 14, hjust = 0.5),  
      plot.subtitle = element_text(size = 10, hjust = 0.5)  
    ) 
}

# all plots
p1 <- plot_acf(acf_to_df(in_natura), "", "In Natura") + 
        theme(plot.margin = margin(5, 5, 5, 5))
p2 <- plot_acf(acf_to_df(diff(in_natura)), "", "In Natura - Differenced") +
        theme(plot.margin = margin(5, 5, 5, 5))
p3 <- plot_acf(acf_to_df(processados), "", "Processed") +
        theme(plot.margin = margin(5, 5, 5, 5))
p4 <- plot_acf(acf_to_df(diff(processados)), "", "Processed - Differenced") +
        theme(plot.margin = margin(5, 5, 5, 5))
p5 <- plot_acf(acf_to_df(ultraprocessados), "", "Ultraprocessed") +
        theme(plot.margin = margin(5, 5, 5, 5))
p6 <- plot_acf(acf_to_df(diff(ultraprocessados)), "", "Ultraprocessed - Differenced") +
        theme(plot.margin = margin(5, 5, 5, 5))

# Combine into a 3x2 grid
(p1 | p2) / (p3 | p4) / (p5 | p6) +
  plot_layout(heights = c(0.8, 0.8, 0.8), widths = c(2, 1)) +  # Adjust the heights to control vertical space
            theme(plot.margin = margin(20, 20, 20, 20))



file_path <- file.path(images_dir, "acfs2.png")
ggsave(filename = file_path,
       dpi = 300,           # High resolution (300 is standard for print)
       width = 5,           # In inches
       height = 7,          # Adjust as needed
       #units = "in",
       bg = "white")











#### ARIMA Charts ####

forecast_var_arima <- function(var_name) {
  # Extract the time series for the variable
  ts_data <- ts(df[[var_name]], start = c(2018, 1), frequency = 12)
  
  # Fit ARIMA model
  #mod <- auto.arima(ts_data)
  mod <- Arima(ts_data, order = c(0,1,1), seasonal=list(order=c(0,1,1), period=12))
  



  # Forecast
  fc_mod <- forecast(mod, h = 24)
  
  # Forecast dates
  start_date <- ymd("2018-01-01")
  dates_fc <- seq(from = start_date + months(length(ts_data)), by = "1 month", length.out = 24)
  
  # Forecast data
  fcast_df <- tibble(
    date = dates_fc,
    mean = as.numeric(fc_mod$mean),
    lower = as.numeric(fc_mod$lower[, 2]),  # 95% lower
    upper = as.numeric(fc_mod$upper[, 2]),  # 95% upper
    type = "forecast",
    var = var_name
  )
  
  # Observed data
  observed_df <- tibble(
    date = seq(from = start_date, by = "1 month", length.out = length(ts_data)),
    mean = as.numeric(ts_data),
    lower = NA,
    upper = NA,
    type = "observed",
    var = var_name
  )
  
  # Combine and pivot
  bind_rows(observed_df, fcast_df) %>%
    pivot_longer(c(mean, lower, upper), values_to = "values")
}

# Apply for each variable
columns <- c("in_natura_ingredientes_culinario", "processados", "ultraprocessados")
df_combined_arima <- map_dfr(columns, forecast_var_arima)

df_combined_arima
df_combined_arima


##### ggplot arima model ------


ggplot(df_combined_arima, aes(x = date, y = values)) +
  # Observed values
  geom_line(data = df_combined_arima %>%
              filter(name=="mean",
                     type=="observed",
              ),
            aes(color=interaction(var, type))) +
  
  # Forecast mean
  geom_line(data = df_combined_arima %>%
              filter(name=="mean",
                     type=="forecast",
              ),
            aes(color=interaction(var, type)),
            linetype="dotted") + 
  
  
  # Forecast interval --> need to convert to wide to plot ribbons
  geom_ribbon(data = df_combined_arima %>%
                filter(name %in% c("lower", "upper"),
                       type == "forecast") %>%
                #select(date, var, name, values) %>%
                pivot_wider(names_from = name, values_from = values),
              aes(x = date, 
                  ymin = lower, 
                  ymax = upper, 
                  fill = "Confidence Interval 95%"),
              alpha = 0.2, inherit.aes = FALSE) +
  
  facet_wrap(~var, 
             ncol=1, 
             scales="fixed",
             labeller = as_labeller(c(
               "in_natura_ingredientes_culinario" = "In Natura",
               "processados" = "Processed",
               "ultraprocessados" = "Ultraprocessed"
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
      "in_natura_ingredientes_culinario.observed" = "In Natura (Observed)",
      "in_natura_ingredientes_culinario.forecast" = "In Natura (Forecasted)",
      "processados.observed" = "Processed (Observed)",
      "processados.forecast" = "Processed (Forecasted)",
      "ultraprocessados.observed" = "Ultraprocessed (Observed)",
      "ultraprocessados.forecast" = "Ultraprocessed (Forecasted)"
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


# Build the full file path
file_path <- file.path(images_dir, "arima_forecast_food_grand_groups_price.png")


# Save the plot
ggsave(filename = file_path,
       dpi = 300,           # High resolution (300 is standard for print)
       width = 5.5,           # In inches
       height = 6,          # Adjust as needed
       units = "in",        
       bg = "white")  










