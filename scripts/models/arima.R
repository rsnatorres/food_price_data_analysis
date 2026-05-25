setwd("D:/OneDrive/academia/artigos/2025_food_price_time_series")
# Header ------------------------
source("_packages.R")

source("scripts/utils/custom_theme.R")

readRenviron(".Renviron")

library(patchwork)


working_dir <- Sys.getenv("WORKING_DIR")
data_dir    <- Sys.getenv("DATA_DIR")
images_dir  <- Sys.getenv("IMAGES_DIR")

working_dir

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
adf.test(in_natura) # the value on article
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





#### Plot ACFS and PACFs (for article)
###### 
acf_pacf_to_df <- function(series, type = "acf", max.lag = 26) {
  res <- if (type == "acf") {
    acf(series, lag.max = max.lag, plot = FALSE)
  } else {
    pacf(series, lag.max = max.lag, plot = FALSE)
  }
  
  lag_vals <- if (is.ts(series)) {
    res$lag * frequency(series)
  } else {
    res$lag
  }
  
  data.frame(
    lag = as.numeric(lag_vals),
    value = as.numeric(res$acf),
    ci = qnorm((1 + 0.95)/2)/sqrt(res$n.used),
    type = toupper(type)   #  KEY ADDITION
  )
}

plot_corr <- function(data, title_main = "", title_sub = "") {
  ggplot(data, aes(x = lag, y = value)) +
    geom_hline(yintercept = 0, color = "gray60") +
    geom_hline(aes(yintercept = ci), linetype = "dashed", color = "gray40") +
    geom_hline(aes(yintercept = -ci), linetype = "dashed", color = "gray40") +
    geom_segment(aes(xend = lag, yend = 0), color = "black") +
    geom_point(color = "black", size = 1) +
    scale_x_continuous(breaks = seq(0, max(data$lag), by = 12)) +
    labs(
      title = title_main,
      subtitle = title_sub,
      x = "Lags",
      y = ifelse(unique(data$type) == "ACF",
                 "Autocorrelation",
                 "Partial Autocorrelation")  # says ACF or PACF
    ) +
    custom_theme +
    theme(
      axis.title.x = element_text(size = 8),  
      axis.title.y = element_text(
        size = 8,
        margin = margin(r = 2)  # reduce distance (default is larger)
      ),  
      plot.title = element_text(size = 14, hjust = 0.5),  
      plot.subtitle = element_text(size = 10, hjust = 0.5)  
    )
}


plot_acf_pacf_pair <- function(series, name) {
  d_series <- diff(series)
  
  p_acf  <- plot_corr(
    acf_pacf_to_df(d_series, "acf"),
    "",
    paste(name, "- ACF")
  ) + theme(plot.margin = margin(5, 5, 5, 5))
  
  p_pacf <- plot_corr(
    acf_pacf_to_df(d_series, "pacf"),
    "",
    paste(name, "- PACF")
  ) + theme(plot.margin = margin(5, 5, 5, 5))
  
  (p_acf | plot_spacer() | p_pacf) +
    plot_layout(widths = c(1, 0.05, 1))   # shrink the 0.02 further if still too wide
}



plot_acf_pacf_pair(in_natura, "UMPF + CI (Differenced)") /
  plot_acf_pacf_pair(processados, "PF (Differenced)") /
  plot_acf_pacf_pair(ultraprocessados, "UPFP (Differenced)")



file_path <- file.path(images_dir, "acfs_and_pacfs_styled.png")
ggsave(filename = file_path,
       dpi = 300,           # High resolution (300 is standard for print)
       width = 5,           # In inches
       height = 7,          # Adjust as needed
       #units = "in",
       bg = "white")











#### Tables of models statistics ####
library(forecast)
library(dplyr)
library(tidyr)
#install.packages("writexl")
library(writexl)

# ── helpers ────────────────────────────────────────────────────────────────────

extract_coefs <- function(mod, model_num, model_spec, series_label) {
  cf  <- coef(mod)
  se  <- sqrt(diag(mod$var.coef))
  all_names <- c("ar1", "ma1", "sar1", "sma1")
  row <- setNames(rep(NA_character_, length(all_names)), all_names)
  for (nm in names(cf)) {
    if (nm %in% all_names) row[nm] <- sprintf("%.4f (%.4f)", cf[nm], se[nm])
  }
  data.frame(
    Series        = series_label,
    Model         = model_num,
    Specification = model_spec,
    AR1    = row["ar1"],
    MA1    = row["ma1"],
    SAR1   = row["sar1"],
    SMA1   = row["sma1"],
    Sigma2 = sprintf("%.5f", mod$sigma2),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

extract_ic <- function(mod, model_num, model_spec, series_label) {
  data.frame(
    Series        = series_label,
    Model         = model_num,
    Specification = model_spec,
    AIC  = round(mod$aic,  2),
    AICc = round(mod$aicc, 2),
    BIC  = round(mod$bic,  2),
    stringsAsFactors = FALSE
  )
}

extract_errors <- function(mod, model_num, model_spec, series_label) {
  acc <- accuracy(mod)
  data.frame(
    Series        = series_label,
    Model         = model_num,
    Specification = model_spec,
    RMSE = round(acc[,"RMSE"], 4),
    MAE  = round(acc[,"MAE"],  4),
    MAPE = round(acc[,"MAPE"], 4),
    MASE = round(acc[,"MASE"], 4),
    stringsAsFactors = FALSE
  )
}

# ── model specs (reuse across all three series) ────────────────────────────────

fit_models <- function(series) {
  list(
    list(num="Model 1", spec="ARIMA(1,1,0)",             mod=Arima(series, order=c(1,1,0))),
    list(num="Model 2", spec="ARIMA(0,1,1)",             mod=Arima(series, order=c(0,1,1))),
    list(num="Model 3", spec="ARIMA(1,1,1)",             mod=Arima(series, order=c(1,1,1))),
    list(num="Model 4", spec="SARIMA(0,1,1)(1,1,0)[12]", mod=Arima(series, order=c(0,1,1), seasonal=list(order=c(1,1,0), period=12))),
    list(num="Model 5", spec="SARIMA(0,1,1)(0,1,1)[12]", mod=Arima(series, order=c(0,1,1), seasonal=list(order=c(0,1,1), period=12))),
    list(num="Model 6", spec="SARIMA(0,1,1)(1,1,1)[12]", mod=Arima(series, order=c(0,1,1), seasonal=list(order=c(1,1,1), period=12))),
    list(num="Model 7", spec="SARIMA(0,1,1)(0,1,0)[12]", mod=Arima(series, order=c(0,1,1), seasonal=list(order=c(0,1,0), period=12)))
  )
}

# ── fit all ────────────────────────────────────────────────────────────────────

series_list <- list(
  "In Natura"        = in_natura,
  "Processed"        = processados,
  "Ultra-processed"  = ultraprocessados
)

coef_rows   <- list()
ic_rows     <- list()
error_rows  <- list()

for (series_label in names(series_list)) {
  for (entry in fit_models(series_list[[series_label]])) {
    mod <- entry$mod
    coef_rows[[length(coef_rows)+1]]   <- extract_coefs(mod,  entry$num, entry$spec, series_label)
    ic_rows[[length(ic_rows)+1]]       <- extract_ic(mod,     entry$num, entry$spec, series_label)
    error_rows[[length(error_rows)+1]] <- extract_errors(mod, entry$num, entry$spec, series_label)
  }
}

tab_coefs  <- bind_rows(coef_rows)
tab_ic     <- bind_rows(ic_rows)
tab_errors <- bind_rows(error_rows)

# ── export ─────────────────────────────────────────────────────────────────────

write_xlsx(
  list(
    "Coefficients"     = tab_coefs,
    "Info Criteria"    = tab_ic,
    "Forecast Errors"  = tab_errors
  ),
  path = "arima_tables.xlsx"
)



















#### ARIMA Forecast Charts ####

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
      "ultraprocessados.observed" = "Ultra-processed foods products \n (Observed)",
      "ultraprocessados.forecast" = "Ultra-processed foods products \n (Forecasted)"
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




















# ggplot (arima model - version for newspaper)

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
  # geom_ribbon(data = df_combined_arima %>%
  #               filter(name %in% c("lower", "upper"),
  #                      type == "forecast") %>%
  #               #select(date, var, name, values) %>%
  #               pivot_wider(names_from = name, values_from = values),
  #             aes(x = date, 
  #                 ymin = lower, 
  #                 ymax = upper, 
  #                 fill = "Confidence Interval 95%"),
  #             alpha = 0.2, inherit.aes = FALSE) +
  
  # facet_wrap(~var, 
  #            ncol=1, 
  #            scales="fixed",
  #            labeller = as_labeller(c(
  #              "in_natura_ingredientes_culinario" = "Unprocessed or minimally processed foods and culinary ingredients",
  #              "processados" = "Processed foods",
  #              "ultraprocessados" = "Ultra-processed foods products"
  #            ))) +
  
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
      "in_natura_ingredientes_culinario.observed" = "Alimentos não processados ou minimamente \n processados e ingredientes culinários (Observado)",
      "in_natura_ingredientes_culinario.forecast" = "Alimentos não processados ou minimamente \n processados e ingredientes culinários (Previsto)",
      "processados.observed" = "Alimentos processados (Observado)",
      "processados.forecast" = "Alimentos processados (Previsto)",
      "ultraprocessados.observed" = "Alimentos ultraprocessados \n (Observado)",
      "ultraprocessados.forecast" = "Alimentos ultraprocessados \n (Previsto)"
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
    limits = c(14, NA), 
    breaks = seq(14, 26, by = 2),       # major ticks
    minor_breaks = seq(14, 26, by = 1)  # minor ticks
  ) +
  
  # Labels
  labs(
    x = "Ano",
    y = "Preço do Alimento (R$/Kg)",
    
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
file_path <- file.path(images_dir, "arima_forecast_food_grand_groups_price_newspaper_portuguese_ymin14.png")


# Save the plot
ggsave(filename = file_path,
       dpi = 300,           # High resolution (300 is standard for print)
       width = 7,           # In inches
       height = 6,          # Adjust as needed
       units = "in",        
       bg = "white")  













# Newspaper with ribbons
ggplot(df_combined_arima, aes(x = date, y = values)) +
  # Observed values
  geom_line(data = df_combined_arima %>%
              filter(name == "mean", type == "observed"),
            aes(color = interaction(var, type))) +
  
  # Forecast mean (dotted)
  geom_line(data = df_combined_arima %>%
              filter(name == "mean", type == "forecast"),
            aes(color = interaction(var, type)),
            linetype = "dotted") +

  # Forecast confidence interval (ribbons per variable)
  geom_ribbon(
  data = df_combined_arima %>%
    filter(name %in% c("lower", "upper"), type == "forecast") %>%
    pivot_wider(names_from = name, values_from = values),
  aes(x = date, ymin = lower, ymax = upper, fill = var),
  alpha = 0.15,
  inherit.aes = FALSE
) +


  # Custom colors
  scale_color_manual(
    values = c(
      "in_natura_ingredientes_culinario.observed" = "#1b9e77",
      "in_natura_ingredientes_culinario.forecast" = "#1b9e77",
      "processados.observed" = "#e67e22",
      "processados.forecast" = "#e67e22",
      "ultraprocessados.observed" = "#c0392b",
      "ultraprocessados.forecast" = "#c0392b"
    ),
    labels = c(
      "in_natura_ingredientes_culinario.observed" = "Unprocessed/minimally processed (Observed)",
      "in_natura_ingredientes_culinario.forecast" = "Unprocessed/minimally processed (Forecast)",
      "processados.observed" = "Processed (Observed)",
      "processados.forecast" = "Processed (Forecast)",
      "ultraprocessados.observed" = "Ultra-processed (Observed)",
      "ultraprocessados.forecast" = "Ultra-processed (Forecast)"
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
  
  # Fill colors for CI ribbons
  scale_fill_manual(
    values = c(
      "in_natura_ingredientes_culinario" = "#1b9e77",
      "processados" = "#e67e22",
      "ultraprocessados" = "#c0392b"
    ),
    labels = c(
      "in_natura_ingredientes_culinario" = "95% CI (Unprocessed/minimally processed)",
      "processados" = "95% CI (Processed)",
      "ultraprocessados" = "95% CI (Ultra-processed)"
    )
  ) +

  # Axes
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    limits = c(ymd("2018-01-01"), ymd("2027-01-31")),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = seq(14, 26, by = 2),
    minor_breaks = seq(14, 26, by = 1)
  ) +

  labs(
    x = "Year",
    y = "Food Price (R$/Kg)"
  ) +

  custom_theme +
  guides(
    color = guide_legend(order = 1, ncol = 2, byrow = TRUE, title = NULL),
    fill = guide_legend(order = 2, title = NULL, override.aes = list(alpha = 0.2))
  ) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.box.just = "center"
  )




  # Build the full file path
file_path <- file.path(images_dir, "arima_forecast_food_grand_groups_price_newspaper_with_ribbons.png")


# Save the plot
ggsave(filename = file_path,
       dpi = 300,           # High resolution (300 is standard for print)
       width = 5.5,           # In inches
       height = 6,          # Adjust as needed
       units = "in",        
       bg = "white")  


