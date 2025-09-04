# Instalar y cargar paquetes necesarios
install.packages(c("dplyr", "lubridate", "ggplot2", "fracdiff", "readr", "forecast"))
library(dplyr)
library(lubridate)
library(ggplot2)
library(fracdiff)
library(readr)
library(forecast)

# Leer los datos
df <- read_csv("C:/Users/phain/Desktop/transactions_data.csv")

# Limpieza: convertir fecha y monto
df_limpio <- df %>%
  mutate(
    datetime = ymd_hms(date),
    amount_num = as.numeric(gsub("[$,]", "", amount))
  ) %>%
  filter(!is.na(datetime), !is.na(amount_num))

# Crear variable de semana (inicio lunes)
# Crear variable de semana (inicio lunes) y eliminar la primera y última semana
df_semanal <- df_limpio %>%
  mutate(semana = floor_date(datetime, unit = "week", week_start = 1)) %>%
  group_by(semana) %>%
  summarise(transacciones = n(), .groups = "drop") %>%
  arrange(semana) %>%
  slice(2:(n() - 1))  # Eliminar primera y última fila (semana)
# Crear serie de tiempo semanal
serie_ts <- ts(df_semanal$transacciones, frequency = 52)



autoplot(serie_ts) +
  labs(title = "Serie de tiempo: Transacciones semanales",
       x = "Tiempo (semanas)", y = "Número de transacciones")

# Descomposición STL (no asume estacionalidad estricta)
descomp_stl <- stl(serie_ts, s.window = "periodic")
autoplot(descomp_stl)

par(mfrow = c(1, 2))
acf(serie_ts, lag.max = 100, main = "ACF - Transacciones")
pacf(serie_ts, lag.max = 100, main = "PACF - Transacciones")
par(mfrow = c(1, 1))

modelo_fracdiff <- fracdiff(serie_ts)
modelo_fracdiff$d  # Estimación del parámetro d

library(tseries)
kpss.test(serie_ts)

adf.test(serie_ts)

spectrum(serie_ts, main = "Densidad espectral de potencia")

