# -----------------------------
# 1. Instalar y cargar paquetes
# -----------------------------
install.packages(c("dplyr", "lubridate", "ggplot2", "fracdiff", "readr", "forecast"))
library(dplyr)
library(lubridate)
library(ggplot2)
library(fracdiff)
library(readr)
library(forecast)

# -----------------------------
# 2. Leer y limpiar los datos
# -----------------------------
df <- read_csv("C:/Users/phain/Desktop/transactions_data.csv")

df_limpio <- df %>%
  mutate(
    datetime = ymd_hms(date),
    amount_num = as.numeric(gsub("[$,]", "", amount))
  ) %>%
  filter(!is.na(datetime), !is.na(amount_num))

# -----------------------------
# 3. Agregar variable de semana y resumir
# -----------------------------
df_semanal <- df_limpio %>%
  mutate(semana = floor_date(datetime, unit = "week", week_start = 1)) %>%
  group_by(semana) %>%
  summarise(transacciones = n(), .groups = "drop") %>%
  arrange(semana) %>%
  slice(2:(n() - 1))  # eliminar semanas incompletas

# -----------------------------
# 4. Corregir datos atípicos
# -----------------------------
indices_atipicos <- which(df_semanal$transacciones < 22600)

for (i in indices_atipicos) {
  if (i > 1 && i < nrow(df_semanal)) {
    anterior <- df_semanal$transacciones[i - 1]
    siguiente <- df_semanal$transacciones[i + 1]
    df_semanal$transacciones[i] <- mean(c(anterior, siguiente))
  } else {
    warning(paste("No se puede reemplazar el valor en la fila", i, "por estar al inicio o al final"))
  }
}

# -----------------------------
# 5. Crear serie de tiempo
# -----------------------------
serie_ts <- ts(df_semanal$transacciones, frequency = 52)

# -----------------------------
# 6. Corregir estacionalidad con Fourier (K = 2)
# -----------------------------
K <- 2
X_fourier <- fourier(serie_ts, K = K)

# -----------------------------
# 7. Verificar ceros y aplicar Box-Cox
# -----------------------------
if (any(serie_ts <= 0)) {
  serie_ts <- serie_ts + 1
}

lambda_bc <- BoxCox.lambda(serie_ts)
serie_ts_bc <- BoxCox(serie_ts, lambda = lambda_bc)

# -----------------------------
# 8. Ajustar modelo ARFIMA con regresores (Fourier)
# -----------------------------
modelo_arfima <- arfima(
  y = serie_ts_bc,
  xreg = X_fourier
)

# -----------------------------
# 9. Diagnóstico de residuos
# -----------------------------
residuos <- residuals(modelo_arfima)

# Prueba de Ljung-Box
Box.test(residuos, lag = 20, type = "Ljung-Box")

# -----------------------------
# 10. Gráfico: Serie original y transformada
# -----------------------------
autoplot(cbind(Original = serie_ts, BoxCox = serie_ts_bc), facets = TRUE) +
  ggtitle("Transformación de Box-Cox de la serie de transacciones")

#grafico 

# Obtener valores ajustados del modelo
ajuste_modelo <- fitted(modelo_arfima)

# Crear vector de fechas para el eje X
fechas <- df_semanal$semana

# Crear un data frame con los datos para graficar
df_plot <- data.frame(
  Fecha = fechas,
  Real = as.numeric(serie_ts_bc),
  Ajustado = as.numeric(ajuste_modelo)
)

# Graficar con ggplot
library(ggplot2)

ggplot(df_plot, aes(x = Fecha)) +
  geom_line(aes(y = Real), color = "gray40", size = 1.2, alpha = 0.8) +
  geom_line(aes(y = Ajustado), color = "blue", size = 1) +
  labs(
    title = "Serie transformada vs. ajuste ARFIMA + Fourier",
    y = "Transacciones (Box-Cox)",
    x = "Semana",
    caption = paste0("Lambda Box-Cox: ", round(lambda_bc, 3))
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))


#pronostico 

# --- Crear variables deterministas ---
n <- length(serie_ts_bc)
t <- 1:n
K <- 2

# --- Componentes deterministas: tendencia + estacionalidad (Fourier) ---
X_df <- as.data.frame(cbind(trend = t, fourier(serie_ts, K = K)))
colnames(X_df) <- c("trend", paste0("S", 1:(2 * K)))

# --- Ajustar modelo determinista ---
modelo_lm <- lm(serie_ts_bc ~ ., data = X_df)

# --- Obtener residuos ---
residuos <- residuals(modelo_lm)

# --- Ajustar ARFIMA(2,d,1) a residuos ---
modelo_arfima <- fracdiff(residuos, nar = 2, nma = 1)

# --- Horizonte de predicción ---
h <- 50
n <- length(serie_ts)  # longitud original
t_futuro <- (n + 1):(n + h)

# --- Regresores futuros (tendencia + Fourier) ---
X_futuro <- cbind(trend = t_futuro, fourier(serie_ts, K = K, h = h))
Xf_df <- as.data.frame(X_futuro)
colnames(Xf_df) <- colnames(X_df)  # asegura nombres correctos

# --- Predicción determinista ---
pred_determinista <- as.numeric(predict(modelo_lm, newdata = Xf_df))

# --- Predicción estocástica ---
pred_estocastico <- predict(modelo_arfima, n.ahead = h)
pred_estocastico_mean <- as.numeric(pred_estocastico$mean)
pred_estocastico_sd <- as.numeric(pred_estocastico$sd)

# --- Predicción total (en escala Box-Cox) ---
pred_total_bc <- pred_determinista + pred_estocastico_mean
pred_lower_bc <- pred_determinista + pred_estocastico_mean - 1.96 * pred_estocastico_sd
pred_upper_bc <- pred_determinista + pred_estocastico_mean + 1.96 * pred_estocastico_sd

# --- Función inversa de Box-Cox ---
InvBoxCox <- function(y, lambda) {
  if (lambda == 0) exp(y) else (lambda * y + 1)^(1 / lambda)
}

# --- Invertir transformación ---
pred_total <- InvBoxCox(pred_total_bc, lambda_bc)
pred_lower <- InvBoxCox(pred_lower_bc, lambda_bc)
pred_upper <- InvBoxCox(pred_upper_bc, lambda_bc)

# --- Fechas futuras ---
ultima_fecha <- max(df_semanal$semana)
fechas_futuras <- seq(ultima_fecha + weeks(1), by = "week", length.out = h)

# --- Data frame histórico ---
df_historico <- data.frame(
  fecha = as.Date(df_semanal$semana),
  valor = df_semanal$transacciones
)

# --- Data frame de predicción ---
df_pred <- data.frame(
  fecha = fechas_futuras,
  valor = pred_total
)
df_historico$fecha <- as.Date(df_historico$fecha)
df_pred$fecha <- as.Date(df_pred$fecha)
ggplot() +
  geom_line(data = df_historico, aes(x = fecha, y = valor), color = "blue") +
  geom_line(data = df_pred, aes(x = fecha, y = valor), color = "red", linetype = "dashed") +
  labs(
    title = "Pronóstico ARFIMA(2,d,1) con regresores",
    x = "Semana", y = "Transacciones",
    subtitle = "Azul: histórico | Rojo: pronóstico"
  ) +
  theme_minimal() +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

aic_modelo <- -2 * modelo_arfima$logl + 2 * modelo_arfima$npar
cat("AIC del modelo ARFIMA:", round(aic_modelo, 2), "\n")

#mape 
# Predicciones in-sample (solo parte determinista + estocástica en Box-Cox)
ajuste_total_bc <- fitted(modelo_lm) + fitted(modelo_arfima)
ajuste_total <- InvBoxCox(ajuste_total_bc, lambda_bc)

# Serie original
serie_real <- df_semanal$transacciones

# MAPE
mape <- mean(abs((serie_real - ajuste_total) / serie_real)) * 100
cat("MAPE in-sample:", round(mape, 2), "%\n")

rmse <- sqrt(mean((serie_real - ajuste_total)^2))
cat("RMSE in-sample:", round(rmse, 2), "\n")





residuos_arfima <- residuals(modelo_arfima)
# Histograma
hist(residuos_arfima, 
     breaks = 20, 
     col = "lightblue", 
     main = "Histograma de residuos del modelo completo",
     xlab = "Residuos")

# QQ plot
qqnorm(residuos_arfima, main = "QQ-Plot de residuos del modelo completo")
qqline(residuos_arfima, col = "red")

# ACF y PACF
acf(residuos_arfima, main = "ACF de residuos del modelo completo")
pacf(residuos_arfima, main = "PACF de residuos del modelo completo")

# Pruebas estadísticas
cat("Shapiro-Wilk:\n")
print(shapiro.test(residuos_arfima))

cat("Ljung-Box:\n")
print(Box.test(residuos_arfima, lag = 20, type = "Ljung-Box"))

#aic y bic
n_par_total <- length(coef(modelo_lm)) + modelo_arfima$npar
modelo_arfima$log.likelihood
length(coef(modelo_lm))

# -----------------------------
# Cálculo del AIC y BIC total
# -----------------------------
# Log-verosimilitud
log_veros_total <- -8640.274  # como dijiste

# Número de parámetros
n_par_lm <- 6
n_par_arfima <- 5
n_par_total <- n_par_lm + n_par_arfima

# Tamaño de la muestra
n <- length(df_semanal$transacciones)  # o pon el número directamente si sabes cuál es

# AIC y BIC
aic_total <- -2 * log_veros_total + 2 * n_par_total
bic_total <- -2 * log_veros_total + log(n) * n_par_total

# Mostrar resultados
cat("AIC:", round(aic_total, 2), "\n")
cat("BIC:", round(bic_total, 2), "\n")

modelo_arfima$log.likelihood
length(coef(modelo_lm))
modelo_arfima$npar
