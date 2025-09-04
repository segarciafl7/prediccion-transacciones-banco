# Predicción de Transacciones Bancarias con ARFIMA

## 📌 Descripción del Proyecto  
Este proyecto tiene como objetivo **analizar y predecir la cantidad de transacciones semanales** de un banco a partir de una base de datos con más de **7 millones de registros**.  
Se utiliza un enfoque de **series de tiempo** que incluye:  

- Limpieza y preparación de datos (fechas, montos, semanas).  
- Agregación semanal del número de transacciones.  
- Detección y corrección de valores atípicos.  
- Transformación **Box-Cox** para estabilizar la varianza.  
- Modelado con **ARFIMA** (AutoRegressive Fractionally Integrated Moving Average).  
- Inclusión de componentes estacionales mediante **Fourier series**.  
- Evaluación con métricas de desempeño (MAPE, RMSE, AIC, BIC).  
- Pronóstico de transacciones futuras con intervalos de confianza.  

---

## 📂 Datos  
- **Archivo:** `transactions_data.csv`  
- **Tamaño:** ~7 millones de registros.  
- **Columnas principales:**  
  - `date`: fecha y hora de la transacción.  
  - `amount`: monto de la transacción en formato texto (`"$1,234.56"`).  
- **Transformaciones:**  
  - Conversión de fechas a tipo `datetime`.  
  - Conversión de montos a valores numéricos (`amount_num`).  
  - Agregación por semanas (`transacciones`).  


---

## 🛠️ Tecnologías utilizadas  
- **Lenguaje:** R  
- **Paquetes principales:**  
  - `dplyr`, `lubridate` → limpieza y manejo de fechas.  
  - `ggplot2` → visualización.  
  - `fracdiff` → estimación del parámetro de memoria fraccionaria (d).  
  - `forecast` → Fourier terms y Box-Cox.  
  - `tseries` → pruebas de estacionariedad.  

---

## 📈 Flujo del Análisis  
1. **Exploración de la serie temporal:**  
   - Descomposición STL.  
   - ACF y PACF para dependencias.  
   - Estimación preliminar de *d* con `fracdiff`.  

2. **Preprocesamiento y corrección:**  
   - Detección de semanas con transacciones atípicas (< 22,600).  
   - Corrección por promedio de vecinos.  

3. **Modelado ARFIMA + Fourier:**  
   - Estacionalidad capturada con Fourier (K=2).  
   - Ajuste de ARFIMA(2,d,1) sobre residuos.  
   - Transformación e inversión Box-Cox.  

4. **Evaluación del modelo:**  
   - **MAPE** y **RMSE** in-sample.  
   - Diagnóstico de residuos (ACF, PACF, Ljung-Box, Shapiro-Wilk).  
   - Cálculo de **AIC** y **BIC** totales.  

5. **Pronóstico:**  
   - Horizonte: 50 semanas.  
   - Gráficos comparativos (histórico vs. predicción).  
   - Intervalos de confianza (95%).  

---

## 📊 Resultados principales  
- El modelo **ARFIMA(2,d,1) con Fourier** logra capturar la dinámica de la serie.  
- Buen ajuste en comparación con la serie original (MAPE y RMSE bajos).  
- Intervalos de predicción razonables para la planificación bancaria.  

---

## 🚀 Próximos pasos  
- Comparar con otros modelos de series de tiempo (SARIMA, TBATS, Prophet).  
- Evaluar capacidad predictiva out-of-sample.  
- Implementar un dashboard interactivo en **Shiny** o **Plotly**.  

---

## 👨‍💻 Autor  
Proyecto desarrollado por **[Sebastián García]**, estudiante de Estadística (UdeA).  
