# =========================================================================
# PROYECTO DE CERTIFICACIÓN: ANÁLISIS DE LA SERIE TEMPORAL NOTTEM
# =========================================================================

# Paquetes necesarios
if(!require(tseries)) install.packages("tseries", dependencies=TRUE)
library(tseries)

# 1. Carga y preparación de datos (Peso: 20%)
# El dataset 'nottem' ya viene preinstalado por defecto dentro de R
data("nottem")

print("--- Clase del Objeto ---")
print(class(nottem))

print("--- Resumen Estadístico de la Serie ---")
summary(nottem)

print("--- Estructura Temporal Inicial y Final ---")
cat("Inicio de la serie:", paste(start(nottem), collapse = "-"), "\n")
cat("Fin de la serie:", paste(end(nottem), collapse = "-"), "\n")
cat("Frecuencia de la serie (12 = Mensual):", frequency(nottem), "\n")

# Gráfica inicial que muestra la serie temporal
plot(nottem, main = "Temperaturas Mensuales en Nottingham (1920-1939)",
     xlab = "Año", ylab = "Temperatura (°F)", col = "blue", lwd = 2)
grid(nx = NULL, ny = NULL, lty = 2, col = "gray", lwd = 1)


# 2. Análisis exploratorio y visualización - Descomposición (Peso: 30%)
# Se aplica descomposición aditiva porque la amplitud de los ciclos térmicos es constante
descomposicion_aditiva <- decompose(nottem, type = "additive")

# Gráficos claros que destacan los componentes importantes
plot(descomposicion_aditiva, col = "darkgreen")


# 3. Análisis de estacionariedad y Transformación (Peso: 30%)
print("--- Diagnóstico de Estacionariedad: Serie Original ---")
# Gráficos ACF/PACF iniciales
par(mfrow = c(1, 2))
acf(nottem, main = "ACF - Serie Original", lag.max = 36)
pacf(nottem, main = "PACF - Serie Original", lag.max = 36)
par(mfrow = c(1, 1))

# Prueba de Dickey-Fuller Aumentada (ADF)
prueba_adf_original <- adf.test(nottem, alternative = "stationary")
print(prueba_adf_original)

# NOTA DE TRANSFORMACIÓN: Dado que 'nottem' mide temperaturas estables año tras año, 
# el test ADF suele indicar estacionariedad directa. Si se requiere remover el fortísimo 
# patrón estacional para estabilizar por completo la correlación, se aplica una diferencia de periodo 12:
nottem_diff <- diff(nottem, lag = 12)

# Gráfica de la serie transformada (Diferenciación Estacional)
plot(nottem_diff, main = "Serie Temporal con Diferenciación Estacional (Lag 12)", 
     col = "darkred", ylab = "Diferencia de Temperatura", xlab = "Año")
grid()

print("--- Diagnóstico de Estacionariedad: Serie Diferenciada ---")
# Verificación de autocorrelación post-transformación
par(mfrow = c(1, 2))
acf(nottem_diff, main = "ACF - Serie Diferenciada", lag.max = 36)
pacf(nottem_diff, main = "PACF - Serie Diferenciada", lag.max = 36)
par(mfrow = c(1, 1))

# Prueba de Dickey-Fuller en la serie transformada
prueba_adf_diff <- adf.test(nottem_diff, alternative = "stationary")
print(prueba_adf_diff)


# 4. Detección de valores atípicos (Peso: 20%)
# Gráfico de caja global
boxplot(nottem, main = "Boxplot Global de Temperaturas (nottem)", 
        ylab = "Temperatura (°F)", col = "lightblue", horizontal = TRUE)

# Detección precisa analizando el componente aleatorio (residuo limpio)
residuos <- descomposicion_aditiva$random
residuos_limpios <- na.omit(residuos)

# Boxplot del ruido
boxplot(residuos_limpios, main = "Boxplot del Componente Aleatorio (Residuos)", 
        col = "orange", horizontal = TRUE)

# Extraer numéricamente los outliers matemáticos del residuo
outliers_valores <- boxplot.stats(residuos_limpios)$out
print("--- Valores Atípicos Detectados en el Componente Aleatorio ---")
print(outliers_valores)


# 5. Interpretación Textual de los Resultados (Análisis de Negocio)
cat("\n=========================================================================\n")
cat("INTERPRETACIÓN TEXTUAL DE LOS COMPONENTES Y PATRONES OBSERVADOS:\n")
cat("=========================================================================\n")
cat("- ANÁLISIS DE TENDENCIA:\n")
cat("  El componente de tendencia se mantiene plano y constante a lo largo de los años.\n")
cat("  Esto demuestra la estabilidad del clima de Nottingham durante las dos décadas estudiadas.\n\n")

cat("- ANÁLISIS DE ESTACIONALIDAD:\n")
cat("  Se detecta una estacionalidad aditiva anual extremadamente cíclica y rígida.\n")
cat("  Las temperaturas máximas ocurren a mitad de año (verano) y las mínimas en enero.\n\n")

cat("- ANÁLISIS DE ESTACIONARIEDAD:\n")
cat("  Aunque la serie es estacionaria en media por la ausencia de tendencia, los gráficos\n")
cat("  ACF muestran una estructura altamente repetitiva debido a la estacionalidad.\n")
cat("  La aplicación de una diferencia estacional (lag=12) elimina estos ciclos correlacionados.\n\n")

cat("- ANÁLISIS DE VALORES ATÍPICOS:\n")
cat("  Tanto el gráfico global como el análisis del residuo confirman que no existen outliers\n")
cat("  severos. El clima sigue estrictamente el ciclo natural sin anomalías extremas.\n")
cat("=========================================================================\n")