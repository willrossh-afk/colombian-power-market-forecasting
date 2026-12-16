
# Análisis exploratorio del sistema eléctrico colombiano

## Configuración inicial

# Instalación y carga de librerías

install.packages(c("tseries", "zoo"))

library(tseries)
library(zoo)
library(astsa)
library(TSA)


#Funciones auxiliares

#Helpers para reproducir `scipy.stats.skew` (bias=True) y kurtosis (Fisher=True, bias=True):


skew_scipy <- function(x) {
  x  <- x[!is.na(x)]
  m  <- mean(x)
  m2 <- mean((x - m)^2)
  m3 <- mean((x - m)^3)
  m3 / m2^(3 / 2)
}
kurt_scipy <- function(x) {         
  x  <- x[!is.na(x)]
  m  <- mean(x)
  m2 <- mean((x - m)^2)
  m4 <- mean((x - m)^4)
  m4 / m2^2 - 3
}


---

### Descripción de las variables

#La serie principal es la demanda diaria del sistema interconectado (`demanda_gwh`). El resto —precio de bolsa, temperatura 
#en Bogotá, nivel de embalses y generación solar— se miran como posibles variables explicativas.

---

## Carga y preparación de datos


datos <- read.csv("energia_colombia_2018_2024.csv", stringsAsFactors = FALSE)
datos$fecha <- as.Date(datos$fecha)
datos <- datos[order(datos$fecha), ]
rownames(datos) <- NULL
head(datos)


#Verificación del rango temporal y continuidad de la serie


# Rango temporal y continuidad de la serie
cat("Periodo:", format(min(datos$fecha)), "a", format(max(datos$fecha)), "\n")
cat("Observaciones:", nrow(datos), "\n")

calendario <- seq(min(datos$fecha), max(datos$fecha), by = "day")
cat("Días faltantes en el calendario:", length(setdiff(calendario, datos$fecha)), "\n")
cat("Fechas duplicadas:", sum(duplicated(datos$fecha)), "\n")

cat("\nValores faltantes por columna:\n")
print(colSums(is.na(datos)))


#**Interpretación:** No hay días de calendario ausentes ni fechas repetidas: la serie es diaria y continua y no hace falta 
#reindexar. Sí aparecen algunos NaN: nueve en temperatura y diez en generación solar, ~0,4 % en cada caso. Revisamos dónde 
#están esos faltantes, porque no es lo mismo un hueco aislado que un bloque largo.

### Identificación de fechas con valores faltantes e 


for (col in c("temp_media_bog_c", "generacion_solar_gwh")) {
  fechas_na <- datos$fecha[is.na(datos[[col]])]
  cat(col, "->", paste(format(fechas_na), collapse = ", "), "\n")
}


#**Interpretación:** Son días sueltos, nunca tramos consecutivos. Una interpolación temporal lineal es suficiente y no 
#distorsiona la dinámica; rellenar con la media o arrastrar el último valor sería peor porque ignora la tendencia local.

#Imputación de valores faltantes mediante interpolación

#{r imputacion}
series <- c("demanda_gwh", "precio_bolsa_cop_kwh", "temp_media_bog_c",
            "nivel_embalses_pct", "generacion_solar_gwh")

for (col in series) {
  datos[[col]] <- na.approx(datos[[col]], x = datos$fecha, na.rm = FALSE)
}
stopifnot(sum(sapply(datos[series], function(c) sum(is.na(c)))) == 0)


---

## 1.1 Visualización de las series

#Graficamos cada variable en el tiempo para reconocer a ojo la tendencia, la estacionalidad, los cambios estructurales y los posibles valores atípicos.

#{r visualizacion-series, fig.height=12, fig.width=10}
titulos <- c(
  demanda_gwh          = "Demanda total diaria (GWh)",
  precio_bolsa_cop_kwh = "Precio de bolsa (COP/kWh)",
  temp_media_bog_c     = "Temperatura media en Bogotá (°C)",
  nivel_embalses_pct   = "Nivel agregado de embalses (%)",
  generacion_solar_gwh = "Generación solar diaria (GWh)"
)

op <- par(mfrow = c(5, 1), mar = c(3, 4, 2, 1))
for (col in series) {
  plot(datos$fecha, datos[[col]], type = "l", lwd = 0.6, col = "#1f3b5c",
       main = titulos[[col]], xlab = "", ylab = "")
  grid(col = "gray", lty = 1)
}
mtext("Fecha", side = 1, line = 2)
par(op)


#**Observaciones de las series temporales:**

#- La demanda crece de forma sostenida, con un bache claro en 2020 (pandemia); la banda gruesa revela una oscilación de alta frecuencia (patrón semanal).
#- El precio de bolsa es estable hasta 2022 y se dispara entre finales de 2023 y comienzos de 2024 (El Niño): los días más extremos de la muestra, no errores.
#- Temperatura y nivel de embalses oscilan sin tendencia evidente; los embalses muestran ciclos largos (años secos y húmedos) más que un patrón anual regular.
#- La generación solar es la más rara: sube casi monótona en 2018–2019, cae de golpe a comienzos de 2020 y vuelve a crecer despacio (cambio estructural).

#Para distinguir mejor la estacionalidad conviene mirar un tramo corto.

#Zoom sobre la demanda diaria

#{r zoom-demanda}
mask    <- datos$fecha >= as.Date("2022-03-01") & datos$fecha <= as.Date("2022-04-30")
ventana <- datos[mask, c("fecha", "demanda_gwh")]
plot(ventana$fecha, ventana$demanda_gwh, type = "o", pch = 16, cex = 0.6,
     col = "#1f3b5c", main = "Demanda diaria — marzo y abril de 2022",
     ylab = "GWh", xlab = "")


#**Interpretación del patrón semanal:** En el zoom se ve el ciclo de siete días: la demanda cae sábados y domingos y se recupera el lunes. Es el patrón semanal típico del consumo eléctrico.

---

## 1.2 Estadísticos descriptivos

  #Calculamos los cuatro momentos para cada serie y agregamos el coeficiente de variación, que ayuda a comparar la dispersión relativa entre variables de magnitudes muy distintas.

  #{r estadisticos-descriptivos}
resumen <- data.frame(
  media        = sapply(datos[series], mean),
  desv_std     = sapply(datos[series], sd),
  cv_pct       = sapply(datos[series], function(s) sd(s) / mean(s) * 100),
  min          = sapply(datos[series], min),
  max          = sapply(datos[series], max),
  skewness     = sapply(datos[series], skew_scipy),
  curtosis_exc = sapply(datos[series], kurt_scipy)
)
resumen <- round(resumen, 2)
print(resumen)


#**Interpretación de la tabla:**

#La tabla cuenta una historia coherente con el sistema:

#- La demanda es la serie más estable (CV ~6,6 %), asimetría negativa leve.
#- El precio tiene mucha más dispersión (CV ~21 %) y asimetría positiva.
#- El nivel de embalses tiene curtosis negativa marcada (regímenes seco/húmedo).
#- La generación solar es la más volátil (CV ~68 %) y muy asimétrica a la derecha.
#
#---

## 1.3 Transformaciones

#El precio de bolsa es la serie financiera del conjunto: se trabaja en log-retornos. La transformación estabiliza la varianza y es el insumo natural para analizar riesgo y volatilidad.

#{r transformacion-precio, fig.height=6}
precio      <- datos$precio_bolsa_cop_kwh
ret_log     <- diff(log(precio))      # equivale a np.log(precio).diff().dropna()
fechas_ret  <- datos$fecha[-1]

op <- par(mfrow = c(2, 1), mar = c(3, 4, 2, 1))
plot(datos$fecha, precio, type = "l", lwd = 0.6, col = "#1f3b5c",
     main = "Precio de bolsa en niveles (COP/kWh)", xlab = "", ylab = "")
plot(fechas_ret, ret_log, type = "l", lwd = 0.5, col = "#8c2d2d",
     main = "Log-retornos diarios del precio", xlab = "", ylab = "")
par(op)


#Comparación de niveles vs log-retornos

#{r comparacion-niveles-logretornos}
comparacion <- data.frame(
  niveles      = c(mean(precio),  sd(precio),  skew_scipy(precio),  kurt_scipy(precio)),
  log_retornos = c(mean(ret_log), sd(ret_log), skew_scipy(ret_log), kurt_scipy(ret_log)),
  row.names    = c("media", "desv_std", "skewness", "curtosis_exc")
)
comparacion <- round(comparacion, 4)
print(comparacion)

jb <- jarque.bera.test(ret_log)
cat(sprintf("\nJarque-Bera sobre los log-retornos: estadístico=%.0f, p=%.2e\n",
            jb$statistic, jb$p.value))


#Diferenciación de generación solar

#La generación solar presenta un cambio estructural marcado y alta volatilidad (CV ~68 %). Al no tratarse de una serie financiera, aplicamos una 
#diferenciación simple (sin logaritmo) para estabilizar la serie y hacerla más apta para modelar.

#{r diferenciacion-solar, fig.height=6}
solar       <- datos$generacion_solar_gwh
solar_diff  <- diff(solar)            # primera diferencia
fechas_solar <- datos$fecha[-1]

op <- par(mfrow = c(2, 1), mar = c(3, 4, 2, 1))
plot(datos$fecha, solar, type = "l", lwd = 0.6, col = "#1f3b5c",
     main = "Generación solar en niveles (GWh)", xlab = "", ylab = "")
plot(fechas_solar, solar_diff, type = "l", lwd = 0.5, col = "#2d8c5c",
     main = "Generación solar diferenciada (d=1)", xlab = "", ylab = "")
par(op)


#Comparación de niveles vs diferenciada (generación solar)

#{r comparacion-solar}
comparacion_solar <- data.frame(
  niveles      = c(mean(solar),      sd(solar),      skew_scipy(solar),      kurt_scipy(solar)),
  diferenciada = c(mean(solar_diff), sd(solar_diff), skew_scipy(solar_diff), kurt_scipy(solar_diff)),
  row.names    = c("media", "desv_std", "skewness", "curtosis_exc")
)
comparacion_solar <- round(comparacion_solar, 4)
print(comparacion_solar)


#**Interpretación:** La diferenciación centra la serie alrededor de cero (media ≈ 0) y reduce la asimetría, eliminando la tendencia y dejando las variaciones diarias puras.

#---

## 1.4 Diagnóstico de estacionariedad

#Aplicamos ADF y KPSS de forma conjunta: en ADF la nula es raíz unitaria (no estacionaria) y en KPSS la nula es estacionariedad.

#Función de diagnóstico

#{r funcion-diagnostico}
diagnostico <- function(serie, nombre) {
  s      <- serie[!is.na(serie)]
  adf_p  <- suppressWarnings(adf.test(s)$p.value)
  kpss_p <- suppressWarnings(kpss.test(s, null = "Level")$p.value)
  if (adf_p < 0.05 && kpss_p > 0.05) {
    veredicto <- "estacionaria"
  } else if (adf_p >= 0.05 && kpss_p <= 0.05) {
    veredicto <- "no estacionaria"
  } else {
    veredicto <- "ambigua / con tendencia"
  }
  data.frame(
    serie     = nombre,
    ADF_p     = round(adf_p, 5),
    KPSS_p    = round(kpss_p, 5),
    veredicto = veredicto,
    stringsAsFactors = FALSE
  )
}


### Bloque 1: Series en niveles + log-retornos

#{r diagnostico-bloque1}
series_niveles <- c(
  "demanda_gwh",
  "precio_bolsa_cop_kwh",
  "nivel_embalses_pct",
  "temp_media_bog_c",
    "generacion_solar_gwh"
)

filas_niveles <- do.call(rbind, lapply(series_niveles, function(col) diagnostico(datos[[col]], col)))

# Log-retornos del precio (ya calculados en Paso 3)
filas_niveles <- rbind(filas_niveles, diagnostico(ret_log, "log_retornos_precio"))

df_niveles <- filas_niveles
cat("\n\n")
cat("BLOQUE 1 — Series en niveles + log-retornos\n")
cat(strrep("=", 55), "\n")
cat("\n")
print(df_niveles, row.names = FALSE)


### Bloque 2: Series I(1) diferenciadas (d=1)

#{r diagnostico-bloque2}
series_no_estacionarias <- c(
  demanda_gwh          = "d(demanda_gwh)",
  precio_bolsa_cop_kwh = "d(precio_bolsa_cop_kwh)",
  nivel_embalses_pct   = "d(nivel_embalses_pct)",
  generacion_solar_gwh = "d(generacion_solar_gwh)"
)

filas_diff <- do.call(rbind, Map(
  function(col, nombre_diff) diagnostico(diff(datos[[col]]), nombre_diff),
  names(series_no_estacionarias), series_no_estacionarias
))

df_diff <- filas_diff
cat("\n\n")
cat("BLOQUE 2 — Series I(1) diferenciadas (d=1)\n")
cat(strrep("=", 55), "\n")
cat("\n")
print(df_diff, row.names = FALSE)


### Bloque 3: Resumen ejecutivo — orden de integración

#{r diagnostico-bloque3}
resumen_lst <- list()

# Nivel: estacionarias directamente
for (col in c("nivel_embalses_pct", "temp_media_bog_c")) {
  fila <- diagnostico(datos[[col]], col)
  fila$orden_integracion <- "I(0)"
  fila$serie_a_modelar   <- col
  resumen_lst[[length(resumen_lst) + 1]] <- fila
}

# Log-retornos del precio
fila_ret <- diagnostico(ret_log, "log_retornos_precio")
fila_ret$orden_integracion <- "I(0)*"
fila_ret$serie_a_modelar   <- "log_retornos_precio"
resumen_lst[[length(resumen_lst) + 1]] <- fila_ret

# Si log_retornos_precio es estacionaria, agregar a datos
if (fila_ret$veredicto == "estacionaria") {
  datos$log_retornos_precio <- c(NA, ret_log)  # NA al inicio para mantener longitud
}

# Diferenciadas
for (i in seq_along(series_no_estacionarias)) {
  col         <- names(series_no_estacionarias)[i]
  nombre_diff <- series_no_estacionarias[[i]]
  serie_diff  <- diff(datos[[col]])
  fila <- diagnostico(serie_diff, nombre_diff)
  fila$serie_a_modelar <- nombre_diff
  resumen_lst[[length(resumen_lst) + 1]] <- fila
  
  # Si la serie diferenciada es estacionaria, agregar a datos
  if (fila$veredicto == "estacionaria") {
    col_name <- gsub("[\\(\\)]", "", nombre_diff)  # Eliminar paréntesis: d(x) -> dx
    datos[[col_name]] <- c(NA, serie_diff)
  }
}

df_resumen <- do.call(rbind, lapply(resumen_lst, function(d)
  d[, c("serie", "ADF_p", "KPSS_p", "veredicto")]))
cat("\n\n")
cat(strrep("=", 55), "\n")
cat("BLOQUE 3 — Resumen ejecutivo: orden de integración\n")
cat(strrep("=", 55), "\n")
print(df_resumen, row.names = FALSE)



---

## 1.5 Correlogramas

#La ACF y la PACF de la demanda nos dicen qué estructura de dependencia tiene la serie y orientan la elección de órdenes. Las miramos en niveles y en primera diferencia.

  #ACF y PACF de la demanda

  #{r correlogramas-demanda, fig.height=8}
op <- par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
acf(datos$demanda_gwh,                   lag.max = 35, main = "ACF - demanda en niveles")
pacf(datos$demanda_gwh,                  lag.max = 35, main = "PACF - demanda en niveles")
acf(diff(datos$demanda_gwh),             lag.max = 35, main = "ACF - demanda diferenciada")
pacf(diff(datos$demanda_gwh),            lag.max = 35, main = "PACF - demanda diferenciada")
par(op)



#Función para graficar CCF (correlación cruzada)

#{r funcion-ccf}
grafico_ccf <- function(x, y, max_lag = 20, titulo = "") {
  x <- diff(x); x <- x[!is.na(x)]
  y <- diff(y); y <- y[!is.na(y)]
  n <- min(length(x), length(y))
  x <- tail(x, n); y <- tail(y, n)
  lags    <- (-max_lag):max_lag
  valores <- numeric(length(lags))
  for (i in seq_along(lags)) {
    l <- lags[i]
    if (l == 0) {
      valores[i] <- cor(x, y)
    } else if (l > 0) {
      valores[i] <- cor(x[(l + 1):n], y[1:(n - l)])
    } else {
      k <- -l
      valores[i] <- cor(x[1:(n - k)], y[(k + 1):n])
    }
  }
  banda <- 1.96 / sqrt(n)
  plot(lags, valores, type = "h", lwd = 1.5, col = "#1f3b5c",
       main = titulo, xlab = "Rezago", ylab = "")
  points(lags, valores, pch = 16, cex = 0.6, col = "#1f3b5c")
  abline(h = c(banda, -banda), col = "gray", lty = 2, lwd = 0.8)
  abline(h = 0, col = "black", lwd = 0.5)
}


#CCF: Temperatura vs Demanda

#{r ccf-temp-demanda}
grafico_ccf(datos$temp_media_bog_c, diff(datos$ddemanda_gwh),
            titulo = "CCF — temperatura vs demanda (series diferenciadas)")



#CCF: Nivel de embalses vs Demanda

#{r ccf-embalses-demanda}
grafico_ccf(datos$dnivel_embalses_pct, datos$ddemanda_gwh,
            titulo = "CCF — nivel de embalses vs demanda gwh (series diferenciadas)")


#CCF: Demanda vs Log-retornos del precio

#{r ccf-demanda-logret}
grafico_ccf(ret_log, diff(datos$ddemanda_gwh),
            titulo = "CCF — log-retornos precio vs demanda gwh (series diferenciadas) ")


#CCF: Nivel de embalses vs Log-retornos del precio

#{r ccf-embalses-logret}
grafico_ccf(datos$nivel_embalses_pct, ret_log,
            titulo = "CCF — nivel de embalses vs log-retornos precio")


#CCF: Temperatura vs Log-retornos del precio

#{r ccf-temp-logret}
grafico_ccf(datos$temp_media_bog_c, ret_log,
            titulo = "CCF — temperatura vs log-retornos precio")


#CCF: Precio de bolsa vs Log-retornos del precio

#{r ccf-precio-logret}
grafico_ccf(diff(datos$precio_bolsa_cop_kwh), ret_log,
            titulo = "CCF — precio_bolsa_cop_kwh (series diferenciadas) vs log-retornos precio")


# Modelado
#-- Sample
#{r modelado-arima_pt1}

h <- 30
n <- nrow(datos)

demanda_train <- ts(datos$demanda_gwh[1:(n - h)]) ## Validar con el equipo si es 7 o 365.25/12

demanda_test  <- ts(datos$demanda_gwh[(n - h + 1):n])

ddemanda_gwh <- ts(diff(datos$demanda_gwh))



## ARIMA 


library(tseries)

adf.test(demanda_train)
kpss.test(demanda_train, null = "Level")

ddemanda_train <- diff(demanda_train)

adf.test(ddemanda_train)
kpss.test(ddemanda_train, null = "Level")

#Dado los test podemos modelar con ddenmanda_train, ya que es estacionaria.

#{r modelado-arima_pt3}
acf2(ddemanda_train, max.lag = 35, main = "ACF y PACF de la demanda diferenciada")


#{r modelado-arima_pt4}
eacf(ddemanda_train, ar.max = 14, ma.max = 14)


#Dado los resultados del correlograma, se ve un indicio de una serie con resagos estacionales (S) sin embargo establecemos como modelos
#iniciales de benchmark los siguientes basando en el correlograma y el EACF:

#-importante notas que aparecen tendencias en q=7 y p=7, lo cual da indicios de estacionalidad

install.packages("forecast")

#{r modelado-arima_pt5}
library(forecast)

m_ar2 <- Arima(
  demanda_train,
  order = c(2, 1, 0),
  include.drift = TRUE,
  method = "ML"
)

m_ma3 <- Arima(
  demanda_train,
  order = c(0, 1, 3),
  include.drift = TRUE,
  method = "ML"
)

m_arima13 <- Arima(
  demanda_train,
  order = c(1, 1, 3),
  include.drift = TRUE,
  method = "ML"
)

m_arima111 <- Arima(
  demanda_train,
  order = c(1, 1, 1),
  include.drift = TRUE,
  method = "ML"
)




#{r modelado-arima_pt6}
m_ar2
tsdiag(m_ar2)
qqnorm(residuals(m_ar2))
qqline(residuals(m_ar2))
m_ma3
tsdiag(m_ma3)
qqnorm(residuals(m_ma3))
qqline(residuals(m_ma3))
m_arima13
tsdiag(m_arima13)
qqnorm(residuals(m_arima13))
qqline(residuals(m_arima13))
m_arima111
tsdiag(m_arima111)
qqnorm(residuals(m_arima111))
qqline(residuals(m_arima111))


#Dado el chequeo de los residuos y AIC, se observa que el modelo ARIMA(1,1,3) es el que mejor se ajusta a la serie de demanda diferenciada
#sin embargo el residuo de los mismos no es un Ruido Blanco como se puede observar claramente en el ACF del mismo, tampoco se distribuyen de 
#forma normal de acuerdo al QQplot y tiene valores bajos para la prueba Ljung-Box lo que indica que no es bueno el ajuste del modelo.


## SARIMA
#Gráficos para determinar bien s y D
#{r modelado-sarima_1}
# Series base
demanda_train <- na.omit(demanda_train)

# Diferencias
d1_demanda <- diff(demanda_train, lag = 1)
d7_demanda <- diff(demanda_train, lag = 7)
d1_d7_demanda <- diff(diff(demanda_train, lag = 1), lag = 7)

# Gráficos
par(mfrow = c(4, 1), mar = c(3, 4, 2, 1))

plot(demanda_train, type = "l",
     main = "Demanda en niveles",
     ylab = "GWh", xlab = "")

plot(d1_demanda, type = "l",
     main = "Primera diferencia: d = 1",
     ylab = "Δ demanda", xlab = "")

plot(d7_demanda, type = "l",
     main = "Diferencia semanal: D = 1, s = 7",
     ylab = "Δ7 demanda", xlab = "")

plot(d1_d7_demanda, type = "l",
     main = "Primera diferencia + diferencia semanal",
     ylab = "Δ Δ7 demanda", xlab = "")

par(mfrow = c(1, 1))


#{r modelado-sarima_2}
par(mfrow = c(3, 2), mar = c(4, 4, 2, 1))

acf(d1_demanda, lag.max = 56,
    main = "ACF — primera diferencia")
pacf(d1_demanda, lag.max = 56,
     main = "PACF — primera diferencia")

acf(d7_demanda, lag.max = 56,
    main = "ACF — diferencia semanal")
pacf(d7_demanda, lag.max = 56,
     main = "PACF — diferencia semanal")

acf(d1_d7_demanda, lag.max = 56,
    main = "ACF — d = 1 y D = 1")
pacf(d1_d7_demanda, lag.max = 56,
     main = "PACF — d = 1 y D = 1")

par(mfrow = c(1, 1))


#Basado en esto probamos con una serie SARIMA(1,1,3)(0,1,1), s=7

#{r modelado-sarima_3}
m_sarima113_011_7 <- Arima(
  demanda_train,
  order = c(1, 1, 3),
  seasonal = list(order = c(0, 1, 1), period = 7),
  include.drift = TRUE,
  method = "ML"
)
m_sarima113_011_7
tsdiag(m_sarima113_011_7)
qqnorm(residuals(m_sarima113_011_7))
qqline(residuals(m_sarima113_011_7))

#Se ejecuta el EACF para revisar el mejor p,q

#{r eacf-demanda}
demanda_diff <- diff(diff(demanda_train, lag = 7), lag = 1)
eacf(demanda_diff)

#La EACF sobre la serie doblemente diferenciada (d=1, D=1) sugiere que la estructura ARMA podría tener p=1 y q=2. Se estima entonces un SARIMA(1,1,2)(0,1,1), s=7 para compararlo con los modelos previos vía AIC y BIC.

#{r sarima112}
m_sarima112_011_7 <- Arima(
  demanda_train,
  order = c(1, 1, 2),
  seasonal = list(order = c(0, 1, 1), period = 7),
  include.mean = FALSE,
  method = "ML"
)
m_sarima112_011_7
tsdiag(m_sarima112_011_7)
qqnorm(residuals(m_sarima112_011_7))
qqline(residuals(m_sarima112_011_7))


## Comparacion AIC y BIC de los modelos - Calculo RMSE

### Serie de tiempo completa

#{r serie-completa, fig.height=5, fig.width=10}
# Serie completa con linea vertical separando train/test
plot(datos$fecha, datos$demanda_gwh, type = "l", lwd = 0.8, col = "#1f3b5c",
     main = "Demanda diaria de energia - Serie completa",
     xlab = "Fecha", ylab = "GWh")
abline(v = datos$fecha[n - h], col = "red", lty = 2, lwd = 1.5)
legend("topleft", legend = c("Train", "Test"), 
       col = c("#1f3b5c", "red"), lty = c(1, 2), lwd = c(0.8, 1.5))
grid(col = "gray90")


### Predicciones sobre el periodo de test

#{r predicciones-test, fig.height=6, fig.width=10}
pred_arima13     <- forecast(m_arima13, h = h)
pred_sarima113   <- forecast(m_sarima113_011_7, h = h)
pred_sarima112   <- forecast(m_sarima112_011_7, h = h)

fechas_test <- datos$fecha[(n - h + 1):n]

par(mfrow = c(3, 1), mar = c(4, 4, 3, 1))

plot(fechas_test, as.numeric(demanda_test), type = "o", pch = 16, cex = 0.6,
     col = "#1f3b5c", lwd = 1.2,
     main = "ARIMA(1,1,3) - Prediccion vs Real",
     xlab = "", ylab = "GWh",
     ylim = range(c(demanda_test, pred_arima13$mean, pred_arima13$lower, pred_arima13$upper)))
lines(fechas_test, as.numeric(pred_arima13$mean), col = "#d62728", lwd = 2)
polygon(c(fechas_test, rev(fechas_test)),
        c(as.numeric(pred_arima13$lower[,2]), rev(as.numeric(pred_arima13$upper[,2]))),
        col = rgb(0.84, 0.15, 0.16, 0.2), border = NA)
legend("topright", legend = c("Real", "Prediccion", "IC 95%"),
       col = c("#1f3b5c", "#d62728", rgb(0.84, 0.15, 0.16, 0.3)),
       lty = c(1, 1, NA), pch = c(16, NA, 15), lwd = c(1.2, 2, NA), cex = 0.8)
grid(col = "gray90")

plot(fechas_test, as.numeric(demanda_test), type = "o", pch = 16, cex = 0.6,
     col = "#1f3b5c", lwd = 1.2,
     main = "SARIMA(1,1,3)(0,1,1)[7] - Prediccion vs Real",
     xlab = "", ylab = "GWh",
     ylim = range(c(demanda_test, pred_sarima113$mean, pred_sarima113$lower, pred_sarima113$upper)))
lines(fechas_test, as.numeric(pred_sarima113$mean), col = "#2ca02c", lwd = 2)
polygon(c(fechas_test, rev(fechas_test)),
        c(as.numeric(pred_sarima113$lower[,2]), rev(as.numeric(pred_sarima113$upper[,2]))),
        col = rgb(0.17, 0.63, 0.17, 0.2), border = NA)
legend("topright", legend = c("Real", "Prediccion", "IC 95%"),
       col = c("#1f3b5c", "#2ca02c", rgb(0.17, 0.63, 0.17, 0.3)),
       lty = c(1, 1, NA), pch = c(16, NA, 15), lwd = c(1.2, 2, NA), cex = 0.8)
grid(col = "gray90")

plot(fechas_test, as.numeric(demanda_test), type = "o", pch = 16, cex = 0.6,
     col = "#1f3b5c", lwd = 1.2,
     main = "SARIMA(1,1,2)(0,1,1)[7] - Prediccion vs Real",
     xlab = "Fecha", ylab = "GWh",
     ylim = range(c(demanda_test, pred_sarima112$mean, pred_sarima112$lower, pred_sarima112$upper)))
lines(fechas_test, as.numeric(pred_sarima112$mean), col = "#ff7f0e", lwd = 2)
polygon(c(fechas_test, rev(fechas_test)),
        c(as.numeric(pred_sarima112$lower[,2]), rev(as.numeric(pred_sarima112$upper[,2]))),
        col = rgb(1, 0.5, 0.05, 0.2), border = NA)
legend("topright", legend = c("Real", "Prediccion", "IC 95%"),
       col = c("#1f3b5c", "#ff7f0e", rgb(1, 0.5, 0.05, 0.3)),
       lty = c(1, 1, NA), pch = c(16, NA, 15), lwd = c(1.2, 2, NA), cex = 0.8)
grid(col = "gray90")

par(mfrow = c(1, 1))


#{r comparacion-predicciones, fig.height=5, fig.width=10}
plot(fechas_test, as.numeric(demanda_test), type = "o", pch = 16, cex = 0.7,
     col = "#1f3b5c", lwd = 1.5,
     main = "Comparacion de predicciones: ARIMA vs SARIMA",
     xlab = "Fecha", ylab = "GWh",
     ylim = range(c(demanda_test, pred_arima13$mean, pred_sarima113$mean, pred_sarima112$mean)))
lines(fechas_test, as.numeric(pred_arima13$mean),   col = "#d62728", lwd = 2)
lines(fechas_test, as.numeric(pred_sarima113$mean), col = "#2ca02c", lwd = 2)
lines(fechas_test, as.numeric(pred_sarima112$mean), col = "#ff7f0e", lwd = 2)
legend("topright",
       legend = c("Real", "ARIMA(1,1,3)", "SARIMA(1,1,3)(0,1,1)[7]", "SARIMA(1,1,2)(0,1,1)[7]"),
       col = c("#1f3b5c", "#d62728", "#2ca02c", "#ff7f0e"),
       lty = 1, pch = c(16, NA, NA, NA), lwd = c(1.5, 2, 2, 2), cex = 0.9)
grid(col = "gray90")


#{r metricas-comparacion}
rmse <- function(real, pred) sqrt(mean((real - pred)^2))
mae  <- function(real, pred) mean(abs(real - pred))

comparacion_modelos <- data.frame(
  Modelo = c("ARIMA(1,1,3)", 
             "SARIMA(1,1,3)(0,1,1)[7]", 
             "SARIMA(1,1,2)(0,1,1)[7]"),
  AIC = c(AIC(m_arima13), 
          AIC(m_sarima113_011_7), 
          AIC(m_sarima112_011_7)),
  BIC = c(BIC(m_arima13), 
          BIC(m_sarima113_011_7), 
          BIC(m_sarima112_011_7)),
  RMSE_test = c(rmse(as.numeric(demanda_test), as.numeric(pred_arima13$mean)),
                rmse(as.numeric(demanda_test), as.numeric(pred_sarima113$mean)),
                rmse(as.numeric(demanda_test), as.numeric(pred_sarima112$mean))),
  MAE_test  = c(mae(as.numeric(demanda_test), as.numeric(pred_arima13$mean)),
                mae(as.numeric(demanda_test), as.numeric(pred_sarima113$mean)),
                mae(as.numeric(demanda_test), as.numeric(pred_sarima112$mean)))
)
comparacion_modelos[, 2:5] <- round(comparacion_modelos[, 2:5], 4)

cat(strrep("=", 60), "\n")
cat("COMPARACION DE MODELOS\n")
cat(strrep("=", 60), "\n\n")
print(comparacion_modelos, row.names = FALSE)

cat("\n", strrep("-", 60), "\n")
cat("Mejor modelo segun AIC :", comparacion_modelos$Modelo[which.min(comparacion_modelos$AIC)],  "\n")
cat("Mejor modelo segun BIC :", comparacion_modelos$Modelo[which.min(comparacion_modelos$BIC)],  "\n")
cat("Mejor modelo segun RMSE:", comparacion_modelos$Modelo[which.min(comparacion_modelos$RMSE_test)], "\n")
cat("Mejor modelo segun MAE :", comparacion_modelos$Modelo[which.min(comparacion_modelos$MAE_test)],  "\n")

#El modelo SARIMA captura la estacionalidad semanal de la demanda electrica, lo que generalmente resulta en mejores predicciones a corto plazo comparado con el ARIMA simple.

#Jarque-Bera
#La prueba de Jarque-Bera evalúa si los residuos del modelo siguen una distribución normal, contrastando simultáneamente asimetría y curtosis. Su rechazo indica que los errores tienen colas más pesadas de lo esperado bajo normalidad.

#{r jarque-bera}
library(tseries)

jb_13 <- jarque.bera.test(residuals(m_arima13))
jb_112 <- jarque.bera.test(residuals(m_sarima112_011_7))
jb_113 <- jarque.bera.test(residuals(m_sarima113_011_7))

cat("Jarque-Bera — ARIMA(1,1,3)[7]:\n")
print(jb_13)

cat("Jarque-Bera — SARIMA(1,1,2)(0,1,1)[7]:\n")
print(jb_112)

cat("\nJarque-Bera — SARIMA(1,1,3)(0,1,1)[7]:\n")
print(jb_113)



#Antes de aplicar un modelo GARCH, es necesario verificar si los residuos del SARIMA presentan heterocedasticidad condicional, es decir, si la varianza de los errores cambia en el tiempo. Esto se evalúa aplicando el test de Ljung-Box sobre los residuos al cuadrado: si existe autocorrelación en ellos, hay evidencia de efectos ARCH que justifican un modelo de volatilidad.

#{r test-arch_sarima112_001_7}
residuos <- residuals(m_sarima112_011_7)

# Test Ljung-Box sobre residuos al cuadrado
test_arch <- Box.test(residuos^2, lag = 10, type = "Ljung-Box")
cat("Test Ljung-Box sobre residuos^2:\n")
print(test_arch)

# Gráfico de residuos al cuadrado
par(mfrow = c(2, 1), mar = c(4, 4, 3, 1))
plot(residuos^2, type = "l", col = "#1f3b5c", lwd = 0.7,
     main = "Residuos al cuadrado - SARIMA(1,1,2)(0,1,1)[7]",
     xlab = "Tiempo", ylab = expression(epsilon^2))
grid(col = "gray90")

acf(residuos^2, main = "ACF de residuos al cuadrado", col = "#1f3b5c")
par(mfrow = c(1, 1))


#{r test-arch_sarima113_001_7}
residuos <- residuals(m_sarima113_011_7)

# Test Ljung-Box sobre residuos al cuadrado
test_arch <- Box.test(residuos^2, lag = 10, type = "Ljung-Box")
cat("Test Ljung-Box sobre residuos^2:\n")
print(test_arch)

# Gráfico de residuos al cuadrado
par(mfrow = c(2, 1), mar = c(4, 4, 3, 1))
plot(residuos^2, type = "l", col = "#1f3b5c", lwd = 0.7,
     main = "Residuos al cuadrado - SARIMA(1,1,2)(0,1,1)[7]",
     xlab = "Tiempo", ylab = expression(epsilon^2))
grid(col = "gray90")

acf(residuos^2, main = "ACF de residuos al cuadrado", col = "#1f3b5c")
par(mfrow = c(1, 1))


#Los resultados del test de Ljung-Box sobre los residuos al cuadrado son consistentes en ambos modelos SARIMA: p-value de 0.2278 para el SARIMA(1,1,2)(0,1,1)₇ y 0.2294 para el SARIMA(1,1,3)(0,1,1)₇, ambos superiores a 0.05. Esto indica ausencia de heterocedasticidad condicional en los dos casos, por lo que la aplicación de modelos ARCH/GARCH no está justificada. El único elemento de atención es un spike puntual alrededor de la observación 800, el cual pordría ser atribuible a la pandemia de COVID-19, lo que podría sugerir que es necesario incorporar una variable dummy para ese período en versiones posteriores del modelo.

#Seccion 3.3 - Modelo de Volatilidad Condicional 
#- No aplica ningun modelo para la serie de demanda 
#- Garch para la serie de precios 

### Log-retornos del precio y verificación de efectos ARCH

#El GARCH NO aplica a la demanda (sus residuos resultaron homocedásticos en 3.2). La volatilidad condicional se evidencia en **precio de bolsa**. 

#{r garch-retornos}
precio   <- datos$precio_bolsa_cop_kwh
ret_log  <- 100 * diff(log(precio))       
fechas_r <- datos$fecha[-1]

# Normalidad y colas 
jb <- jarque.bera.test(ret_log)

# ¿Hay efectos ARCH?
lb2  <- Box.test(ret_log^2, lag = 10, type = "Ljung-Box")  
arch <- ArchTest(ret_log, lags = 10)                       

cat(sprintf("Jarque-Bera : JB=%.1f  p=%.2e  (colas pesadas)\n",
            jb$statistic, jb$p.value))
cat(sprintf("Ljung-Box(r^2,10): X2=%.1f  p=%.3g\n", lb2$statistic, lb2$p.value))
cat(sprintf("ARCH-LM(10): LM=%.1f  p=%.3g  -> %s\n",
            arch$statistic, arch$p.value,
            ifelse(arch$p.value < 0.05, "HAY efectos ARCH (GARCH justificado)",
                                        "sin efectos ARCH")))


### Estimación del GARCH(1,1) con estadistico t-Student

#Se elige t-Student por las colas pesadas (curtosis ≈ 3,2; Jarque-Bera rechaza
#normalidad). Se compara contra un GJR-GARCH para revisar asimetría.

#{r garch-fit}
spec_garch <- ugarchspec(
  variance.model = list(model = "sGARCH",  garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std")

spec_gjr <- ugarchspec(
  variance.model = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std")

fit_garch <- ugarchfit(spec_garch, ret_log, solver = "hybrid")
fit_gjr   <- ugarchfit(spec_gjr,   ret_log, solver = "hybrid")

# Tabla de coeficientes (estimado, error estándar, p-valor)
print(round(fit_garch@fit$matcoef, 5))

# Persistencia y volatilidad de largo plazo
cf   <- coef(fit_garch)
pers <- cf["alpha1"] + cf["beta1"]
uncond <- sqrt(cf["omega"] / (1 - pers))
cat(sprintf("\nPersistencia (alpha+beta) = %.4f\n", pers))
cat(sprintf("Vol. incondicional diaria = %.2f %%\n", uncond))
cat(sprintf("Half-life del shock        = %.1f dias\n", log(0.5)/log(pers)))

# Comparación de información: GARCH vs GJR
ic <- rbind(GARCH = infocriteria(fit_garch)[1:2],
            GJR   = infocriteria(fit_gjr)[1:2])
colnames(ic) <- c("Akaike", "Bayes"); print(round(ic, 4))


### Volatilidad condicional estimada

#{r garch-vol-plot, fig.height=5.5, fig.width=11}
sigma_t <- sigma(fit_garch)
op <- par(mfrow = c(2, 1), mar = c(3, 4, 2, 1))
plot(fechas_r, ret_log, type = "l", lwd = 0.5, col = "#8c2d2d",
     main = "Log-retornos diarios del precio de bolsa (%)", xlab = "", ylab = "")
abline(h = 0, col = "black", lwd = 0.5)
plot(fechas_r, sigma_t, type = "l", lwd = 0.9, col = "#1f3b5c",
     main = expression("Volatilidad condicional estimada "*hat(sigma)[t]*" — GARCH(1,1)-t"),
     xlab = "Fecha", ylab = "sigma (%)")
abline(h = uncond, col = "#d62728", lty = 2)
par(op)


### Pronóstico de volatilidad a 30 días

#Un GARCH proyecta la **volatilidad**. 
#El horizonte de 30 días muestra la reversión de la varianza hacia su nivel de largo plazo.

#{r garch-forecast, fig.height=4.5, fig.width=9}
fc        <- ugarchforecast(fit_garch, n.ahead = 30)
sigma_fc  <- as.numeric(sigma(fc))
fechas_fc <- seq(max(fechas_r) + 1, by = "day", length.out = 30)

cat(sprintf("sigma d+1 = %.2f %% | d+7 = %.2f %% | d+30 = %.2f %% | incond = %.2f %%\n",
            sigma_fc[1], sigma_fc[7], sigma_fc[30], uncond))

cola <- 120
sigma_t <- as.numeric(sigma_t)
plot(tail(fechas_r, cola), tail(sigma_t, cola), type = "l", col = "#1f3b5c", lwd = 1,
     xlim = range(c(tail(fechas_r, cola), fechas_fc)),
     ylim = range(c(tail(sigma_t, cola), sigma_fc, uncond)),
     main = "Pronóstico de volatilidad condicional a 30 días — precio de bolsa",
     xlab = "Fecha", ylab = "sigma (%)")
lines(fechas_fc, sigma_fc, col = "#d62728", lwd = 2, type = "o", pch = 16, cex = 0.5)
abline(h = uncond, col = "gray40", lty = 2)
abline(v = max(fechas_r), col = "black", lty = 3)
legend("topright", c("Vol. histórica", "Pronóstico 30 d", "Nivel incondicional"),
       col = c("#1f3b5c", "#d62728", "gray40"), lty = c(1, 1, 2),
       pch = c(NA, 16, NA), lwd = c(1, 2, 1), cex = 0.8)


### Validacion del Modelo

#{r garch-check}
z <- residuals(fit_garch, standardize = TRUE)
lb_z   <- Box.test(z^2, lag = 10, type = "Ljung-Box")
arch_z <- ArchTest(as.numeric(z), lags = 10)
cat(sprintf("Residuos estandarizados — Ljung-Box(z^2,10) p=%.3f | ARCH-LM(10) p=%.3f\n",
            lb_z$p.value, arch_z$p.value))

#Las pruebas de Ljung-Box sobre los residuos al cuadrado (p ≈ 0,000) y de efectos ARCH (p ≈ 0,000) sobre los residuos estandarizados indican que el GARCH(1,1)-t no elimina por completo la heterocedasticidad condicional y aún queda algo de estructura sin explicar.

### Pronóstico a 30 días

#Un GARCH proyecta la **volatilidad**, no el nivel del precio (cuyo retorno medio
#es ≈ 0). Traducimos esa volatilidad a una banda de precio: el cono que se abre
#muestra el rango esperado de la bolsa en los próximos 30 días.

#{r garch-fan, fig.height=5, fig.width=11}
# --- Insumos del GARCH ---
P0     <- as.numeric(tail(precio, 1))
sig_fc <- as.numeric(sigma(ugarchforecast(fit_garch, n.ahead = 30)))  # % diario
mu     <- as.numeric(coef(fit_garch)["mu"])
nu     <- as.numeric(coef(fit_garch)["shape"])   #

h        <- 30
cum_std  <- sqrt(cumsum(sig_fc^2)) / 100          # desv. acumulada (proporción)
drift    <- cumsum(rep(mu, h)) / 100
esc      <- sqrt((nu - 2) / nu)                    # escala t estandarizada (var = 1)
z95 <- qt(0.975, nu) * esc;  z50 <- qt(0.75, nu) * esc

fechas_fc <- seq(max(fechas_r) + 1, by = "day", length.out = h)
media <- P0 * exp(drift)
lo95  <- P0 * exp(drift - z95 * cum_std); hi95 <- P0 * exp(drift + z95 * cum_std)
lo50  <- P0 * exp(drift - z50 * cum_std); hi50 <- P0 * exp(drift + z50 * cum_std)

# --- Gráfico ---
cola <- 90
plot(tail(fechas_r, cola), tail(precio, cola), type = "l", col = "#1f3b5c", lwd = 1.4,
     xlim = range(c(tail(fechas_r, cola), fechas_fc)),
     ylim = range(c(tail(precio, cola), lo95, hi95)),
     main = "Cono de incertidumbre del precio de bolsa a 30 días (GARCH(1,1)-t)",
     xlab = "Fecha", ylab = "Precio de bolsa (COP/kWh)")
polygon(c(fechas_fc, rev(fechas_fc)), c(lo95, rev(hi95)), col = rgb(.84,.15,.16,.15), border = NA)
polygon(c(fechas_fc, rev(fechas_fc)), c(lo50, rev(hi50)), col = rgb(.84,.15,.16,.30), border = NA)
lines(fechas_fc, media, col = "#d62728", lwd = 1.8, lty = 2)
abline(v = max(fechas_r), col = "black", lty = 3)
legend("topleft", c("Precio observado","IC 95%","IC 50%","Trayectoria central"),
       col = c("#1f3b5c", rgb(.84,.15,.16,.15), rgb(.84,.15,.16,.30), "#d62728"),
       lwd = c(1.4,NA,NA,1.8), lty = c(1,NA,NA,2), pch = c(NA,15,15,NA),
       pt.cex = 2, cex = .85, bty = "n")

# --- Métricas de riesgo citables ---
var95 <- qt(0.975, nu) * esc * sig_fc[1]
var99 <- qt(0.99,  nu) * esc * sig_fc[1]
cat(sprintf("Precio hoy: %.0f COP/kWh\n", P0))
cat(sprintf("Banda +30d 95%%: [%.0f, %.0f]  |  50%%: [%.0f, %.0f]\n",
            lo95[h], hi95[h], lo50[h], hi50[h]))
cat(sprintf("VaR 1 día 95%% = %.1f%%  |  99%% = %.1f%%\n", var95, var99))


##########################################################################
##########################################################################
##########################################################################
##########################################################################
##########################################################################

# SSA

# Paquetes
if (!requireNamespace("Rssa", quietly = TRUE)) install.packages("Rssa")
library(Rssa)
library(forecast)

# Se mantiene la misma partición train/test
# h = 30
# n = nrow(datos)
# demanda_train y demanda_test ya fueron creadas previamente

demanda_train_vec <- as.numeric(demanda_train)
demanda_test_vec  <- as.numeric(demanda_test)
fechas_test       <- datos$fecha[(n - h + 1):n]

# SSA se aplica sobre la demanda en niveles.
# frequency = 7 porque el patrón dominante identificado es semanal.
demanda_train_ssa <- ts(demanda_train_vec, frequency = 7)

# Ventana SSA:
# 364 = 52 semanas. Es útil porque incorpora varios ciclos semanales
# y permite observar componentes de mediano plazo.
L_ssa <- min(364, floor(length(demanda_train_ssa) / 2))

cat("Longitud entrenamiento:", length(demanda_train_ssa), "\n")
cat("Ventana SSA L:", L_ssa, "\n")

# ------------------------------------------------
# 4.2 Descomposición SSA
# ------------------------------------------------

ssa_demanda <- ssa(
  demanda_train_ssa,
  L = L_ssa,
  kind = "1d-ssa"
)

summary(ssa_demanda)


# ------------------------------------------------
# 4.3 Herramientas visuales SSA
# ------------------------------------------------

# 1. Scree plot / valores singulares
# Sirve para ver en qué punto los componentes empiezan a aportar poco.
plot(ssa_demanda, type = "values", idx = 1:40,
     main = "SSA - Valores singulares de la demanda")

# 2. Eigenvectors
# Componentes suaves suelen asociarse a tendencia.
# Componentes oscilatorios suelen asociarse a ciclos.
plot(ssa_demanda, type = "vectors", idx = 1:16,
     main = "SSA - Eigenvectors demanda")

# 3. Pares de eigenvectors
# Pares con forma regular suelen representar periodicidades.
plot(ssa_demanda, type = "paired", idx = 2:15, plot.contrib = FALSE,
     main = "SSA - Pares de eigenvectors")

# 4. Matriz de w-correlación
# Bloques oscuros sugieren componentes que deben agruparse.
wcor_demanda <- wcor(ssa_demanda, groups = 1:30)
plot(wcor_demanda, scales = list(at = c(5, 10, 15, 20, 25, 30)),
     main = "SSA - Matriz de w-correlación")

# ------------------------------------------------
# 4.4 Reconstrucción SSA ajustada según pares de eigenvectors
# ------------------------------------------------

# Según el gráfico de pares de eigenvectors:
# - Componente 1: tendencia
# - Pares 2-3, 6-7 y 11-12: componentes periódicos relevantes
# - El resto se trata como ruido o señal secundaria no usada en la reconstrucción principal

grupo_tendencia <- c(1)

grupo_periodico_23    <- c(2, 3)
grupo_periodico_67    <- c(6, 7)
grupo_periodico_1112  <- c(11, 12)

grupo_periodico <- c(
  grupo_periodico_23,
  grupo_periodico_67,
  grupo_periodico_1112
)

grupo_senal <- sort(unique(c(grupo_tendencia, grupo_periodico)))

rec_demanda <- reconstruct(
  ssa_demanda,
  groups = list(
    Tendencia = grupo_tendencia,
    Periodico_2_3 = grupo_periodico_23,
    Periodico_6_7 = grupo_periodico_67,
    Periodico_11_12 = grupo_periodico_1112,
    Senal_filtrada = grupo_senal
  )
)

demanda_tendencia <- as.numeric(rec_demanda$Tendencia)
demanda_p23       <- as.numeric(rec_demanda$Periodico_2_3)
demanda_p67       <- as.numeric(rec_demanda$Periodico_6_7)
demanda_p1112     <- as.numeric(rec_demanda$Periodico_11_12)
demanda_filtrada  <- as.numeric(rec_demanda$Senal_filtrada)

# Gráfica de componentes reconstruidos
par(mfrow = c(6, 1), mar = c(3, 4, 2, 1))

plot(demanda_train_vec, type = "l",
     main = "Demanda original - train",
     ylab = "GWh", xlab = "")

plot(demanda_tendencia, type = "l",
     main = "SSA - Tendencia: componente 1",
     ylab = "GWh", xlab = "")

plot(demanda_p23, type = "l",
     main = "SSA - Par periódico 2-3",
     ylab = "GWh", xlab = "")

plot(demanda_p67, type = "l",
     main = "SSA - Par periódico 6-7",
     ylab = "GWh", xlab = "")

plot(demanda_p1112, type = "l",
     main = "SSA - Par periódico 11-12",
     ylab = "GWh", xlab = "")

plot(demanda_filtrada, type = "l",
     main = "Demanda filtrada SSA: 1 + 2-3 + 6-7 + 11-12",
     ylab = "GWh", xlab = "")

par(mfrow = c(1, 1))

# ------------------------------------------------
# 4.5 Funciones auxiliares
# ------------------------------------------------

rmse <- function(real, pred) sqrt(mean((real - pred)^2))
mae  <- function(real, pred) mean(abs(real - pred))

filtrar_ssa <- function(obj_ssa, idx) {
  rec <- reconstruct(obj_ssa, groups = list(Senal = idx))
  as.numeric(rec$Senal)
}

# ------------------------------------------------
# 4.6 Modelos SARIMA sobre señales SSA filtradas
# ------------------------------------------------

# Se prueban combinaciones basadas en los pares detectados visualmente.
# La señal principal será: 1 + 2-3 + 6-7 + 11-12.

grupos_candidatos <- list(
  SSA_1_23 = c(1, 2, 3),
  SSA_1_23_67 = c(1, 2, 3, 6, 7),
  SSA_1_23_67_1112 = c(1, 2, 3, 6, 7, 11, 12)
)

resultados_ssa <- data.frame()
predicciones_ssa <- list()
modelos_ssa <- list()

for (nm in names(grupos_candidatos)) {
  
  idx <- grupos_candidatos[[nm]]
  
  y_filtrada <- filtrar_ssa(ssa_demanda, idx)
  y_filtrada_ts <- ts(y_filtrada, frequency = 7)
  
  ajuste <- tryCatch(
    {
      Arima(
        y_filtrada_ts,
        order = c(1, 1, 2),
        seasonal = list(order = c(0, 1, 1), period = 7),
        include.mean = FALSE,
        method = "ML"
      )
    },
    error = function(e) {
      message("Error en ", nm, ": ", e$message)
      NULL
    }
  )
  
  if (!is.null(ajuste)) {
    
    pred <- forecast(ajuste, h = h)
    pred_vec <- as.numeric(pred$mean)
    
    predicciones_ssa[[nm]] <- pred_vec
    modelos_ssa[[nm]] <- ajuste
    
    resultados_ssa <- rbind(
      resultados_ssa,
      data.frame(
        Modelo = paste0("SARIMA sobre demanda filtrada ", nm),
        Grupo_SSA = nm,
        Componentes = paste(idx, collapse = ","),
        AIC = AIC(ajuste),
        BIC = BIC(ajuste),
        RMSE_test = rmse(demanda_test_vec, pred_vec),
        MAE_test  = mae(demanda_test_vec, pred_vec)
      )
    )
  }
}

resultados_ssa

# ------------------------------------------------
# 4.7 Comparación contra SARIMA base Entrega 2
# ------------------------------------------------

# Modelo base seleccionado en Entrega 2:
# SARIMA(1,1,2)(0,1,1)[7]

pred_sarima_base <- forecast(m_sarima112_011_7, h = h)
pred_sarima_base_vec <- as.numeric(pred_sarima_base$mean)

resultado_base <- data.frame(
  Modelo = "SARIMA base Entrega 2: SARIMA(1,1,2)(0,1,1)[7]",
  Grupo_SSA = "Sin SSA",
  Componentes = "Serie original",
  AIC = AIC(m_sarima112_011_7),
  BIC = BIC(m_sarima112_011_7),
  RMSE_test = rmse(demanda_test_vec, pred_sarima_base_vec),
  MAE_test  = mae(demanda_test_vec, pred_sarima_base_vec)
)

comparacion_ssa <- rbind(resultado_base, resultados_ssa)

comparacion_ssa$AIC <- round(comparacion_ssa$AIC, 2)
comparacion_ssa$BIC <- round(comparacion_ssa$BIC, 2)
comparacion_ssa$RMSE_test <- round(comparacion_ssa$RMSE_test, 4)
comparacion_ssa$MAE_test  <- round(comparacion_ssa$MAE_test, 4)

cat("\n")
cat(strrep("=", 80), "\n")
cat("COMPARACIÓN SARIMA BASE VS SARIMA CON FILTRO SSA\n")
cat(strrep("=", 80), "\n\n")

print(comparacion_ssa, row.names = FALSE)

cat("\nMejor modelo según RMSE:\n")
print(comparacion_ssa[which.min(comparacion_ssa$RMSE_test), ], row.names = FALSE)

cat("\nMejor modelo según MAE:\n")
print(comparacion_ssa[which.min(comparacion_ssa$MAE_test), ], row.names = FALSE)

# ------------------------------------------------
# 4.8 Gráfica: mejor SSA filtrado vs SARIMA base
# ------------------------------------------------

mejor_grupo <- resultados_ssa$Grupo_SSA[which.min(resultados_ssa$RMSE_test)]
pred_mejor_ssa <- predicciones_ssa[[mejor_grupo]]

plot(fechas_test, demanda_test_vec, type = "o", pch = 16, cex = 0.7,
     main = "Pronóstico demanda: SARIMA base vs SARIMA con filtro SSA",
     xlab = "Fecha", ylab = "Demanda GWh")

lines(fechas_test, pred_sarima_base_vec, lwd = 2, lty = 2)
lines(fechas_test, pred_mejor_ssa, lwd = 2, lty = 3)

legend("topright",
       legend = c(
         "Real",
         "SARIMA base Entrega 2",
         paste0("SARIMA + SSA filtrada: ", mejor_grupo)
       ),
       lty = c(1, 2, 3),
       pch = c(16, NA, NA),
       lwd = c(1, 2, 2),
       cex = 0.8)

grid()
