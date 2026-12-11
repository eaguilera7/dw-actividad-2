# Simulación académica reproducible. Ejecutar desde la raíz de la entrega.
library(data.table)
dir.create("datos", showWarnings = FALSE)
set.seed(20261210)
n <- 70L * 1440L
i <- 0:(n - 1L)
hora <- (i %% 1440L) / 60
dia <- i %/% 1440L
# Componentes compartidos por las mediciones: ciclo diurno, tiempo y actividad.
ciclo <- cos(2 * pi * (hora - 14) / 24)
clima <- 1.4 * sin(2 * pi * dia / 13) + 0.7 * cos(2 * pi * dia / 6)
actividad <- exp(-((hora - 8) / 2)^2) + 0.85 * exp(-((hora - 18) / 2.7)^2)
temp <- 15 + 4.8 * ciclo + clima + rnorm(n, 0, 0.95)
hum <- pmin(99, pmax(24, 72 - 2.2 * (temp - 15) + 2 * clima + rnorm(n, 0, 3)))
co2 <- 435 + 84 * actividad + 0.9 * (hum - 72) + rnorm(n, 0, 14)
pm <- pmax(0.5, 14 + 0.095 * (co2 - 435) + 0.13 * (hum - 72) + rnorm(n, 0, 2.5))
# Picos artificiales y pérdidas de transmisión según el horario registrado.
picos <- sample.int(n, round(0.012 * n))
pm[picos] <- pm[picos] + runif(length(picos), 90, 250)
noche <- hora < 6 | hora >= 21
temp[runif(n) < 0.025] <- NA_real_
hum[runif(n) < ifelse(noche, 0.12, 0.035)] <- NA_real_
pm[runif(n) < ifelse(noche, 0.24, 0.035)] <- NA_real_
co2[runif(n) < ifelse(noche, 0.10, 0.03)] <- NA_real_
inicio <- as.POSIXct("2026-01-01 00:00:00", tz = "America/Guayaquil")
sensores <- data.table(fecha_hora = format(inicio + 60 * i, "%Y-%m-%d %H:%M:%S",
                                           tz = "America/Guayaquil"),
                       Temperatura = round(temp, 2), Humedad = round(hum, 2),
                       PM2_5 = round(pm, 2), CO2 = round(co2, 2))
fwrite(sensores, "datos/sensores_simulados.csv", na = "NA")
