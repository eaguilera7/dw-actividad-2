# Parte B. Ejecutar desde la carpeta que contiene datos/, codigo/ y resultados/.
library(data.table)
library(ggplot2)
for (d in c("resultados", "figuras")) dir.create(d, showWarnings = FALSE)
setDTthreads(2L)
vars <- c("Temperatura", "Humedad", "PM2_5", "CO2")
nom <- c(Temperatura = "Temperatura (°C)", Humedad = "Humedad (%)",
         PM2_5 = "PM2.5 (µg/m³)", CO2 = "CO2 (ppm)")
save_tab <- function(x, nombre) fwrite(x, file.path("resultados", paste0(nombre, ".csv")), na = "NA")
save_fig <- function(p, nombre, alto = 3.5) {
 ggsave(file.path("figuras", paste0(nombre, ".png")), p, width = 7.3, height = alto, dpi = 200, bg = "white")
}
theme_set(theme_minimal(base_size = 12) +
 theme(panel.grid.minor = element_blank(), axis.title = element_text(colour = "#271448"),
       plot.margin = margin(7, 12, 7, 9), strip.text = element_text(face = "bold"),
       legend.position = "bottom", legend.title = element_blank()))
mad_lim <- function(x) {
 med <- median(x, na.rm = TRUE)
 des <- mad(x, center = med, constant = 1, na.rm = TRUE)
 if (!is.finite(des) || des <= 0) stop("La MAD debe ser positiva y finita.")
 c(mediana = med, mad = des, inf = med - 3.5 * des / 0.6745, sup = med + 3.5 * des / 0.6745)
}
acotar <- function(x, lim) pmax(unname(lim["inf"]), pmin(unname(lim["sup"]), x))
s <- fread("datos/sensores_simulados.csv", na.strings = "NA", colClasses = c(fecha_hora = "character"))
stopifnot(all(c("fecha_hora", vars) %in% names(s)))
instante <- as.POSIXct(s$fecha_hora, tz = "America/Guayaquil")
stopifnot(!anyNA(instante), !anyDuplicated(instante), all(diff(as.numeric(instante)) == 60))
s[, hora := as.integer(substr(fecha_hora, 12, 13))]
s[, noche := as.integer(hora < 6 | hora >= 21)]
minuto <- s$hora * 60 + as.integer(substr(s$fecha_hora, 15, 16))
s[, seno := sin(2 * pi * minuto / 1440)]
s[, coseno := cos(2 * pi * minuto / 1440)]
aux <- c("seno", "coseno", "noche")
cols <- c(vars, aux)
# Auditoría sobre la base original, antes de aplicar topes o imputar.
audit <- as.data.table(naniar::miss_var_summary(s[, c("fecha_hora", vars), with = FALSE]))
save_tab(audit, "B1_faltantes")
set.seed(3101)
mapa <- as.data.frame(s[sample(.N, 1000), ..vars])
mapa <- mapa[do.call(order, as.data.frame(is.na(mapa))), , drop = FALSE]
names(mapa) <- c("Temperatura", "Humedad", "PM2.5", "CO2")
save_fig(naniar::vis_miss(mapa, show_perc = FALSE, show_perc_col = FALSE) +
 labs(x = NULL, y = "Filas de la muestra") +
 scale_fill_manual(name = NULL, values = c("TRUE" = "#593885", "FALSE" = "#E9E5EE"),
                   breaks = c("TRUE","FALSE"), labels = c("Faltante","Observado")) +
 theme(legend.position = "bottom"), "B1_mapa_sensores", 3.0)
tasas <- s[, .(minutos = .N, ausentes = sum(is.na(PM2_5)), porcentaje = 100 * mean(is.na(PM2_5))), by = hora][order(hora)]
save_tab(tasas, "B2_ausencia_por_hora")
save_fig(ggplot(tasas, aes(hora, porcentaje)) +
 annotate("rect", xmin = -0.5, xmax = 5.5, ymin = -Inf, ymax = Inf, fill = "#EEEAF4") +
 annotate("rect", xmin = 20.5, xmax = 23.5, ymin = -Inf, ymax = Inf, fill = "#EEEAF4") +
 geom_line(colour = "#4C3372", linewidth = 0.9) + geom_point(colour = "#4C3372", size = 2.3) +
 scale_x_continuous(breaks = c(0,3,6,9,12,15,18,21,23)) +
 scale_y_continuous(limits = c(0, NA), labels = function(x) paste0(x, "%")) +
 labs(x = "Hora local de Ecuador continental", y = "Lecturas PM2.5 ausentes"), "B2_ausencia_horaria", 2.8)
turnos <- s[, .(minutos = .N, faltantes = sum(is.na(PM2_5)),
                pct = 100 * mean(is.na(PM2_5))), by = noche][order(noche)]
save_tab(turnos, "B2_turnos")
# Little sobre una observación aleatoria por hora para reducir la redundancia temporal.
set.seed(3102)
por_hora <- s[, .(fila = .I[sample.int(.N, 1L)]), by = .(bloque = substr(fecha_hora, 1, 13))]
test_data <- s[por_hora$fila, ..vars]
informativas <- rowSums(!is.na(test_data)) > 0
little <- as.data.table(naniar::mcar_test(as.data.frame(test_data[informativas])))
little[, n := sum(informativas)]
# La cola superior directa evita la cancelación de 1 - F(x) cuando p es minúsculo.
little[, p.value := pchisq(statistic, df, lower.tail = FALSE)]
save_tab(little, "B2_Little")
# Contraste complementario por día: diferencias emparejadas de tasas noche-día.
pares <- s[, .(pct = 100 * mean(is.na(PM2_5))), by = .(dia = substr(fecha_hora, 1, 10), noche)]
pares <- dcast(pares, dia ~ noche, value.var = "pct")
setnames(pares, c("0", "1"), c("dia_pct", "noche_pct"))
pares[, diferencia := noche_pct - dia_pct]
save_tab(pares, "B2_pares_diarios")
prueba <- binom.test(sum(pares$diferencia > 0), sum(pares$diferencia != 0), p = 0.5)
save_tab(data.table(dias = nrow(pares), dias_positivos = sum(pares$diferencia > 0),
                    diferencia_mediana_pp = median(pares$diferencia), p = prueba$p.value), "B2_signos")
# Tratamiento robusto. Las filas con PM2.5 faltante se conservan en ambos escenarios.
lim <- mad_lim(s$PM2_5)
z <- 0.6745 * (s$PM2_5 - lim["mediana"]) / lim["mad"]
marcada <- !is.na(z) & abs(z) > 3.5
pm_w <- acotar(s$PM2_5, lim)
resumen <- function(nombre, x) data.table(tratamiento = nombre, filas = length(x),
 validas = sum(!is.na(x)), faltantes = sum(is.na(x)), media = mean(x, na.rm = TRUE),
 mediana = median(x, na.rm = TRUE), minimo = min(x, na.rm = TRUE), maximo = max(x, na.rm = TRUE))
centros <- rbind(resumen("Original", s$PM2_5), resumen("Eliminación", s$PM2_5[!marcada]),
                 resumen("Winsorización", pm_w))
save_tab(centros, "B3_tendencia_PM")
save_tab(data.table(mediana = lim[1], MAD = lim[2], inferior = lim[3], superior = lim[4],
 atipicos = sum(marcada), altos = sum(z > 3.5, na.rm = TRUE), bajos = sum(z < -3.5, na.rm = TRUE),
 pct_observadas = 100 * sum(marcada) / sum(!is.na(z))), "B3_umbrales")
save_tab(data.table(fecha_hora = s$fecha_hora[marcada], PM_original = s$PM2_5[marcada],
 z_modificado = z[marcada], PM_winsor = pm_w[marcada]), "B3_atipicos_identificados")
largo <- melt(centros, id.vars = "tratamiento", measure.vars = c("media","mediana"))
largo[, tratamiento := factor(tratamiento, levels = c("Winsorización","Eliminación","Original"))]
save_fig(ggplot(largo, aes(value, tratamiento, colour = variable, shape = variable)) +
 geom_line(aes(group = tratamiento), colour = "#CFC5D9", linewidth = 1) +
 geom_point(size = 3.1) + scale_colour_manual(values = c("#592681","#B9500E"), labels = c("Media","Mediana")) +
 scale_shape_manual(values = c(16,17), labels = c("Media","Mediana")) +
 labs(x = "PM2.5 (µg/m³)", y = NULL), "B3_tendencia", 2.8)
# Imputación operacional a escala completa. Cinco cadenas, cinco iteraciones, cinco donantes.
ajustar <- function(base, semilla) {
 met <- setNames(ifelse(names(base) %in% vars, "pmm", ""), names(base))
 mice::mice(as.data.frame(base), m = 5, maxit = 5, method = met, donors = 5,
            seed = semilla, printFlag = FALSE)
}
modelo_full <- copy(s[, ..cols])
modelo_full[, PM2_5 := pm_w]
full_fit <- ajustar(modelo_full, 3201)
full_1 <- as.data.table(mice::complete(full_fit, 1))
stopifnot(!anyNA(full_1[, ..vars]))
entrega <- data.table(fecha_hora = s$fecha_hora, PM_atipico = marcada)
for (v in vars) {
 entrega[, (paste0(v, "_imputado")) := is.na(s[[v]])]
 entrega[, (v) := full_1[[v]]]
 stopifnot(isTRUE(all.equal(full_1[[v]][!is.na(modelo_full[[v]])], na.omit(modelo_full[[v]]), check.attributes = FALSE)))
}
fwrite(entrega, "datos/sensores_tratados_MICE1.csv", na = "NA")
# Se guardan los donantes de las cinco cadenas para cada celda ausente.
deltas <- rbindlist(lapply(vars, function(v) {
 a <- as.data.table(full_fit$imp[[v]])
 setnames(a, names(a), paste0("cadena", seq_len(ncol(a))))
 cbind(data.table(fecha_hora = s$fecha_hora[as.integer(rownames(full_fit$imp[[v]]))],
                  variable = v), a)
}))
save_tab(deltas, "B4_cinco_imputaciones")
trace <- as.data.table(as.data.frame.table(full_fit$chainMean, responseName = "media"))
setnames(trace, c("variable", "iteracion", "cadena", "media"))
trace <- trace[as.character(variable) %in% vars]
save_tab(trace, "B4_trazas_MICE")
# Validación independiente. El cálculo de los límites, las medianas y los donantes
# utiliza únicamente los valores que quedan visibles después del enmascaramiento.
set.seed(3301)
idx <- sort(sample.int(nrow(s), 5000))
original <- s[idx, ..cols]
oculta <- copy(original)
mascara <- lapply(vars, function(v) {
 candidatos <- which(!is.na(original[[v]]))
 sample(candidatos, floor(0.10 * length(candidatos)))
})
names(mascara) <- vars
for (v in vars) set(oculta, i = mascara[[v]], j = v, value = NA_real_)
lim_val <- mad_lim(oculta$PM2_5)
oculta[, PM2_5 := acotar(PM2_5, lim_val)]
truth <- copy(original)
truth[, PM2_5 := acotar(PM2_5, lim_val)]
set.seed(3302)
knn <- VIM::kNN(as.data.frame(oculta), variable = vars, dist_var = cols, k = 5,
                 useImputedDist = FALSE, imp_var = FALSE)
fit <- ajustar(oculta, 3303)
cadenas <- lapply(1:5, function(j) mice::complete(fit, j))
pred <- rbindlist(lapply(vars, function(v) {
 ii <- mascara[[v]]
 m <- sapply(cadenas, function(tab) tab[[v]][ii])
 registro <- data.table(fecha_hora = s$fecha_hora[idx[ii]], variable = v, original = original[[v]][ii],
              objetivo = truth[[v]][ii], mediana = median(oculta[[v]], na.rm = TRUE),
              knn = knn[[v]][ii], mice_media = rowMeans(m))
 cbind(registro, as.data.table(m) |> setNames(paste0("mice_", 1:5)))
}))
stopifnot(!anyNA(pred), !anyDuplicated(pred[, .(fecha_hora, variable)]))
save_tab(pred, "B5_predicciones_reserva")
rmse <- function(y, p) sqrt(mean((y - p)^2))
errores <- pred[, .(n_reserva = .N, mediana = rmse(objetivo, mediana),
 kNN = rmse(objetivo, knn), MICE = rmse(objetivo, mice_media),
 MICE_una = rmse(objetivo, mice_1)), by = variable]
save_tab(errores, "B5_RMSE")
contraste <- pred[variable == "PM2_5", .(n = .N, n_acotados = sum(original != objetivo),
 inferior_visible = lim_val[3], superior_visible = lim_val[4],
 rmse_mice_PM_bruto = rmse(original, mice_media), rmse_mice_PM_acotado = rmse(objetivo, mice_media))]
save_tab(contraste, "B5_PM_crudo")
el <- melt(errores, id.vars = "variable", measure.vars = c("mediana","kNN","MICE"),
 variable.name = "metodo", value.name = "RMSE")
el[, variable := factor(nom[variable], levels = unname(nom))]
el[, metodo := factor(metodo, levels = c("mediana","kNN","MICE"), labels = c("Mediana","k-NN","MICE"))]
save_fig(ggplot(el, aes(metodo, RMSE, fill = metodo)) + geom_col(width = 0.60) +
 geom_text(aes(label = formatC(RMSE, format = "f", digits = 2, decimal.mark = ",")), vjust = -0.35, size = 3.5) +
 facet_wrap(~variable, scales = "free_y", ncol = 2) +
 scale_y_continuous(expand = expansion(mult = c(0, 0.24))) +
 scale_fill_manual(values = c("#A4A4B0", "#F39247", "#56377E")) +
 guides(fill = "none") + labs(x = NULL, y = "RMSE"), "B5_RMSE", 3.9)
for (x in list(audit, little, turnos, centros, errores, contraste)) print(x)
writeLines(capture.output(sessionInfo()), "resultados/sesion_R.txt")
