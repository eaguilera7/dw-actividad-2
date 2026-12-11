# Parte A de la guía, con semilla y muestreo explícitos.
library(data.table)
library(ggplot2)
dir.create("resultados", showWarnings = FALSE)
dir.create("figuras", showWarnings = FALSE)
set.seed(42)
n <- 100000L
df_lab <- data.table(ID = 1:n,
 Edad = sample(c(18:65, NA), n, TRUE, c(rep(0.98 / 48, 48), 0.02)),
 Ingresos = sample(c(seq(450, 5000, 50), NA), n, TRUE, c(rep(0.95 / 92, 92), 0.05)),
 Score_Credito = sample(c(300:850, NA), n, TRUE, c(rep(0.90 / 551, 551), 0.10)))
auditoria_lab <- naniar::miss_var_summary(df_lab)
fwrite(auditoria_lab, "resultados/A1_faltantes.csv")
lab_vis <- as.data.frame(df_lab[sample(.N, 1000)])
lab_vis <- lab_vis[do.call(order, as.data.frame(is.na(lab_vis))), , drop = FALSE]
mapa_lab <- naniar::vis_miss(lab_vis, show_perc = FALSE, show_perc_col = FALSE) +
 scale_fill_manual(name = NULL, values = c("TRUE" = "#593885", "FALSE" = "#E9E5EE"),
                   breaks = c("TRUE", "FALSE"), labels = c("Faltante", "Observado")) +
 theme(legend.position = "bottom") +
 labs(x = NULL, y = "Filas de la muestra") + theme(text = element_text(size = 12))
ggsave("figuras/A1_mapa_ingresos.png", mapa_lab, width = 7, height = 3.35, dpi = 190, bg = "white")
filas <- sample.int(n, 50)
df_lab[filas, Ingresos := Ingresos * 100]
q <- quantile(df_lab$Ingresos, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
lim <- q + c(-1.5, 1.5) * diff(q)
df_lab[, Ingresos_Clean := pmax(lim[1], pmin(lim[2], Ingresos))]
atipicos <- df_lab[!is.na(Ingresos) & Ingresos != Ingresos_Clean, .N]
resumen_lab <- data.table(seleccionados = length(filas), marcados = atipicos,
 inferior = lim[1], superior = lim[2], minimo = min(df_lab$Ingresos_Clean, na.rm = TRUE),
 q1 = q[1], mediana = median(df_lab$Ingresos_Clean, na.rm = TRUE),
 media = mean(df_lab$Ingresos_Clean, na.rm = TRUE), q3 = q[2],
 maximo = max(df_lab$Ingresos_Clean, na.rm = TRUE))
fwrite(resumen_lab, "resultados/A2_IQR.csv")
muestra <- as.data.frame(df_lab[sample(.N, 2000), .(Edad, Ingresos_Clean, Score_Credito)])
set.seed(123)
vecinos <- VIM::kNN(muestra, variable = c("Ingresos_Clean", "Score_Credito"),
 k = 5, imp_var = FALSE, useImputedDist = FALSE)
ajuste <- mice::mice(muestra, method = "pmm", m = 1, maxit = 5, seed = 123, printFlag = FALSE)
cadena <- mice::complete(ajuste)
res_imp <- rbindlist(lapply(c("Ingresos_Clean", "Score_Credito"), function(v)
 data.table(variable = v, n = nrow(muestra), faltantes_antes = sum(is.na(muestra[[v]])),
            media_observada = mean(muestra[[v]], na.rm = TRUE),
            media_knn = mean(vecinos[[v]]), media_mice = mean(cadena[[v]]),
            faltantes_knn = sum(is.na(vecinos[[v]])), faltantes_mice = sum(is.na(cadena[[v]])))))
fwrite(res_imp, "resultados/A3_imputacion.csv")
print(auditoria_lab)
print(resumen_lab)
print(res_imp)
