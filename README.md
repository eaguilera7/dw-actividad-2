# Tratamiento de datos atípicos y faltantes en R

**Emilio Aguilera · Universidad Indoamérica · Ciencia de Datos**

¿Cómo cambia la media de PM2.5 al tratar los picos de un sensor? ¿Qué método recupera mejor una lectura perdida? Esta actividad compara la eliminación de filas con la winsorización y evalúa dos métodos de imputación, k-NN y MICE, sobre mediciones cuyo valor se conoce.

[Informe técnico en PDF](Informe_Emilio_Aguilera.pdf) · [Informe editable en Word](Informe_Emilio_Aguilera.docx)

## Datos y ejercicios

| Parte | Origen de los datos | Análisis |
|---|---|---|
| A. Laboratorio | 100.000 registros simulados de edad, ingresos y puntaje crediticio según la guía de clase. | Auditoría de faltantes, detección de ingresos extremos mediante el rango intercuartílico e imputación en una muestra de 2.000 filas. |
| B. Caso de Tungurahua | 100.800 registros **simulados en R** para representar 70 días de medición por minuto. La guía describe el escenario y el generador reproduce las lecturas con la semilla `20261210`. | Análisis de ausencias por horario, prueba de Little, detección de atípicos en PM2.5 mediante la mediana y la MAD, y comparación de métodos de imputación. |

La serie registra temperatura (°C), humedad relativa (%), PM2.5 (µg/m³) y CO₂ (ppm). El generador introduce picos artificiales y pérdidas de transmisión para evaluar cómo responde cada método. [Código de la simulación](codigo/00_generar_sensores.R)

## Ejecutar la actividad

1. Descarga o clona el repositorio y abre `ejecutar.R` en RStudio.
2. Selecciona **Session → Set Working Directory → To Source File Location**. Así R encontrará las carpetas `codigo/` y `datos/`.
3. Si es la primera ejecución, instala los paquetes desde la consola de R.

```r
install.packages(c("data.table", "naniar", "VIM", "mice", "ggplot2"))
```

Ejecuta ambas partes con un solo comando:

```r
source("ejecutar.R", encoding = "UTF-8")
```

Desde una terminal abierta en la raíz del repositorio, el comando equivalente es `Rscript ejecutar.R`. El script principal lee el CSV de sensores incluido y lo regenera si falta. Para ejecutar solo una parte, utiliza la línea correspondiente.

```r
source("codigo/01_laboratorio.R", encoding = "UTF-8")  # Ingresos y puntaje crediticio
source("codigo/02_sensores.R", encoding = "UTF-8")     # Caso de sensores
```

## Resultados del caso de sensores

- **Ausencias.** Faltaron 11.108 lecturas de PM2.5 (11,02 %). La tasa fue del 23,71 % durante la noche y del 3,40 % el resto del día. La prueba de Little rechazó la hipótesis de ausencia completamente aleatoria (MCAR). La diferencia por horario es compatible con el mecanismo MAR utilizado en la simulación.
- **Atípicos.** El Z-score modificado marcó 1.089 lecturas de PM2.5. Eliminar sus filas dejó 99.711 minutos. La winsorización conservó los 100.800, redujo la media de 18,62 a 16,73 µg/m³ y mantuvo la mediana en 16,63 µg/m³.
- **Imputación.** Se ocultaron 1.869 valores conocidos en una muestra de 5.000 minutos. Se comparó cada predicción con el valor reservado mediante la raíz del error cuadrático medio (RMSE). MICE con emparejamiento por media predictiva obtuvo el menor error en temperatura y humedad. k-NN obtuvo el menor error en PM2.5 y CO₂. Para PM2.5, la comparación principal utiliza los valores acotados con los límites aprendidos de la muestra visible.

![Error de imputación por variable. Las barras comparan la mediana, k-NN y MICE. Una barra más baja indica menor RMSE dentro de cada panel.](figuras/B5_RMSE.png)

## Consultar las tablas en RStudio

Cada CSV de `resultados/` guarda una etapa del análisis. Los nombres que comienzan con `A` corresponden al laboratorio y los que comienzan con `B` al caso de sensores. Estos comandos abren tres resultados como tablas en RStudio:

```r
View(read.csv("resultados/B1_faltantes.csv"))     # Ausencias por variable
View(read.csv("resultados/B3_tendencia_PM.csv"))  # Media y mediana de PM2.5
View(read.csv("resultados/B5_RMSE.csv"))          # Error de cada método
```

| Recurso | Qué contiene |
|---|---|
| [Datos de entrada](datos/sensores_simulados.csv) | Serie simulada con sus valores originales y ausencias (`NA`). |
| [Datos tratados](datos/sensores_tratados_MICE1.csv) | Primera realización de MICE, con indicadores de celdas imputadas y de PM2.5 atípico. |
| [Figuras](figuras/) y [capturas de consola](capturas/) | Mapas de ausencias, comparaciones gráficas y salidas de la ejecución documentada. |
| [Versiones de R y paquetes](resultados/sesion_R.txt) | Entorno utilizado para producir los resultados del informe. |
