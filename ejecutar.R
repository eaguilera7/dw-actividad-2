# Abrir la carpeta descomprimida como directorio de trabajo en R o RStudio.
necesarios <- c("data.table", "naniar", "VIM", "mice", "ggplot2")
faltan <- necesarios[!vapply(necesarios, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan)) stop("Instale primero: ", paste(faltan, collapse = ", "))
if (!file.exists("datos/sensores_simulados.csv")) source("codigo/00_generar_sensores.R", encoding = "UTF-8")
source("codigo/01_laboratorio.R", encoding = "UTF-8", local = new.env())
source("codigo/02_sensores.R", encoding = "UTF-8", local = new.env())
