# Paso 4. Tamanos del efecto y rutas de decision
# Convierte el resultado de cada equipo incluido a Zr y agrupa en una misma ruta a los equipos que llegaron al mismo resultado
# Requiere sintesis/efectos_reanalisis.csv. Usa sintesis/codificacion.csv si ya existe
# Correr desde la raiz del repositorio: source("sintesis/04_efectos.R")
# Salida: sintesis/efectos.csv
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

tolerancia_se <- 0.01   # La misma del plan: dos equipos comparten ruta si su Zr difiere en menos del 1% de su error estandar

raiz <- normalizePath(".")
efectos <- read.csv(file.path(raiz, "sintesis", "efectos_reanalisis.csv"), stringsAsFactors = FALSE)
if (nrow(efectos) == 0) stop("No hay equipos incluidos en efectos_reanalisis.csv")


# --- Zr -----------------------------------------------------------------------

# r con el signo de t, a partir de t y los grados de libertad del modelo (Gould et al. 2025)
efectos$r <- sign(efectos$t) * sqrt(efectos$t^2 / (efectos$t^2 + efectos$gl))
efectos$zr <- atanh(efectos$r)
efectos$vi <- 1 / (efectos$n - 3)


# --- Rutas de decision --------------------------------------------------------

# Zr no depende de las unidades, asi que un equipo que reporto por metro y otro por kilometro con las mismas decisiones caen en la misma ruta
efectos <- efectos[order(efectos$zr), ]
efectos$ruta <- NA
ruta <- 0
for (i in seq_len(nrow(efectos))) {
  mismo <- i > 1 && abs(efectos$zr[i] - efectos$zr[i - 1]) < tolerancia_se * sqrt(efectos$vi[i])
  if (!mismo) ruta <- ruta + 1
  efectos$ruta[i] <- sprintf("R%02d", ruta)
}

# Codigos para figuras, ordenados por Zr para que no sigan el orden de las carpetas
efectos$codigo <- sprintf("T%02d", seq_len(nrow(efectos)))


# --- Codificacion -------------------------------------------------------------

ruta_codificacion <- file.path(raiz, "sintesis", "codificacion.csv")
if (file.exists(ruta_codificacion)) {
  codificacion <- read.csv(ruta_codificacion, colClasses = "character", na.strings = character(0), check.names = FALSE)
  faltan <- setdiff(efectos$carpeta, codificacion$carpeta)
  if (length(faltan) > 0) warning("Equipos incluidos sin codificacion: ", paste(faltan, collapse = ", "))
  efectos <- merge(efectos, codificacion, by = "carpeta", all.x = TRUE, sort = FALSE)
  efectos$con_errores <- !is.na(efectos$errores) & efectos$errores != "ninguno"
} else {
  cat("Todavia no existe codificacion.csv. efectos.csv queda sin decisiones codificadas\n")
}

efectos <- efectos[order(efectos$zr), ]
write.csv(efectos, file.path(raiz, "sintesis", "efectos.csv"), row.names = FALSE)

cat(nrow(efectos), "equipos en", length(unique(efectos$ruta)), "rutas de decision y", length(unique(efectos$taller)), "talleres\n")
compartidas <- table(efectos$ruta)
compartidas <- compartidas[compartidas > 1]
if (length(compartidas) > 0) {
  cat("Rutas con mas de un equipo:\n")
  for (r in names(compartidas)) cat("  ", r, ": ", paste(efectos$carpeta[efectos$ruta == r], collapse = ", "), "\n", sep = "")
}
