# Corre la sintesis completa en orden
# La codificacion es manual. Entre el paso 2 y el paso 3 dos personas llenan sus hojas siguiendo sintesis/libro_codigos.md
# Correr desde la raiz del repositorio en una sesion limpia: source("sintesis/00_correr_todo.R")
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

correr <- function(archivo) {
  cat("\n==========", archivo, "==========\n")
  source(file.path("sintesis", archivo), local = new.env())
}

correr("01_inventario.R")
correr("02_borrador_codificacion.R")

hojas_listas <- all(sapply(c("A", "B"), function(persona) {
  hoja <- read.csv(file.path("sintesis", paste0("codificacion_codificador_", persona, ".csv")), colClasses = "character")
  all(tolower(trimws(hoja$revisado)) == "si")
}))
if (!hojas_listas) {
  stop("Las hojas de codificacion no estan completas. Cuando las dos personas terminen, vuelve a correr este script", call. = FALSE)
}

correr("03_acuerdo_codificacion.R")
if (!file.exists(file.path("sintesis", "codificacion.csv"))) {
  stop("Quedan desacuerdos sin resolver en sintesis/desacuerdos_codificacion.csv", call. = FALSE)
}

correr("04_efectos.R")
correr("05_metaanalisis.R")
correr("06_multiverso.R")
correr("07_figuras_tablas.R")

writeLines(capture.output(sessionInfo()), file.path("sintesis", "sessionInfo.txt"))
