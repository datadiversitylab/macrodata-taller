# Paso 3. Acuerdo entre las dos personas que codifican y codificacion final
# Requiere las dos hojas completas: sintesis/codificacion_codificador_A.csv y _B.csv
# Correr desde la raiz del repositorio: source("sintesis/03_acuerdo_codificacion.R")
# Salidas: sintesis/acuerdo_codificacion.csv, sintesis/desacuerdos_codificacion.csv y, cuando no queden desacuerdos sin resolver, sintesis/codificacion.csv
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

raiz <- normalizePath(".")
source(file.path(raiz, "sintesis", "categorias.R"))

columnas <- c(names(categorias), "errores")


# --- Lectura y validacion -----------------------------------------------------

# Ordena y deduplica los codigos de error para que "E2|E1" y "E1|E2" cuenten igual
normalizar_errores <- function(x) {
  sapply(x, function(valor) {
    codigos <- sort(unique(trimws(strsplit(valor, "|", fixed = TRUE)[[1]])))
    codigos <- codigos[codigos != "" & codigos != "ninguno"]
    if (length(codigos) == 0) "ninguno" else paste(codigos, collapse = "|")
  }, USE.NAMES = FALSE)
}

leer_hoja <- function(persona) {
  ruta <- file.path(raiz, "sintesis", paste0("codificacion_codificador_", persona, ".csv"))
  if (!file.exists(ruta)) stop("No existe ", basename(ruta), ". Corre primero 02_borrador_codificacion.R")
  hoja <- read.csv(ruta, colClasses = "character", na.strings = character(0), check.names = FALSE)
  for (columna in c(columnas, "revisado")) hoja[[columna]] <- trimws(hoja[[columna]])
  hoja$errores <- normalizar_errores(hoja$errores)
  hoja[order(hoja$carpeta), ]
}

validar <- function(hoja, persona) {
  problemas <- character(0)
  pendientes <- hoja$carpeta[tolower(hoja$revisado) != "si"]
  if (length(pendientes) > 0) problemas <- c(problemas, paste0("filas sin revisar: ", paste(pendientes, collapse = ", ")))
  for (columna in names(categorias)) {
    malas <- which(!hoja[[columna]] %in% categorias[[columna]])
    for (i in malas) problemas <- c(problemas, paste0(hoja$carpeta[i], ", ", columna, " = '", hoja[[columna]][i], "' no es un valor permitido"))
  }
  for (i in seq_len(nrow(hoja))) {
    codigos <- strsplit(hoja$errores[i], "|", fixed = TRUE)[[1]]
    malos <- setdiff(codigos, c(codigos_error, "ninguno"))
    if (length(malos) > 0) problemas <- c(problemas, paste0(hoja$carpeta[i], ", errores con codigos no permitidos: ", paste(malos, collapse = ", ")))
  }
  if (length(problemas) > 0) {
    cat("\nProblemas en la hoja", persona, "\n")
    cat(paste0("  - ", problemas, collapse = "\n"), "\n")
  }
  length(problemas) == 0
}

hoja_a <- leer_hoja("A")
hoja_b <- leer_hoja("B")
if (!identical(hoja_a$carpeta, hoja_b$carpeta)) stop("Las dos hojas no tienen las mismas carpetas")
if (!(validar(hoja_a, "A") & validar(hoja_b, "B"))) stop("Corrige las hojas antes de calcular el acuerdo")


# --- Acuerdo ------------------------------------------------------------------

# Alfa de Krippendorff para datos nominales con dos personas y sin datos faltantes
alfa_nominal <- function(a, b) {
  valores <- c(a, b)
  n <- length(valores)
  if (length(unique(valores)) == 1) return(NA)
  desacuerdos <- sum(a != b)
  conteos <- table(valores)
  1 - (n - 1) * 2 * desacuerdos / (n^2 - sum(conteos^2))
}

acuerdo <- data.frame(variable = character(0), alfa = numeric(0), acuerdo_porcentual = numeric(0), equipos = integer(0))
agregar <- function(variable, a, b) {
  acuerdo[nrow(acuerdo) + 1, ] <<- list(variable, alfa_nominal(a, b), 100 * mean(a == b), length(a))
}

for (columna in names(categorias)) agregar(columna, hoja_a[[columna]], hoja_b[[columna]])

# Cada codigo de error se evalua como presente o ausente
tiene <- function(errores, codigo) sapply(strsplit(errores, "|", fixed = TRUE), function(x) codigo %in% x)
for (codigo in codigos_error) agregar(paste0("error ", codigo), tiene(hoja_a$errores, codigo), tiene(hoja_b$errores, codigo))

write.csv(acuerdo, file.path(raiz, "sintesis", "acuerdo_codificacion.csv"), row.names = FALSE)


# --- Desacuerdos --------------------------------------------------------------

desacuerdos <- do.call(rbind, lapply(columnas, function(columna) {
  distintos <- which(hoja_a[[columna]] != hoja_b[[columna]])
  if (length(distintos) == 0) return(NULL)
  data.frame(carpeta = hoja_a$carpeta[distintos], columna = columna,
             codificador_A = hoja_a[[columna]][distintos], codificador_B = hoja_b[[columna]][distintos],
             resolucion = "", justificacion = "", stringsAsFactors = FALSE)
}))
if (is.null(desacuerdos)) {
  desacuerdos <- data.frame(carpeta = character(0), columna = character(0), codificador_A = character(0),
                            codificador_B = character(0), resolucion = character(0), justificacion = character(0))
}

# Conservamos las resoluciones ya escritas si el desacuerdo sigue siendo el mismo
ruta_desacuerdos <- file.path(raiz, "sintesis", "desacuerdos_codificacion.csv")
if (file.exists(ruta_desacuerdos) && nrow(desacuerdos) > 0) {
  previos <- read.csv(ruta_desacuerdos, colClasses = "character", na.strings = character(0))
  clave <- function(x) paste(x$carpeta, x$columna, x$codificador_A, x$codificador_B, sep = "\r")
  posicion <- match(clave(desacuerdos), clave(previos))
  conocidos <- !is.na(posicion)
  desacuerdos$resolucion[conocidos] <- trimws(previos$resolucion[posicion[conocidos]])
  desacuerdos$justificacion[conocidos] <- previos$justificacion[posicion[conocidos]]
}
write.csv(desacuerdos, ruta_desacuerdos, row.names = FALSE)


# --- Codificacion final -------------------------------------------------------

final <- hoja_a[c("carpeta", columnas)]
sin_resolver <- character(0)
for (i in seq_len(nrow(desacuerdos))) {
  d <- desacuerdos[i, ]
  valor <- if (d$columna == "errores") normalizar_errores(d$resolucion) else d$resolucion
  permitido <- if (d$columna == "errores") {
    d$resolucion != "" && all(strsplit(valor, "|", fixed = TRUE)[[1]] %in% c(codigos_error, "ninguno"))
  } else {
    valor %in% categorias[[d$columna]]
  }
  if (!permitido) {
    sin_resolver <- c(sin_resolver, paste0(d$carpeta, ", ", d$columna))
  } else {
    final[final$carpeta == d$carpeta, d$columna] <- valor
  }
}

cat("\nAcuerdo entre las dos personas\n")
print(acuerdo, row.names = FALSE, digits = 3)

if (length(sin_resolver) > 0) {
  cat("\nQuedan ", length(sin_resolver), " desacuerdos sin resolver o con un valor no permitido. ",
      "Escribe la resolucion y su justificacion en sintesis/desacuerdos_codificacion.csv y vuelve a correr este script\n", sep = "")
  cat(paste0("  - ", sin_resolver, collapse = "\n"), "\n")
} else {
  write.csv(final, file.path(raiz, "sintesis", "codificacion.csv"), row.names = FALSE)
  cat("\ncodificacion.csv listo para", nrow(final), "equipos\n")
}
