# Paso 2. Borrador de la codificacion y hojas para las dos personas que codifican
# Compara los datos que entraron al modelo de cada equipo con cada opcion posible calculada desde BIRDBASE y los arboles
# Requiere haber corrido sintesis/01_inventario.R. Las categorias siguen sintesis/libro_codigos.md
# Correr desde la raiz del repositorio: source("sintesis/02_borrador_codificacion.R")
# Salidas: sintesis/codificacion_borrador.csv y, si no existen, sintesis/codificacion_codificador_A.csv y _B.csv
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

library(ape)

umbral <- 0.95   # Fraccion minima de especies que deben coincidir para aceptar una opcion

raiz <- normalizePath(".")
inventario <- read.csv(file.path(raiz, "sintesis", "inventario_equipos.csv"), stringsAsFactors = FALSE)
a_codificar <- inventario[inventario$estado %in% c("incluido", "revisar"), ]


# --- Opciones calculadas desde BIRDBASE ---------------------------------------

datos <- read.csv(file.path(raiz, "datos", "birdbase", "birdbase.csv"), check.names = FALSE, stringsAsFactors = FALSE)
colibries <- datos[datos$`Family IOC 15.1` == "Trochilidae", ]
nombres <- gsub(" ", "_", trimws(colibries$`Latin (BirdLife > IOC > Clements>AviList)`))

numero <- function(x) suppressWarnings(as.numeric(x))
mitad <- function(a, b) (numero(a) + numero(b)) / 2
es_letra <- function(x) trimws(as.character(x)) %in% c("L", "F", "M")

# Misma conversion de la plantilla del taller
convertir <- function(x) {
  x <- trimws(as.character(x))
  equivalencias <- c(L = 250, F = 750, M = 1500)
  valor <- numero(x)
  letra <- x %in% names(equivalencias)
  valor[letra] <- equivalencias[x[letra]]
  valor
}

masas <- list(
  "Average Mass" = numero(colibries$`Average Mass`),
  "machos" = mitad(colibries$`Male MinMass`, colibries$`Male MaxMass`),
  "hembras" = mitad(colibries$`Female MinMass`, colibries$`Female MaxMass`),
  "punto medio sin sexar" = mitad(colibries$`Unsexed MinMass`, colibries$`Unsexed MaxMass`)
)

# Las dos ultimas quedan como otra en la codificacion, pero las nombramos en la evidencia
transformaciones <- list(
  "ninguna" = function(x) x,
  "log" = log,
  "raiz cuadrada" = sqrt,
  "raiz cubica" = function(x) x^(1/3),
  "log10" = log10
)

n_min <- colibries$NormMin
n_max <- colibries$NormMax
x_min <- colibries$Xmin
x_max <- colibries$Xmax

# Cada opcion de altitud con su valor convertido y que especies tienen letra en las columnas que usa
altitudes <- list(
  "NormMin" = list(valor = convertir(n_min), letra = es_letra(n_min)),
  "NormMax" = list(valor = convertir(n_max), letra = es_letra(n_max)),
  "punto medio Norm" = list(valor = (convertir(n_min) + convertir(n_max)) / 2, letra = es_letra(n_min) | es_letra(n_max)),
  "Xmin" = list(valor = convertir(x_min), letra = es_letra(x_min)),
  "Xmax" = list(valor = convertir(x_max), letra = es_letra(x_max)),
  "punto medio Xmin-Xmax" = list(valor = (convertir(x_min) + convertir(x_max)) / 2, letra = es_letra(x_min) | es_letra(x_max)),
  "Elevational Range" = list(valor = numero(colibries$`Elevational Range`), letra = es_letra(n_min) | es_letra(n_max))
)
escalas <- c(m = 1, km = 1 / 1000)


# --- Arboles de referencia ----------------------------------------------------

# Cada fuente queda como una lista de arboles. Extraemos con [[ ]] para que cada arbol conserve sus nombres de puntas
como_lista <- function(x) if (inherits(x, "multiPhylo")) lapply(seq_along(x), function(i) x[[i]]) else list(x)
fuentes <- list(
  "McGuire" = como_lista(read.tree(file.path(raiz, "datos", "arboles", "McGuire.tre"))),
  "McTavish" = como_lista(read.tree(file.path(raiz, "datos", "arboles", "McTavish.tre"))),
  "Jetz-Hackett" = como_lista(read.tree(file.path(raiz, "datos", "arboles", "Jetz_hackett.tre"))),
  "Jetz-Ericson" = como_lista(read.tree(file.path(raiz, "datos", "arboles", "Jetz_ericson.tre")))
)


# --- Funciones de comparacion -------------------------------------------------

coincide <- function(a, b) {
  iguales <- abs(a - b) <= 1e-6 * pmax(1, abs(b))
  iguales[is.na(iguales)] <- FALSE
  iguales
}

# Longitud total del arbol de referencia podado a las puntas del arbol del equipo
longitud_podada <- function(referencia, puntas) {
  podado <- drop.tip(referencia, setdiff(referencia$tip.label, puntas))
  if (is.null(podado$edge.length)) return(NA)
  sum(podado$edge.length)
}

identificar_masa <- function(entrada, indice) {
  validos <- !is.na(indice)
  mejor <- list(fraccion = 0)
  for (m in names(masas)) for (f in names(transformaciones)) {
    candidato <- suppressWarnings(transformaciones[[f]](masas[[m]][indice[validos]]))
    fraccion <- mean(coincide(entrada$respuesta[validos], candidato))
    if (fraccion > mejor$fraccion) mejor <- list(masa = m, transformacion = f, fraccion = fraccion)
  }
  comparadas <- sum(validos)
  if (mejor$fraccion < umbral) {
    return(list(masa = "otra", transformacion = "otra",
                evidencia = paste0("la respuesta no coincide con ninguna combinacion de masa y transformacion (mejor: ",
                                   mejor$masa, ", ", mejor$transformacion, ", ", round(100 * mejor$fraccion), "% de ", comparadas, " especies)")))
  }
  transformacion <- if (mejor$transformacion %in% c("raiz cubica", "log10")) "otra" else mejor$transformacion
  list(masa = mejor$masa, transformacion = transformacion,
       evidencia = paste0("respuesta = ", mejor$transformacion, "(", mejor$masa, ") en ",
                          round(100 * mejor$fraccion), "% de ", comparadas, " especies"))
}

identificar_altitud <- function(entrada, indice) {
  validos <- !is.na(indice)
  mejor <- list(fraccion = 0)
  for (a in names(altitudes)) for (u in names(escalas)) {
    sin_letra <- validos & !altitudes[[a]]$letra[indice]
    sin_letra[is.na(sin_letra)] <- FALSE
    if (sum(sin_letra) == 0) next
    candidato <- altitudes[[a]]$valor[indice[sin_letra]] * escalas[[u]]
    fraccion <- mean(coincide(entrada$predictor[sin_letra], candidato))
    if (fraccion > mejor$fraccion) mejor <- list(altitud = a, unidad = u, fraccion = fraccion, comparadas = sum(sin_letra))
  }
  if (mejor$fraccion < umbral) {
    return(list(altitud = "otra", unidad = "otra", letras = "otra",
                evidencia = paste0("el predictor no coincide con ninguna opcion de altitud (mejor: ", mejor$altitud,
                                   " en ", mejor$unidad, ", ", round(100 * mejor$fraccion), "%)")))
  }

  # Las especies con letra en las columnas elegidas deciden como se trataron L, F y M
  opcion <- altitudes[[mejor$altitud]]
  con_letra_bb <- sum(opcion$letra, na.rm = TRUE)
  con_letra <- validos & opcion$letra[indice]
  con_letra[is.na(con_letra)] <- FALSE
  if (con_letra_bb == 0) {
    letras <- "no aplica"
  } else if (sum(con_letra) == 0) {
    letras <- "descartar"
  } else {
    esperado <- opcion$valor[indice[con_letra]] * escalas[[mejor$unidad]]
    letras <- if (all(coincide(entrada$predictor[con_letra], esperado))) "punto medio" else "otra"
  }
  list(altitud = mejor$altitud, unidad = mejor$unidad, letras = letras,
       evidencia = paste0("predictor = ", mejor$altitud, " en ", mejor$unidad, " en ", round(100 * mejor$fraccion), "% de ",
                          mejor$comparadas, " especies sin letra; ", sum(con_letra), " de ", con_letra_bb,
                          " especies con letra entraron al modelo"))
}

identificar_arbol <- function(arbol) {
  if (is.null(arbol)) return(list(arbol = "otro", evidencia = "no se pudo recuperar el arbol del modelo"))
  puntas <- arbol$tip.label
  contencion <- sapply(fuentes, function(f) mean(puntas %in% f[[1]]$tip.label))
  posibles <- names(contencion)[contencion >= umbral]
  if (length(posibles) == 0) {
    return(list(arbol = "otro", evidencia = paste0("las puntas no coinciden con ninguna fuente (mejor: ",
                                                   names(which.max(contencion)), ", ", round(100 * max(contencion)), "%)")))
  }
  longitud <- if (is.null(arbol$edge.length)) NA else sum(arbol$edge.length)
  for (f in posibles) {
    referencias <- sapply(fuentes[[f]], longitud_podada, puntas = puntas)
    exacto <- which(abs(referencias - longitud) <= 1e-4 * longitud)
    if (length(exacto) > 0) {
      detalle <- if (length(fuentes[[f]]) > 1) paste0(", arbol ", exacto[1], " de ", length(fuentes[[f]])) else ""
      return(list(arbol = f, evidencia = paste0("arbol = ", f, detalle, ", puntas y longitudes coinciden")))
    }
  }
  f <- names(which.max(contencion[posibles]))
  list(arbol = f, evidencia = paste0("arbol = ", f, " por las puntas, pero las longitudes de rama no coinciden"))
}

nombre_modelo <- function(clase) {
  equivalencias <- c(corBrownian = "Browniano", corPagel = "Pagel", corMartins = "OU")
  if (clase %in% names(equivalencias)) equivalencias[[clase]] else "otro"
}


# --- Borrador por equipo ------------------------------------------------------

borrador_equipo <- function(s) {
  fila <- data.frame(carpeta = s$carpeta, arbol = "", muestra_arboles = "", masa = "", transformacion = "",
                     altitud = "", unidad_altitud = "", letras_LFM = "", modelo = "", errores = "",
                     evidencia = "", stringsAsFactors = FALSE)
  if (is.na(s$modelo_elegido)) {
    fila$evidencia <- paste("sin modelo elegido en el inventario:", s$razon)
    return(fila)
  }

  captura <- readRDS(file.path(raiz, "sintesis", "reanalisis", s$carpeta, paste0("corrida_", s$corrida_elegida, ".rds")))
  modelo <- captura$modelos[[s$modelo_elegido]]
  entrada <- modelo$entrada
  if (is.null(entrada)) {
    fila$evidencia <- "no se pudieron recuperar los datos que entraron al modelo"
    return(fila)
  }

  indice <- match(entrada$especie, nombres)
  masa <- identificar_masa(entrada, indice)
  altitud <- identificar_altitud(entrada, indice)
  arbol <- identificar_arbol(modelo$arbol)

  # Mas de un arbol distinto con la misma formula indica que el equipo uso una muestra de arboles
  mismos <- Filter(function(m) identical(m$formula, modelo$formula) && !is.null(m$arbol$edge.length), captura$modelos)
  longitudes <- unique(round(vapply(mismos, function(m) sum(m$arbol$edge.length), numeric(1)), 6))

  errores <- character(0)
  if (!is.na(s$n_entregado) && s$n_entregado != s$n) errores <- c(errores, "E2")
  if (!is.null(modelo$arbol) && !all(entrada$especie %in% modelo$arbol$tip.label)) errores <- c(errores, "E5")
  respuesta_reportada <- leer_respuesta(s$carpeta)
  # Solo se compara si identificamos la masa, porque sin ella no sabemos que transformacion se aplico
  if (!is.na(respuesta_reportada) && masa$masa != "otra") {
    dice_log <- grepl("log", respuesta_reportada, ignore.case = TRUE)
    if ((dice_log && masa$transformacion != "log") || (!dice_log && masa$transformacion == "log")) errores <- c(errores, "E1")
  }

  fila$arbol <- arbol$arbol
  fila$muestra_arboles <- if (length(longitudes) > 1) "posterior" else "uno"
  fila$masa <- masa$masa
  fila$transformacion <- masa$transformacion
  fila$altitud <- altitud$altitud
  fila$unidad_altitud <- altitud$unidad
  fila$letras_LFM <- altitud$letras
  fila$modelo <- nombre_modelo(modelo$correlacion)
  fila$errores <- if (length(errores) == 0) "ninguno" else paste(errores, collapse = "|")
  fila$evidencia <- paste(c(masa$evidencia, altitud$evidencia, arbol$evidencia,
                            paste0("modelo = ", modelo$correlacion),
                            paste0(length(longitudes), " arbol(es) distinto(s) con la misma formula")), collapse = "; ")
  fila
}

# Texto de la respuesta que reporto el equipo, solo para detectar E1
leer_respuesta <- function(carpeta) {
  archivos <- list.files(file.path(raiz, "equipos", carpeta))
  archivo <- archivos[tolower(archivos) == "resultados.csv"][1]
  if (is.na(archivo)) return(NA)
  ruta <- file.path(raiz, "equipos", carpeta, archivo)
  primera <- readLines(ruta, n = 1, warn = FALSE)
  cuenta <- function(caracter) lengths(regmatches(primera, gregexpr(caracter, primera, fixed = TRUE)))
  separador <- if (cuenta(";") > cuenta(",")) ";" else ","
  tabla <- tryCatch(read.table(ruta, header = TRUE, sep = separador, quote = "\"", fill = TRUE,
                               colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8-BOM"),
                    error = function(e) NULL)
  if (is.null(tabla)) return(NA)
  names(tabla) <- tolower(trimws(names(tabla)))
  if (!"respuesta" %in% names(tabla) || grepl("DESCRIBE AQUI", tabla$respuesta[1])) return(NA)
  tabla$respuesta[1]
}


# --- Correr -------------------------------------------------------------------

borrador <- do.call(rbind, lapply(seq_len(nrow(a_codificar)), function(i) {
  cat("Codificando", a_codificar$carpeta[i], "\n")
  borrador_equipo(a_codificar[i, ])
}))

write.csv(borrador, file.path(raiz, "sintesis", "codificacion_borrador.csv"), row.names = FALSE)

# Las hojas de cada persona parten del borrador. Nunca se sobrescriben para no perder trabajo ya hecho
hoja <- cbind(borrador, notas = "", revisado = "no")
for (persona in c("A", "B")) {
  ruta <- file.path(raiz, "sintesis", paste0("codificacion_codificador_", persona, ".csv"))
  if (file.exists(ruta)) {
    cat("Ya existe", basename(ruta), "y no se modifico\n")
  } else {
    write.csv(hoja, ruta, row.names = FALSE)
  }
}

cat("\nBorrador listo para", nrow(borrador), "equipos\n")
print(table(borrador$arbol, useNA = "ifany"))
print(table(borrador$transformacion, useNA = "ifany"))
print(table(borrador$altitud, useNA = "ifany"))
