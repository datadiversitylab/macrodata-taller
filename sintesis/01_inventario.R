# Paso 1. Inventario y reanalisis de las entregas de los equipos
# Aplica las reglas de sintesis/plan_analisis.md, seccion "Que entra y que no"
# Correr desde la raiz del repositorio: source("sintesis/01_inventario.R")
# Salidas: sintesis/inventario_equipos.csv, sintesis/efectos_reanalisis.csv, sintesis/info_inventario.txt


# --- Parametros del plan -----------------------------------------------------

tolerancia_se <- 0.01        # Reproduce si la diferencia es menor al 1% del error estandar
corridas_aleatorias <- 10    # Corridas para scripts con pasos aleatorios sin semilla
limite_segundos <- 30 * 60   # Limite de tiempo por corrida
rehacer <- FALSE             # TRUE vuelve a correr todo aunque ya existan corridas guardadas
solo <- NULL                 # Para probar con algunas carpetas, por ejemplo c("quibdo-equipo01"). NULL corre todas


# --- Rutas -------------------------------------------------------------------

raiz <- normalizePath(".")
if (!dir.exists(file.path(raiz, "equipos"))) stop("Corre este script desde la raiz del repositorio")

dir_corridas <- file.path(raiz, "sintesis", "reanalisis")
dir.create(dir_corridas, recursive = TRUE, showWarnings = FALSE)

rscript <- file.path(R.home("bin"), "Rscript")
envoltorio <- file.path(raiz, "sintesis", "correr_equipo.R")

instructores <- trimws(readLines(file.path(raiz, "sintesis", "carpetas_instructores.txt"), warn = FALSE))
instructores <- instructores[instructores != "" & !grepl("^#", instructores)]


# --- Funciones de apoyo ------------------------------------------------------

# Convierte texto a numero aceptando coma decimal
numero <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(x))))

# Busca un archivo sin importar mayusculas
buscar <- function(archivos, nombre) archivos[tolower(archivos) == tolower(nombre)][1]

# Lee resultados.csv con coma o punto y coma, con o sin BOM
leer_resultados <- function(ruta) {
  primera <- readLines(ruta, n = 1, warn = FALSE)
  cuenta <- function(caracter) lengths(regmatches(primera, gregexpr(caracter, primera, fixed = TRUE)))
  separador <- if (cuenta(";") > cuenta(",")) ";" else ","
  tabla <- tryCatch(read.table(ruta, header = TRUE, sep = separador, quote = "\"", fill = TRUE,
                               colClasses = "character", check.names = FALSE, fileEncoding = "UTF-8-BOM"),
                    error = function(e) NULL)
  if (is.null(tabla) || nrow(tabla) == 0) return(NULL)
  names(tabla) <- tolower(trimws(names(tabla)))
  list(tabla = tabla, separador = separador)
}

# Lineas de codigo sin comentarios
codigo_activo <- function(ruta) {
  codigo <- sub("#.*$", "", readLines(ruta, warn = FALSE))
  codigo[trimws(codigo) != ""]
}

# Un script es aleatorio si resuelve politomias al azar o muestrea, y no fija semilla
es_aleatorio <- function(activo) {
  azar_multi2di <- grepl("multi2di\\(", activo) & !grepl("random\\s*=\\s*FALSE", activo)
  azar_otro <- grepl("\\b(sample|runif|rnorm|rbinom)\\(", activo)
  any(azar_multi2di | azar_otro) & !any(grepl("set\\.seed\\(", activo))
}

# Nombres de carpeta que el script asigna a la variable equipo
nombres_en_script <- function(activo) {
  asignaciones <- regmatches(activo, regexpr("equipo\\s*<-\\s*\"[^\"]+\"", activo))
  unique(sub("^.*\"([^\"]+)\".*$", "\\1", asignaciones))
}

# Efecto de la altitud en un modelo con un solo predictor. Devuelve NULL si hay mas de uno
efecto_modelo <- function(modelo) {
  tabla <- modelo$tabla
  terminos <- setdiff(rownames(tabla), "(Intercept)")
  if (length(terminos) != 1) return(NULL)
  data.frame(termino = terminos,
             estimado = tabla[terminos, "Value"],
             se = tabla[terminos, "Std.Error"],
             t = tabla[terminos, "t-value"],
             n = modelo$n,
             gl = modelo$n - modelo$p,
             correlacion = modelo$correlacion,
             stringsAsFactors = FALSE)
}

# Errores que indican una falla de internet y no del equipo
falla_internet <- function(registro) {
  any(grepl("cannot open URL|Could not resolve host|Timeout was reached|cannot open the connection to|internet",
            registro, ignore.case = TRUE))
}

# Marca las fallas que vienen de el computador que corre la sintesis y no del equipo
clasificar <- function(captura, registro_ruta) {
  if (!grepl("^error", captura$estado)) return(captura)
  registro <- if (file.exists(registro_ruta)) readLines(registro_ruta, warn = FALSE) else character(0)
  if (grepl("there is no package called", captura$estado) || any(grepl("there is no package called", registro))) {
    captura$estado <- paste("entorno:", captura$estado)
  } else if (falla_internet(c(captura$estado, registro))) {
    captura$estado <- paste("infraestructura:", captura$estado)
  }
  captura
}

# Corre un script en una copia limpia del repositorio y devuelve lo capturado
correr_script <- function(carpeta, script, corrida, dir_equipo, destinos) {
  rds <- file.path(dir_equipo, paste0("corrida_", corrida, ".rds"))
  registro_ruta <- file.path(dir_equipo, paste0("corrida_", corrida, ".log"))
  if (file.exists(rds) && !rehacer) return(clasificar(readRDS(rds), registro_ruta))

  copia <- file.path(tempdir(), paste0("copia_", carpeta, "_", corrida))
  unlink(copia, recursive = TRUE)
  dir.create(copia)
  for (d in c("datos", "equipos", "scripts", "taller")) file.copy(file.path(raiz, d), copia, recursive = TRUE)

  # Si el script escribe en una carpeta con otro nombre, la creamos para que no falle por eso
  for (destino in destinos) dir.create(file.path(copia, "equipos", destino), showWarnings = FALSE)

  argumentos <- c("--vanilla", shQuote(envoltorio), shQuote(copia),
                  shQuote(file.path("equipos", carpeta, script)), shQuote(rds), corrida)

  intentar <- function() {
    salida <- suppressWarnings(system2(rscript, argumentos, stdout = TRUE, stderr = TRUE, timeout = limite_segundos))
    writeLines(salida, registro_ruta)
    list(salida = salida, status = attr(salida, "status"))
  }

  resultado <- intentar()
  if (!file.exists(rds) || grepl("^error", readRDS(rds)$estado)) {
    if (falla_internet(resultado$salida)) resultado <- intentar()
  }
  unlink(copia, recursive = TRUE)

  if (!is.null(resultado$status) && resultado$status == 124) {
    captura <- list(estado = "error: se supero el limite de tiempo", modelos = list())
    saveRDS(captura, rds)
    return(captura)
  }
  # No guardamos esta falla porque suele venir de nuestro propio codigo y no del equipo. La proxima corrida lo vuelve a intentar
  if (!file.exists(rds)) {
    return(list(estado = paste("error: la corrida termino sin guardar resultados. Ver", basename(registro_ruta)), modelos = list()))
  }
  clasificar(readRDS(rds), registro_ruta)
}


# --- Evaluacion de una carpeta -----------------------------------------------

evaluar <- function(carpeta) {

  fila <- data.frame(carpeta = carpeta,
                     taller = tolower(sub("-equipo.*$", "", carpeta)),
                     estado = NA, regla = NA, razon = NA, observaciones = NA,
                     corridas = 0, estimado_entregado = NA, se_entregado = NA, n_entregado = NA,
                     estimado = NA, se = NA, t = NA, gl = NA, n = NA,
                     minimo_corridas = NA, maximo_corridas = NA,
                     termino = NA, correlacion = NA, modelos_capturados = NA,
                     corrida_elegida = NA, modelo_elegido = NA,
                     stringsAsFactors = FALSE)
  observaciones <- character(0)
  anotar <- function(texto) observaciones <<- c(observaciones, texto)

  cerrar <- function(estado, regla = NA, razon = NA) {
    fila$estado <- estado
    fila$regla <- regla
    fila$razon <- razon
    fila$observaciones <- if (length(observaciones) == 0) "" else paste(observaciones, collapse = "; ")
    fila
  }

  ruta <- file.path(raiz, "equipos", carpeta)
  archivos <- list.files(ruta)

  # Observaciones que no excluyen
  if (is.na(buscar(archivos, "README.md"))) anotar("falta README.md")
  if (is.na(buscar(archivos, "decisiones.csv"))) anotar("falta decisiones.csv (requisito de autoria)")

  # Regla 1. Carpeta de estudiantes
  if (carpeta %in% instructores) return(cerrar("excluido", 1, "carpeta de ejemplo de los instructores"))

  # Regla 2. Existe el script
  script <- buscar(archivos, "analisis.R")
  if (is.na(script)) return(cerrar("excluido", 2, "no hay analisis.R"))
  if (script != "analisis.R") anotar(paste0("el script se llama ", script))

  activo <- codigo_activo(file.path(ruta, script))
  destinos <- nombres_en_script(activo)
  otros <- setdiff(destinos, carpeta)
  if (length(otros) > 0) anotar(paste0("el script escribe en equipos/", paste(otros, collapse = ", equipos/")))

  # Regla 3. Existe un resultado entregado y legible
  archivo_resultados <- buscar(archivos, "resultados.csv")
  if (is.na(archivo_resultados)) return(cerrar("excluido", 3, "no hay resultados.csv entregado"))
  leido <- leer_resultados(file.path(ruta, archivo_resultados))
  if (is.null(leido) || !all(c("estimado", "error_estandar") %in% names(leido$tabla))) {
    return(cerrar("excluido", 3, "resultados.csv no se puede leer o le faltan columnas"))
  }
  entregado <- leido$tabla[1, ]
  fila$estimado_entregado <- numero(entregado$estimado)
  fila$se_entregado <- numero(entregado$error_estandar)
  if ("n" %in% names(entregado)) fila$n_entregado <- numero(entregado$n)
  if (is.na(fila$estimado_entregado)) return(cerrar("excluido", 3, "el estimado entregado no es un numero"))

  if (leido$separador == ";") anotar("resultados.csv usa punto y coma")
  if ("equipo" %in% names(entregado) && trimws(entregado$equipo) != carpeta) {
    anotar(paste0("resultados.csv dice equipo ", trimws(entregado$equipo)))
  }
  if (any(grepl("DESCRIBE AQUI", unlist(entregado)))) anotar("resultados.csv conserva textos de la plantilla")
  if ("valor_p" %in% names(entregado)) {
    p <- numero(entregado$valor_p)
    if (is.na(p) || p < 0 || p > 1) anotar("valor p entregado ilegible o fuera de cero a uno")
  }

  # Regla 4. El script corre en una sesion limpia
  aleatorio <- es_aleatorio(activo)
  corridas <- if (aleatorio) corridas_aleatorias else 1
  if (aleatorio) anotar(paste0("paso aleatorio sin set.seed, se corrio ", corridas, " veces"))
  fila$corridas <- corridas

  dir_equipo <- file.path(dir_corridas, carpeta)
  dir.create(dir_equipo, showWarnings = FALSE)
  capturas <- lapply(seq_len(corridas), function(i) correr_script(carpeta, script, i, dir_equipo, destinos))

  estados <- sapply(capturas, function(x) x$estado)
  if (any(grepl("^entorno", estados))) {
    return(cerrar("revisar", 4, paste0("falta un paquete en el computador que corre la sintesis (", estados[grepl("^entorno", estados)][1], ")")))
  }
  if (any(grepl("^infraestructura", estados))) {
    return(cerrar("revisar", 4, "fallo la descarga de datos por internet, no es una falla del equipo"))
  }
  if (any(estados != "ok")) {
    return(cerrar("excluido", 4, paste0("el script no corre en una sesion limpia (", estados[estados != "ok"][1], ")")))
  }

  # Regla 5. Hay un modelo del que se puede extraer el efecto
  efectos <- lapply(seq_along(capturas), function(i) {
    validos <- lapply(seq_along(capturas[[i]]$modelos), function(j) {
      efecto <- efecto_modelo(capturas[[i]]$modelos[[j]])
      if (is.null(efecto)) return(NULL)
      cbind(efecto, corrida_elegida = i, modelo_elegido = j)
    })
    validos <- Filter(Negate(is.null), validos)
    if (length(validos) == 0) NULL else do.call(rbind, validos)
  })
  fila$modelos_capturados <- length(capturas[[1]]$modelos)
  if (fila$modelos_capturados == 0) {
    llamadas <- if (is.null(capturas[[1]]$llamadas)) 0 else capturas[[1]]$llamadas
    if (llamadas == 0) {
      return(cerrar("revisar", 5, "no se detecto ninguna llamada a nlme::gls, el script usa otra funcion o el trazo no funciono"))
    }
    return(cerrar("revisar", 5, paste0("gls se llamo ", llamadas, " vez(ces) pero no se pudo resumir el modelo: ",
                                       paste(unique(capturas[[1]]$errores), collapse = " | "))))
  }
  if (any(sapply(efectos, is.null))) {
    return(cerrar("revisar", 5, "ningun modelo tiene un solo predictor, requiere una regla propia"))
  }
  if (fila$modelos_capturados > 1) anotar(paste0("el script ajusta ", fila$modelos_capturados, " modelos gls"))

  # En cada corrida tomamos el modelo cuyo estimado mas se acerca al entregado
  elegidos <- do.call(rbind, lapply(efectos, function(e) e[which.min(abs(e$estimado - fila$estimado_entregado)), ]))

  # Regla 6. El reanalisis reproduce el resultado entregado
  margen <- tolerancia_se * ifelse(is.na(fila$se_entregado), elegidos$se[1], fila$se_entregado)
  if (aleatorio) {
    fila$minimo_corridas <- min(elegidos$estimado)
    fila$maximo_corridas <- max(elegidos$estimado)
    reproduce <- fila$estimado_entregado >= fila$minimo_corridas - margen &&
      fila$estimado_entregado <= fila$maximo_corridas + margen
    # Con varias corridas usamos la que queda en la mediana
    central <- elegidos[which.min(abs(elegidos$estimado - median(elegidos$estimado))), ]
  } else {
    reproduce <- abs(elegidos$estimado[1] - fila$estimado_entregado) < margen
    central <- elegidos[1, ]
  }

  columnas <- c("estimado", "se", "t", "gl", "n", "termino", "correlacion", "corrida_elegida", "modelo_elegido")
  fila[columnas] <- central[columnas]

  if (!is.na(fila$n_entregado) && fila$n_entregado != fila$n) {
    anotar(paste0("n entregado (", fila$n_entregado, ") distinto del n del modelo (", fila$n, ")"))
  }

  if (!reproduce) {
    if (fila$modelos_capturados > 1) {
      return(cerrar("revisar", 6, "ningun modelo reproduce el resultado entregado y el script ajusta varios, requiere revision"))
    }
    return(cerrar("excluido", 6, "el reanalisis no reproduce el resultado entregado"))
  }

  cerrar("incluido")
}


# --- Correr ------------------------------------------------------------------

carpetas <- sort(list.dirs(file.path(raiz, "equipos"), recursive = FALSE, full.names = FALSE))
if (!is.null(solo)) carpetas <- intersect(carpetas, solo)

inventario <- do.call(rbind, lapply(carpetas, function(carpeta) {
  cat("Evaluando", carpeta, "\n")
  evaluar(carpeta)
}))

write.csv(inventario, file.path(raiz, "sintesis", "inventario_equipos.csv"), row.names = FALSE)

incluidos <- inventario[inventario$estado == "incluido", ]
write.csv(incluidos[c("carpeta", "taller", "termino", "estimado", "se", "t", "gl", "n", "correlacion", "corridas")],
          file.path(raiz, "sintesis", "efectos_reanalisis.csv"), row.names = FALSE)


# --- Registro de la corrida --------------------------------------------------

commit <- tryCatch(system2("git", c("-C", shQuote(raiz), "rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE),
                   error = function(e) NA, warning = function(w) NA)

writeLines(c(paste("Fecha:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
             paste("Commit analizado:", commit[1]),
             paste("Tolerancia (fraccion del error estandar):", tolerancia_se),
             paste("Corridas para scripts aleatorios:", corridas_aleatorias),
             paste("Limite por corrida (segundos):", limite_segundos),
             "",
             capture.output(sessionInfo())),
           file.path(raiz, "sintesis", "info_inventario.txt"))


# --- Informe en consola ------------------------------------------------------

informar <- function(estado, titulo) {
  subconjunto <- inventario[inventario$estado == estado, ]
  cat("\n", titulo, " (", nrow(subconjunto), ")\n", sep = "")
  for (i in seq_len(nrow(subconjunto))) {
    s <- subconjunto[i, ]
    detalle <- if (is.na(s$razon)) "" else paste0(" | regla ", s$regla, ": ", s$razon)
    cat("  ", s$carpeta, detalle, "\n", sep = "")
    if (s$observaciones != "") cat("    observaciones: ", s$observaciones, "\n", sep = "")
  }
}

informar("incluido", "Incluidos")
informar("revisar", "Requieren revision manual")
informar("excluido", "Excluidos")
cat("\n", nrow(incluidos), " de ", nrow(inventario), " carpetas entran a la sintesis\n", sep = "")
