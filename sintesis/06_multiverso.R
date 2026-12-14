# Paso 6. Multiverso sobre el espacio de decisiones de la plantilla del taller
# Ajusta todas las combinaciones de sintesis/categorias.R (espacio_multiverso) con el mismo codigo y ubica a cada equipo dentro
# Correr desde la raiz del repositorio: source("sintesis/06_multiverso.R")
# Primero corre con prueba_tiempo <- TRUE. Con el tiempo medido, fija arboles_jetz segun la regla del plan y registra la decision
# Salidas en sintesis/multiverso/ y sintesis/resultados/
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

library(ape)
library(nlme)


# --- Parametros ---------------------------------------------------------------

prueba_tiempo <- TRUE   # TRUE ajusta solo el arbol de McGuire y estima el tiempo total
arboles_jetz <- 50      # Cuantos arboles de cada archivo de Jetz se usan, siempre los primeros
nucleos <- 1            # Mas de 1 solo funciona en macOS y Linux
semilla <- 1            # Semilla para resolver politomias con multi2di


# --- Rutas y datos ------------------------------------------------------------

raiz <- normalizePath(".")
source(file.path(raiz, "sintesis", "categorias.R"))
dir_multiverso <- file.path(raiz, "sintesis", "multiverso")
dir_resultados <- file.path(raiz, "sintesis", "resultados")
dir.create(dir_multiverso, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_resultados, recursive = TRUE, showWarnings = FALSE)

datos <- read.csv(file.path(raiz, "datos", "birdbase", "birdbase.csv"), check.names = FALSE, stringsAsFactors = FALSE)
colibries <- datos[datos$`Family IOC 15.1` == "Trochilidae", ]
especie <- gsub(" ", "_", trimws(colibries$`Latin (BirdLife > IOC > Clements>AviList)`))

numero <- function(x) suppressWarnings(as.numeric(x))
mitad <- function(a, b) (numero(a) + numero(b)) / 2

masas <- list(
  "Average Mass" = numero(colibries$`Average Mass`),
  "machos" = mitad(colibries$`Male MinMass`, colibries$`Male MaxMass`),
  "hembras" = mitad(colibries$`Female MinMass`, colibries$`Female MaxMass`),
  "punto medio sin sexar" = mitad(colibries$`Unsexed MinMass`, colibries$`Unsexed MaxMass`)
)

transformaciones <- list("ninguna" = function(x) x, "log" = log, "raiz cuadrada" = sqrt)

# Con descartar, las letras quedan como NA. Con punto medio, se convierten como en la plantilla
convertir <- function(x, letras) {
  x <- trimws(as.character(x))
  valor <- numero(x)
  if (letras == "punto medio") {
    equivalencias <- c(L = 250, F = 750, M = 1500)
    letra <- x %in% names(equivalencias)
    valor[letra] <- equivalencias[x[letra]]
  }
  valor
}

altitud <- function(opcion, letras) {
  switch(opcion,
         "NormMin" = convertir(colibries$NormMin, letras),
         "NormMax" = convertir(colibries$NormMax, letras),
         "punto medio Norm" = (convertir(colibries$NormMin, letras) + convertir(colibries$NormMax, letras)) / 2,
         "punto medio Xmin-Xmax" = (convertir(colibries$Xmin, letras) + convertir(colibries$Xmax, letras)) / 2)
}

correlacion <- function(modelo, arbol) {
  switch(modelo,
         "Browniano" = corBrownian(1, phy = arbol, form = ~ especie),
         "Pagel" = corPagel(1, phy = arbol, form = ~ especie),
         "OU" = corMartins(1, phy = arbol, form = ~ especie))
}

como_lista <- function(x) if (inherits(x, "multiPhylo")) lapply(seq_along(x), function(i) x[[i]]) else list(x)
fuentes <- list(
  "McGuire" = como_lista(read.tree(file.path(raiz, "datos", "arboles", "McGuire.tre"))),
  "McTavish" = como_lista(read.tree(file.path(raiz, "datos", "arboles", "McTavish.tre"))),
  "Jetz-Hackett" = head(como_lista(read.tree(file.path(raiz, "datos", "arboles", "Jetz_hackett.tre"))), arboles_jetz),
  "Jetz-Ericson" = head(como_lista(read.tree(file.path(raiz, "datos", "arboles", "Jetz_ericson.tre"))), arboles_jetz)
)


# --- Ajuste de un arbol -------------------------------------------------------

# Las especies que entran dependen de masa, altitud y letras. Podamos el arbol una vez por cada conjunto y reusamos para transformaciones y modelos
correr_arbol <- function(trabajo) {
  archivo <- file.path(dir_multiverso, paste0(trabajo$fuente, "_", trabajo$indice, ".rds"))
  if (file.exists(archivo)) return(readRDS(archivo))

  arbol_completo <- fuentes[[trabajo$fuente]][[trabajo$indice]]
  filas <- list()

  for (m in espacio_multiverso$masa) for (a in espacio_multiverso$altitud) for (l in espacio_multiverso$letras_LFM) {
    tabla <- data.frame(especie = especie, masa = masas[[m]], altitud_km = altitud(a, l) / 1000, stringsAsFactors = FALSE)
    tabla <- tabla[!is.na(tabla$masa) & tabla$masa > 0 & !is.na(tabla$altitud_km) &
                     tabla$especie %in% arbol_completo$tip.label & !duplicated(tabla$especie), ]

    if (nrow(tabla) < 5) {
      for (f in espacio_multiverso$transformacion) for (mod in espacio_multiverso$modelo) {
        filas[[length(filas) + 1]] <- data.frame(fuente = trabajo$fuente, indice = trabajo$indice, masa = m, transformacion = f,
                                                 altitud = a, letras_LFM = l, modelo = mod, n = nrow(tabla), estimado = NA,
                                                 se = NA, t = NA, gl = NA, estado = "menos de 5 especies", segundos = 0)
      }
      next
    }

    arbol <- drop.tip(arbol_completo, setdiff(arbol_completo$tip.label, tabla$especie))
    set.seed(semilla)
    if (!is.binary(arbol)) arbol <- multi2di(arbol)
    arbol$edge.length[arbol$edge.length == 0] <- 1e-8
    rownames(tabla) <- tabla$especie
    tabla <- tabla[arbol$tip.label, ]

    for (f in espacio_multiverso$transformacion) {
      tabla$respuesta <- transformaciones[[f]](tabla$masa)
      for (mod in espacio_multiverso$modelo) {
        inicio <- Sys.time()
        ajuste <- tryCatch(gls(respuesta ~ altitud_km, correlation = correlacion(mod, arbol), data = tabla, method = "ML"),
                           error = function(e) conditionMessage(e))
        segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
        if (is.character(ajuste)) {
          fila <- list(estimado = NA, se = NA, t = NA, estado = paste("no convergio:", ajuste))
        } else {
          tt <- summary(ajuste)$tTable
          fila <- list(estimado = tt["altitud_km", "Value"], se = tt["altitud_km", "Std.Error"],
                       t = tt["altitud_km", "t-value"], estado = "ok")
        }
        filas[[length(filas) + 1]] <- data.frame(fuente = trabajo$fuente, indice = trabajo$indice, masa = m, transformacion = f,
                                                 altitud = a, letras_LFM = l, modelo = mod, n = nrow(tabla),
                                                 estimado = fila$estimado, se = fila$se, t = fila$t, gl = nrow(tabla) - 2,
                                                 estado = fila$estado, segundos = segundos, stringsAsFactors = FALSE)
      }
    }
  }

  resultado <- do.call(rbind, filas)
  saveRDS(resultado, archivo)
  resultado
}

trabajos <- do.call(c, lapply(names(fuentes), function(f) lapply(seq_along(fuentes[[f]]), function(i) list(fuente = f, indice = i))))
combinaciones_por_arbol <- prod(lengths(espacio_multiverso[c("masa", "transformacion", "altitud", "letras_LFM", "modelo")]))


# --- Prueba de tiempo ---------------------------------------------------------

if (prueba_tiempo) {
  piloto <- correr_arbol(list(fuente = "McGuire", indice = 1))
  por_modelo <- tapply(piloto$segundos, piloto$modelo, mean)
  total_horas <- mean(piloto$segundos) * combinaciones_por_arbol * length(trabajos) / nucleos / 3600
  cat("\nPrueba de tiempo con el arbol de McGuire\n")
  cat("  Segundos promedio por ajuste:\n")
  print(round(por_modelo, 2))
  cat(sprintf("  Ajustes totales con %d arboles de cada archivo de Jetz: %d\n", arboles_jetz, combinaciones_por_arbol * length(trabajos)))
  cat(sprintf("  Tiempo estimado con %d nucleo(s): %.1f horas\n", nucleos, total_horas))
  cat("  Si el tiempo no es viable, reduce arboles_jetz, registra la decision en plan_analisis.md y cambia prueba_tiempo a FALSE\n")
  stop("Prueba de tiempo terminada. Esto no es un error", call. = FALSE)
}


# --- Multiverso completo ------------------------------------------------------

cat("Ajustando", length(trabajos), "arboles con", combinaciones_por_arbol, "combinaciones cada uno\n")
if (nucleos > 1 && .Platform$OS.type == "unix") {
  resultados <- parallel::mclapply(trabajos, correr_arbol, mc.cores = nucleos)
} else {
  resultados <- lapply(trabajos, function(trabajo) {
    cat("  ", trabajo$fuente, trabajo$indice, "\n")
    correr_arbol(trabajo)
  })
}
ajustes <- do.call(rbind, resultados)

ajustes$r <- sign(ajustes$t) * sqrt(ajustes$t^2 / (ajustes$t^2 + ajustes$gl))
ajustes$zr <- atanh(ajustes$r)
ajustes$vi <- 1 / (ajustes$n - 3)
write.csv(ajustes, file.path(dir_resultados, "multiverso_ajustes.csv"), row.names = FALSE)


# --- Fallas -------------------------------------------------------------------

ajustes$fallo <- ajustes$estado != "ok"
fallas <- do.call(rbind, lapply(c("modelo", "fuente", "masa", "transformacion", "altitud", "letras_LFM"), function(d) {
  proporcion <- tapply(ajustes$fallo, ajustes[[d]], mean)
  data.frame(decision = d, opcion = names(proporcion), ajustes = as.vector(table(ajustes[[d]])[names(proporcion)]),
             porcentaje_fallas = round(100 * as.vector(proporcion), 1))
}))
write.csv(fallas, file.path(dir_resultados, "multiverso_fallas.csv"), row.names = FALSE)


# --- Una fila por combinacion -------------------------------------------------

# McGuire y McTavish tienen un solo arbol. Para Jetz combinamos los arboles con las reglas de Rubin, como lo haria un equipo que usa la posterior
validos <- ajustes[!ajustes$fallo, ]
clave <- c("fuente", "masa", "transformacion", "altitud", "letras_LFM", "modelo")
grupos <- split(validos, validos[clave], drop = TRUE)
combinaciones <- do.call(rbind, lapply(grupos, function(g) {
  m <- nrow(g)
  zr <- mean(g$zr)
  varianza <- if (m > 1) mean(g$vi) + (1 + 1 / m) * var(g$zr) else g$vi[1]
  cbind(g[1, clave], arboles = m, zr = zr, vi = varianza, zr_minimo = min(g$zr), zr_maximo = max(g$zr), n = round(mean(g$n)))
}))
rownames(combinaciones) <- NULL
write.csv(combinaciones, file.path(dir_resultados, "multiverso_combinaciones.csv"), row.names = FALSE)


# --- Ubicacion de los equipos -------------------------------------------------

ruta_efectos <- file.path(raiz, "sintesis", "efectos.csv")
if (file.exists(ruta_efectos)) {
  efectos <- read.csv(ruta_efectos, stringsAsFactors = FALSE, check.names = FALSE)
  if (all(c("arbol", "masa", "transformacion", "altitud", "letras_LFM", "modelo") %in% names(efectos))) {
    ubicacion <- do.call(rbind, lapply(seq_len(nrow(efectos)), function(i) {
      e <- efectos[i, ]
      en_espacio <- e$arbol %in% espacio_multiverso$arbol && e$masa %in% espacio_multiverso$masa &&
        e$transformacion %in% espacio_multiverso$transformacion && e$altitud %in% espacio_multiverso$altitud &&
        e$letras_LFM %in% espacio_multiverso$letras_LFM && e$modelo %in% espacio_multiverso$modelo
      fila <- data.frame(carpeta = e$carpeta, codigo = e$codigo, en_espacio = en_espacio, zr_equipo = e$zr,
                         zr_multiverso = NA, diferencia = NA,
                         percentil = round(100 * mean(combinaciones$zr <= e$zr), 1))
      if (en_espacio) {
        igual <- combinaciones$fuente == e$arbol & combinaciones$masa == e$masa & combinaciones$transformacion == e$transformacion &
          combinaciones$altitud == e$altitud & combinaciones$letras_LFM == e$letras_LFM & combinaciones$modelo == e$modelo
        if (any(igual)) {
          fila$zr_multiverso <- combinaciones$zr[igual][1]
          fila$diferencia <- e$zr - fila$zr_multiverso
        }
      }
      fila
    }))
    write.csv(ubicacion, file.path(dir_resultados, "multiverso_ubicacion_equipos.csv"), row.names = FALSE)
    cat("\nEquipos dentro del espacio de la plantilla:", sum(ubicacion$en_espacio), "de", nrow(ubicacion), "\n")
  } else {
    cat("\nefectos.csv no tiene la codificacion todavia. Se omite la ubicacion de los equipos\n")
  }
}

cat("\nMultiverso listo:", nrow(ajustes), "ajustes,", sum(ajustes$fallo), "no convergieron,", nrow(combinaciones), "combinaciones\n")
