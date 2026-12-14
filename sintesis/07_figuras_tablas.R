# Paso 7. Figuras y tablas para el manuscrito y el material suplementario
# Usa las salidas de los pasos 1, 4, 5 y 6. Cada figura se omite con un aviso si le falta su insumo
# Correr desde la raiz del repositorio: source("sintesis/07_figuras_tablas.R")
# Salidas en sintesis/figuras/ y sintesis/resultados/
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

raiz <- normalizePath(".")
dir_figuras <- file.path(raiz, "sintesis", "figuras")
dir_resultados <- file.path(raiz, "sintesis", "resultados")
dir.create(dir_figuras, recursive = TRUE, showWarnings = FALSE)

ruta <- function(...) file.path(raiz, "sintesis", ...)
existe <- function(archivo) {
  if (file.exists(archivo)) return(TRUE)
  cat("  Falta", sub(paste0(raiz, "/"), "", archivo, fixed = TRUE), "y se omite lo que depende de el\n")
  FALSE
}

# Un color y una forma por taller, en orden fijo. La forma es la segunda codificacion porque tres colores tienen poco contraste con el fondo blanco
colores_taller <- c(barranquilla = "#257de0", bogota = "#f47230", pasto = "#00b894", quibdo = "#f2a600")
formas_taller <- c(barranquilla = 16, bogota = 17, pasto = 15, quibdo = 18)
tinta <- "#2b2b2b"
tinta_suave <- "#8a8a8a"
reja <- "#e6e6e6"

png_figura <- function(nombre, ancho = 2000, alto = 1400) {
  png(file.path(dir_figuras, nombre), width = ancho, height = alto, res = 250)
  par(col.axis = tinta, col.lab = tinta, fg = tinta_suave, las = 1, mgp = c(2.4, 0.6, 0), tcl = -0.3)
}


# --- Tabla 1. Inventario ------------------------------------------------------

cat("Tabla de inventario\n")
if (existe(ruta("inventario_equipos.csv"))) {
  inventario <- read.csv(ruta("inventario_equipos.csv"), stringsAsFactors = FALSE)
  razones <- inventario$razon
  razones[inventario$estado == "incluido"] <- "cumple las seis reglas"
  resumen <- aggregate(carpeta ~ estado + regla + razones, data = transform(inventario, regla = ifelse(is.na(regla), "-", regla), razones = razones),
                       FUN = length)
  names(resumen) <- c("estado", "regla", "razon", "carpetas")
  resumen <- resumen[order(resumen$estado, resumen$regla), ]
  write.csv(resumen, file.path(dir_resultados, "tabla_inventario.csv"), row.names = FALSE)

  instructor <- inventario$estado == "excluido" & !is.na(inventario$regla) & inventario$regla == 1
  estudiantes <- inventario[!instructor, ]
  con_resultado <- estudiantes[is.na(estudiantes$regla) | estudiantes$regla > 3, ]
  corrieron <- con_resultado[is.na(con_resultado$regla) | con_resultado$regla > 4, ]
  reproducen <- con_resultado[con_resultado$estado == "incluido", ]
  writeLines(c(paste("Carpetas de estudiantes:", nrow(estudiantes)),
               paste("Con script y resultado entregado:", nrow(con_resultado)),
               paste("Corrieron en una sesion limpia:", nrow(corrieron)),
               paste("Reprodujeron su resultado:", nrow(reproducen)),
               sprintf("Tasa de reproduccion sobre las entregas con resultado: %.1f%%", 100 * nrow(reproducen) / nrow(con_resultado))),
             file.path(dir_resultados, "tasa_reproduccion.txt"))
}


# --- Figura 1. Bosque del metaanalisis ----------------------------------------

cat("Figura de bosque\n")
if (existe(ruta("efectos.csv")) && existe(ruta("resultados", "modelo_principal.rds"))) {
  efectos <- read.csv(ruta("efectos.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  principal <- readRDS(ruta("resultados", "modelo_principal.rds"))
  k <- nrow(efectos)

  png_figura("figura_bosque.png", ancho = 1800, alto = 400 + 70 * k)
  par(mar = c(4, 6, 1, 1))
  ic_inf <- efectos$zr - 1.96 * sqrt(efectos$vi)
  ic_sup <- efectos$zr + 1.96 * sqrt(efectos$vi)
  y <- seq_len(k) + 2
  plot(NA, xlim = range(c(ic_inf, ic_sup, 0)), ylim = c(0.5, k + 2.5), yaxt = "n", bty = "n",
       xlab = "Zr (correlacion parcial filogenetica, transformada)", ylab = "")
  abline(v = seq(-2, 2, by = 0.1), col = reja, lwd = 0.8)
  abline(v = 0, col = tinta_suave, lwd = 1)
  segments(ic_inf, y, ic_sup, y, col = colores_taller[efectos$taller], lwd = 2)
  points(efectos$zr, y, pch = formas_taller[efectos$taller], col = colores_taller[efectos$taller], cex = 1.3)
  axis(2, at = y, labels = efectos$codigo, lwd = 0, cex.axis = 0.8)

  # El efecto combinado como un rombo, con el intervalo de prediccion como linea delgada
  prediccion <- predict(principal)
  segments(prediccion$pi.lb, 1, prediccion$pi.ub, 1, col = tinta, lwd = 1)
  polygon(c(principal$ci.lb, coef(principal), principal$ci.ub, coef(principal)), c(1, 1.3, 1, 0.7), col = tinta, border = NA)
  axis(2, at = 1, labels = "Combinado", lwd = 0, cex.axis = 0.8, font = 2)
  abline(v = coef(principal), col = tinta, lty = 3)
  legend("bottomright", legend = names(colores_taller), col = colores_taller, pch = formas_taller, bty = "n", cex = 0.8, text.col = tinta)
  dev.off()
}


# --- Figura 2. Curva de especificacion ----------------------------------------

cat("Curva de especificacion\n")
if (existe(ruta("efectos.csv"))) {
  efectos <- read.csv(ruta("efectos.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  efectos <- efectos[order(efectos$zr), ]
  k <- nrow(efectos)
  x <- seq_len(k)
  decisiones <- c("arbol", "masa", "transformacion", "altitud", "letras_LFM", "modelo")
  codificado <- all(c(decisiones, "errores") %in% names(efectos))

  # Filas del panel inferior: cada opcion usada por al menos un equipo y cada codigo de error presente
  filas <- list()
  if (codificado) {
    for (d in decisiones) for (opcion in sort(unique(efectos[[d]]))) {
      filas[[length(filas) + 1]] <- list(decision = d, opcion = opcion, marca = !is.na(efectos[[d]]) & efectos[[d]] == opcion)
    }
    errores <- ifelse(is.na(efectos$errores), "ninguno", efectos$errores)
    codigos <- sort(unique(unlist(strsplit(errores[errores != "ninguno"], "|", fixed = TRUE))))
    for (codigo in codigos) {
      filas[[length(filas) + 1]] <- list(decision = "errores", opcion = codigo,
                                         marca = sapply(strsplit(errores, "|", fixed = TRUE), function(e) codigo %in% e))
    }
  }

  png_figura("figura_curva_especificacion.png", ancho = 2200, alto = if (codificado) 1000 + 55 * length(filas) else 1100)
  if (codificado) layout(matrix(1:2, ncol = 1), heights = c(1, 0.12 * length(filas) + 0.2))

  par(mar = c(if (codificado) 0.5 else 4, 12, 1, 1))
  ic_inf <- efectos$zr - 1.96 * sqrt(efectos$vi)
  ic_sup <- efectos$zr + 1.96 * sqrt(efectos$vi)
  plot(NA, xlim = c(0.5, k + 0.5), ylim = range(c(ic_inf, ic_sup, 0)), xaxt = "n", bty = "n", xlab = if (codificado) "" else "Equipos ordenados por Zr", ylab = "Zr")
  abline(h = pretty(range(c(ic_inf, ic_sup, 0))), col = reja, lwd = 0.8)
  abline(h = 0, col = tinta_suave)
  segments(x, ic_inf, x, ic_sup, col = colores_taller[efectos$taller], lwd = 2)
  points(x, efectos$zr, pch = formas_taller[efectos$taller], col = colores_taller[efectos$taller], cex = 1.2)
  legend("topleft", legend = names(colores_taller), col = colores_taller, pch = formas_taller, bty = "n", cex = 0.8, horiz = TRUE, text.col = tinta)

  if (codificado) {
    par(mar = c(4, 12, 0.5, 1))
    n_filas <- length(filas)
    plot(NA, xlim = c(0.5, k + 0.5), ylim = c(0.5, n_filas + 0.5), xaxt = "n", yaxt = "n", bty = "n", xlab = "Equipos ordenados por Zr", ylab = "")
    for (i in seq_len(n_filas)) {
      yi <- n_filas - i + 1
      if (i > 1 && filas[[i]]$decision != filas[[i - 1]]$decision) abline(h = yi + 0.5, col = reja)
      points(x, rep(yi, k), pch = 16, cex = 0.6, col = reja)
      color <- if (filas[[i]]$decision == "errores") "#c0392b" else tinta
      points(x[filas[[i]]$marca], rep(yi, sum(filas[[i]]$marca)), pch = 16, cex = 1, col = color)
    }
    etiquetas <- sapply(filas, function(f) paste0(f$decision, ": ", f$opcion))
    axis(2, at = rev(seq_len(n_filas)), labels = etiquetas, lwd = 0, cex.axis = 0.6)
    axis(1, at = x, labels = efectos$codigo, lwd = 0, cex.axis = 0.55, las = 2)
  }
  dev.off()
}


# --- Figura 3. Equipos dentro del multiverso ----------------------------------

cat("Figura del multiverso\n")
if (existe(ruta("resultados", "multiverso_combinaciones.csv")) && existe(ruta("efectos.csv"))) {
  combinaciones <- read.csv(ruta("resultados", "multiverso_combinaciones.csv"), stringsAsFactors = FALSE)
  efectos <- read.csv(ruta("efectos.csv"), stringsAsFactors = FALSE, check.names = FALSE)

  png_figura("figura_multiverso.png")
  par(mar = c(4, 4, 1, 1))
  cortes <- pretty(range(c(combinaciones$zr, efectos$zr), na.rm = TRUE), n = 40)
  histograma <- hist(combinaciones$zr, breaks = cortes, plot = FALSE)
  plot(histograma, col = "#cce3fd", border = "white", main = "", xlab = "Zr", ylab = "Combinaciones del multiverso", ylim = c(0, max(histograma$counts) * 1.25))
  abline(v = 0, col = tinta_suave)

  # Cada equipo como una marca sobre el histograma, apilada si coincide con otro
  altura <- max(histograma$counts) * 1.1
  orden <- order(efectos$zr)
  apilado <- ave(round(efectos$zr[orden], 2), round(efectos$zr[orden], 2), FUN = seq_along)
  points(efectos$zr[orden], altura + (apilado - 1) * max(histograma$counts) * 0.04, pch = formas_taller[efectos$taller[orden]],
         col = colores_taller[efectos$taller[orden]], cex = 1.1)
  legend("topleft", legend = c("Combinaciones de la plantilla", names(colores_taller)), pch = c(15, formas_taller),
         col = c("#84b9f3", colores_taller), bty = "n", cex = 0.75, text.col = tinta)
  dev.off()
}


# --- Figura 4. Sensibilidad ---------------------------------------------------

cat("Figura de sensibilidad\n")
if (existe(ruta("resultados", "sensibilidad.csv"))) {
  sensibilidad <- read.csv(ruta("resultados", "sensibilidad.csv"), stringsAsFactors = FALSE)
  sensibilidad <- sensibilidad[!is.na(sensibilidad$r), ]
  m <- nrow(sensibilidad)
  y <- rev(seq_len(m))

  png_figura("figura_sensibilidad.png", ancho = 2000, alto = 400 + 120 * m)
  par(mar = c(4, 17, 1, 1))
  plot(NA, xlim = range(c(sensibilidad$r_ic_inferior, sensibilidad$r_ic_superior, 0)), ylim = c(0.5, m + 0.5), yaxt = "n", bty = "n",
       xlab = "r combinado (IC 95%)", ylab = "")
  abline(v = pretty(range(c(sensibilidad$r_ic_inferior, sensibilidad$r_ic_superior, 0))), col = reja, lwd = 0.8)
  abline(v = 0, col = tinta_suave)
  abline(v = sensibilidad$r[1], col = tinta, lty = 3)
  segments(sensibilidad$r_ic_inferior, y, sensibilidad$r_ic_superior, y, col = tinta, lwd = 2)
  points(sensibilidad$r, y, pch = 16, col = tinta, cex = 1.2)
  axis(2, at = y, labels = paste0(sensibilidad$variante, " (k = ", sensibilidad$k, ")"), lwd = 0, cex.axis = 0.7)
  dev.off()
}


# --- Tabla suplementaria. Pendientes crudas -----------------------------------

cat("Tabla de pendientes crudas\n")
if (existe(ruta("efectos.csv"))) {
  efectos <- read.csv(ruta("efectos.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  if (all(c("transformacion", "unidad_altitud") %in% names(efectos))) {
    # Solo log natural de la masa. Las pendientes por metro se pasan a kilometro
    pendientes <- efectos[efectos$transformacion == "log" & efectos$unidad_altitud %in% c("m", "km"), ]
    factor <- ifelse(pendientes$unidad_altitud == "m", 1000, 1)
    tabla <- data.frame(codigo = pendientes$codigo, taller = pendientes$taller, arbol = pendientes$arbol,
                        altitud = pendientes$altitud, modelo = pendientes$modelo, n = pendientes$n,
                        pendiente_por_km = pendientes$estimado * factor, se_por_km = pendientes$se * factor,
                        cambio_porcentual_por_km = round(100 * (exp(pendientes$estimado * factor) - 1), 1))
    write.csv(tabla[order(tabla$pendiente_por_km), ], file.path(dir_resultados, "tabla_pendientes_crudas.csv"), row.names = FALSE)
  } else {
    cat("  efectos.csv no tiene la codificacion todavia\n")
  }
}

cat("Listo. Figuras en sintesis/figuras y tablas en sintesis/resultados\n")
