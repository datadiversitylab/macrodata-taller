# Paso 5. Metaanalisis principal y analisis de sensibilidad
# Modelo de efectos aleatorios sobre Zr con taller y ruta de decision como efectos aleatorios
# Requiere sintesis/efectos.csv
# Correr desde la raiz del repositorio: source("sintesis/05_metaanalisis.R")
# Salidas en sintesis/resultados/
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

library(metafor)

raiz <- normalizePath(".")
dir_resultados <- file.path(raiz, "sintesis", "resultados")
dir.create(dir_resultados, recursive = TRUE, showWarnings = FALSE)

efectos <- read.csv(file.path(raiz, "sintesis", "efectos.csv"), stringsAsFactors = FALSE)
efectos$taller <- factor(efectos$taller)

aleatorios_principal <- list(~ 1 | taller, ~ 1 | ruta)


# --- Funciones ----------------------------------------------------------------

ajustar <- function(datos, random = aleatorios_principal, mods = NULL) {
  tryCatch(rma.mv(yi = zr, V = vi, random = random, mods = mods, data = datos, method = "REML"),
           error = function(e) {
             message("  No se pudo ajustar: ", conditionMessage(e))
             NULL
           })
}

# I2 por componente para modelos multinivel (Nakagawa y Santos 2012), usando la varianza de muestreo tipica
i2_multinivel <- function(modelo, datos) {
  w <- 1 / datos$vi
  k <- length(w)
  v_tipica <- (k - 1) * sum(w) / (sum(w)^2 - sum(w^2))
  total <- sum(modelo$sigma2) + v_tipica
  c(total = sum(modelo$sigma2) / total, setNames(modelo$sigma2 / total, modelo$s.names))
}

resumir <- function(modelo, datos, variante) {
  vacio <- data.frame(variante = variante, k = nrow(datos), zr = NA, ic_inferior = NA, ic_superior = NA,
                      r = NA, r_ic_inferior = NA, r_ic_superior = NA, ip_inferior_r = NA, ip_superior_r = NA,
                      sigma2_taller = NA, sigma2_ruta = NA, i2_total = NA, i2_taller = NA, i2_ruta = NA)
  if (is.null(modelo)) return(vacio)
  prediccion <- predict(modelo)
  i2 <- i2_multinivel(modelo, datos)
  componente <- function(nombre, valores) if (nombre %in% names(valores)) valores[[nombre]] else NA
  sigma2 <- setNames(modelo$sigma2, modelo$s.names)
  vacio$zr <- as.numeric(coef(modelo))
  vacio$ic_inferior <- modelo$ci.lb
  vacio$ic_superior <- modelo$ci.ub
  vacio$r <- tanh(vacio$zr)
  vacio$r_ic_inferior <- tanh(modelo$ci.lb)
  vacio$r_ic_superior <- tanh(modelo$ci.ub)
  vacio$ip_inferior_r <- tanh(prediccion$pi.lb)
  vacio$ip_superior_r <- tanh(prediccion$pi.ub)
  vacio$sigma2_taller <- componente("taller", sigma2)
  vacio$sigma2_ruta <- componente("ruta", sigma2)
  vacio$i2_total <- 100 * i2[["total"]]
  vacio$i2_taller <- 100 * componente("taller", i2)
  vacio$i2_ruta <- 100 * componente("ruta", i2)
  vacio
}


# --- Modelo principal ---------------------------------------------------------

principal <- ajustar(efectos)
if (is.null(principal)) stop("El modelo principal no se pudo ajustar")
saveRDS(principal, file.path(dir_resultados, "modelo_principal.rds"))

writeLines(c(paste("Equipos:", nrow(efectos)),
             paste("Rutas de decision:", length(unique(efectos$ruta))),
             paste("Talleres:", nlevels(efectos$taller)),
             "",
             capture.output(summary(principal)),
             "",
             "Prediccion (Zr):",
             capture.output(predict(principal)),
             "",
             "Prediccion en la escala de r:",
             capture.output(predict(principal, transf = tanh))),
           file.path(dir_resultados, "metaanalisis_principal.txt"))

sensibilidad <- resumir(principal, efectos, "principal")


# --- Sensibilidad -------------------------------------------------------------

cat("Ajustando variantes de sensibilidad\n")

# Taller como efecto fijo
fijo <- ajustar(efectos, random = ~ 1 | ruta, mods = ~ taller)
por_taller <- ajustar(efectos, random = ~ 1 | ruta, mods = ~ taller - 1)
if (!is.null(fijo) && !is.null(por_taller)) {
  talleres <- data.frame(taller = sub("^taller", "", rownames(por_taller$beta)),
                         equipos = as.vector(table(efectos$taller)[sub("^taller", "", rownames(por_taller$beta))]),
                         zr = as.vector(por_taller$beta), ic_inferior = por_taller$ci.lb, ic_superior = por_taller$ci.ub,
                         r = tanh(as.vector(por_taller$beta)))
  write.csv(talleres, file.path(dir_resultados, "talleres.csv"), row.names = FALSE)
  writeLines(c("Prueba de diferencias entre talleres (taller como efecto fijo)",
               paste0("QM = ", round(fijo$QM, 3), ", gl = ", fijo$QMdf[1], ", p = ", signif(fijo$QMp, 3))),
             file.path(dir_resultados, "talleres_prueba.txt"))
}

# Quitando un equipo a la vez
dejar_uno <- do.call(rbind, lapply(efectos$carpeta, function(carpeta) {
  datos <- efectos[efectos$carpeta != carpeta, ]
  fila <- resumir(ajustar(datos), datos, paste("sin", carpeta))
  cbind(carpeta_excluida = carpeta, fila)
}))
write.csv(dejar_uno, file.path(dir_resultados, "dejar_uno_fuera.csv"), row.names = FALSE)

# Sin equipos con menos de 30 especies
datos <- efectos[efectos$n >= 30, ]
sensibilidad <- rbind(sensibilidad, resumir(ajustar(datos), datos, "sin n menor a 30"))

# Sin los dos valores mas altos y los dos mas bajos, como en Gould et al. 2025
orden <- order(efectos$zr)
extremos <- c(head(orden, 2), tail(orden, 2))
datos <- efectos[-extremos, ]
sensibilidad <- rbind(sensibilidad, resumir(ajustar(datos), datos, "sin los dos Zr mas altos y los dos mas bajos"))

# Sin equipos con errores codificados
if ("con_errores" %in% names(efectos)) {
  datos <- efectos[!efectos$con_errores, ]
  sensibilidad <- rbind(sensibilidad, resumir(ajustar(datos), datos, "sin equipos con errores"))
} else {
  cat("  Sin codificacion, se omite la variante sin errores\n")
}

# Cada equipo por separado, sin agrupar por ruta
sensibilidad <- rbind(sensibilidad, resumir(ajustar(efectos, random = list(~ 1 | taller, ~ 1 | carpeta)), efectos,
                                            "equipos por separado, sin agrupar por ruta"))

write.csv(sensibilidad, file.path(dir_resultados, "sensibilidad.csv"), row.names = FALSE)


# --- Informe ------------------------------------------------------------------

cat("\nModelo principal\n")
cat(sprintf("  r combinado = %.3f (IC 95%% %.3f a %.3f)\n", sensibilidad$r[1], sensibilidad$r_ic_inferior[1], sensibilidad$r_ic_superior[1]))
cat(sprintf("  Intervalo de prediccion en r: %.3f a %.3f\n", sensibilidad$ip_inferior_r[1], sensibilidad$ip_superior_r[1]))
cat(sprintf("  I2 total = %.1f%% (taller %.1f%%, ruta %.1f%%)\n", sensibilidad$i2_total[1], sensibilidad$i2_taller[1], sensibilidad$i2_ruta[1]))
cat(sprintf("  Quitando un equipo a la vez, r va de %.3f a %.3f\n", min(dejar_uno$r, na.rm = TRUE), max(dejar_uno$r, na.rm = TRUE)))
cat("\nSensibilidad\n")
print(sensibilidad[c("variante", "k", "r", "r_ic_inferior", "r_ic_superior", "i2_total")], row.names = FALSE, digits = 3)
