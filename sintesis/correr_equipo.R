# Corre el script de un equipo en una sesion limpia y guarda un resumen de cada modelo gls que ajusta
# Lo llama sintesis/01_inventario.R. No se corre a mano
# Uso: Rscript --vanilla correr_equipo.R <raiz_copia> <script> <salida.rds> <corrida>
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

argumentos <- commandArgs(trailingOnly = TRUE)
raiz <- argumentos[1]
script <- argumentos[2]
salida <- argumentos[3]
corrida <- as.integer(argumentos[4])

setwd(raiz)

# La semilla depende de la corrida para que nuestro reanalisis tambien sea reproducible. Si el script del equipo fija su propia semilla, la suya manda
set.seed(corrida)

library(nlme)

captura <- new.env()
captura$modelos <- list()
# Guarda la tabla de coeficientes y lo que entro al modelo: especie, respuesta, predictor y arbol
captura$resumir <- function(modelo, datos, correlacion) {
  estructura <- modelo$modelStruct$corStruct
  variable_especie <- tryCatch(all.vars(formula(correlacion)), error = function(e) character(0))
  entrada <- tryCatch({
    marco <- model.frame(formula(modelo), data = as.data.frame(datos))
    especie <- if (length(variable_especie) == 1) as.character(as.data.frame(datos)[rownames(marco), variable_especie]) else rownames(marco)
    data.frame(especie = especie, respuesta = marco[[1]],
               predictor = if (ncol(marco) == 2) marco[[2]] else NA,
               stringsAsFactors = FALSE)
  }, error = function(e) NULL)
  list(tabla = summary(modelo)$tTable,
       n = modelo$dims$N,
       p = modelo$dims$p,
       formula = paste(deparse(formula(modelo)), collapse = " "),
       correlacion = if (is.null(estructura)) "ninguna" else class(estructura)[1],
       entrada = entrada,
       arbol = tryCatch(attr(correlacion, "tree"), error = function(e) NULL))
}

# Guardamos la captura en las opciones porque sobreviven a un rm(list = ls()) dentro del script del equipo
options(captura_macrodata = captura)

# Cada vez que el equipo ajusta un gls, guardamos su resumen sin modificar su codigo
trace("gls", where = asNamespace("nlme"), print = FALSE, exit = quote({
  .captura <- getOption("captura_macrodata")
  .modelo <- returnValue()
  if (inherits(.modelo, "gls")) {
    .resumen <- tryCatch(.captura$resumir(.modelo, data, correlation), error = function(e) NULL)
    if (!is.null(.resumen)) .captura$modelos[[length(.captura$modelos) + 1]] <- .resumen
  }
}))

estado <- tryCatch({
  source(script, local = globalenv(), echo = FALSE)
  "ok"
}, error = function(e) paste("error:", conditionMessage(e)))

saveRDS(list(estado = estado, modelos = getOption("captura_macrodata")$modelos), salida)
