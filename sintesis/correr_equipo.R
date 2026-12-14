# Corre el script de un equipo en una sesion limpia y guarda un resumen de cada modelo gls que ajusta
# Lo llama sintesis/01_inventario.R. No se corre a mano
# Uso: Rscript --vanilla correr_equipo.R <raiz_copia> <script> <salida.rds> <corrida>
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

# Todo va dentro de local() para que el script del equipo, que corre en el entorno global, no pueda pisar estas variables.
# La plantilla del taller define salida, equipo y otras con nombres comunes
local({
  argumentos <- commandArgs(trailingOnly = TRUE)
  raiz <- argumentos[1]
  script <- argumentos[2]
  archivo_captura <- argumentos[3]
  corrida <- as.integer(argumentos[4])

  setwd(raiz)

  # La semilla depende de la corrida para que nuestro reanalisis tambien sea reproducible. Si el script del equipo fija su propia semilla, la suya manda
  set.seed(corrida)

  library(nlme)

  captura <- new.env()
  captura$modelos <- list()
  captura$llamadas <- 0
  captura$errores <- character(0)

  # Guarda la tabla de coeficientes y lo que entro al modelo: especie, respuesta, predictor y arbol
  # Cada parte va por separado para que una falla en los datos o el arbol no haga perder los coeficientes
  captura$resumir <- function(modelo, datos, correlacion) {
    estructura <- modelo$modelStruct$corStruct
    variable_especie <- tryCatch(all.vars(formula(correlacion)), error = function(e) character(0))
    entrada <- tryCatch({
      marco <- model.frame(formula(modelo), data = as.data.frame(datos))
      especie <- if (length(variable_especie) == 1) as.character(as.data.frame(datos)[rownames(marco), variable_especie]) else rownames(marco)
      data.frame(especie = especie, respuesta = marco[[1]],
                 predictor = if (ncol(marco) == 2) marco[[2]] else NA,
                 stringsAsFactors = FALSE)
    }, error = function(e) {
      captura$errores <- c(captura$errores, paste("datos del modelo:", conditionMessage(e)))
      NULL
    })
    arbol <- tryCatch(attr(correlacion, "tree"), error = function(e) NULL)
    if (is.null(arbol)) arbol <- tryCatch(attr(estructura, "tree"), error = function(e) NULL)
    list(tabla = summary(modelo)$tTable,
         n = modelo$dims$N,
         p = modelo$dims$p,
         formula = paste(deparse(formula(modelo)), collapse = " "),
         correlacion = if (is.null(estructura)) "ninguna" else class(estructura)[1],
         entrada = entrada,
         arbol = arbol)
  }

  # El trazo corre dentro de gls y no ve este entorno, asi que le pasamos la captura por las opciones
  options(captura_macrodata = captura)

  # Cada vez que el equipo ajusta un gls, guardamos su resumen sin modificar su codigo
  trazo <- quote({
    .captura <- getOption("captura_macrodata")
    .captura$llamadas <- .captura$llamadas + 1
    .modelo <- returnValue()
    if (inherits(.modelo, "gls")) {
      .resumen <- tryCatch(.captura$resumir(.modelo, data, correlation), error = function(e) {
        .captura$errores <- c(.captura$errores, conditionMessage(e))
        NULL
      })
      if (!is.null(.resumen)) .captura$modelos[[length(.captura$modelos) + 1]] <- .resumen
    }
  })

  # gls existe en dos lugares: el namespace de nlme (para nlme::gls) y el paquete adjunto (para gls despues de library(nlme)).
  # Segun la version de R, trazar el namespace puede no alcanzar la copia adjunta, asi que revisamos y trazamos la que falte
  invisible(suppressMessages(trace("gls", where = asNamespace("nlme"), print = FALSE, exit = trazo)))
  adjunto <- as.environment("package:nlme")
  if (!inherits(get("gls", envir = adjunto), "functionWithTrace")) {
    invisible(suppressMessages(trace("gls", where = adjunto, print = FALSE, exit = trazo)))
  }

  estado <- tryCatch({
    source(script, local = globalenv(), echo = FALSE)
    "ok"
  }, error = function(e) paste("error:", conditionMessage(e)))

  # El script del equipo puede cambiar el directorio de trabajo, por eso archivo_captura es una ruta absoluta
  saveRDS(list(estado = estado, modelos = captura$modelos, llamadas = captura$llamadas, errores = captura$errores), archivo_captura)
})
