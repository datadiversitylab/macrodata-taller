# Categorias de la codificacion y espacio del multiverso
# Se definen una sola vez aqui y las usan 03_acuerdo_codificacion.R y 06_multiverso.R
# Deben coincidir con sintesis/libro_codigos.md
# Los comentarios van sin tildes para evitar problemas de codificacion entre sistemas

categorias <- list(
  arbol = c("McGuire", "McTavish", "Jetz-Hackett", "Jetz-Ericson", "otro"),
  muestra_arboles = c("uno", "posterior"),
  masa = c("Average Mass", "machos", "hembras", "punto medio sin sexar", "otra"),
  transformacion = c("ninguna", "log", "raiz cuadrada", "otra"),
  altitud = c("NormMin", "NormMax", "punto medio Norm", "Xmin", "Xmax", "punto medio Xmin-Xmax", "Elevational Range", "otra"),
  unidad_altitud = c("m", "km", "otra"),
  letras_LFM = c("descartar", "punto medio", "otra", "no aplica"),
  modelo = c("Browniano", "Pagel", "OU", "otro")
)

codigos_error <- c("E1", "E2", "E3", "E4", "E5", "E6")

# Opciones que la plantilla del taller ofrecia a los estudiantes. Es el espacio que recorre el multiverso
espacio_multiverso <- list(
  arbol = c("McGuire", "McTavish", "Jetz-Hackett", "Jetz-Ericson"),
  masa = c("Average Mass", "machos", "hembras", "punto medio sin sexar"),
  transformacion = c("ninguna", "log", "raiz cuadrada"),
  altitud = c("NormMin", "NormMax", "punto medio Norm", "punto medio Xmin-Xmax"),
  letras_LFM = c("descartar", "punto medio"),
  modelo = c("Browniano", "Pagel", "OU")
)
