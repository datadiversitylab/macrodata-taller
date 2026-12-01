# Dia 2, bloque 3. Tu proyecto
# Copia este archivo a equipos/tu-ciudad-tu-equipo/analisis.R y trabaja alli
# Cada DECISION es una fila de decisiones.csv. Escribela cuando la tomes

# Nombre 1: [Kevin Daniel Martinez]
# Nombre 2: [Diana Hernandez]

library(ape)
library(nlme)

# Ciudades: bogota, barranquilla, pasto, quibdo

equipo <- "pasto-equipo13" # Tienes que modificar la ciudad y el numero
salida <- file.path("equipos", equipo)

datos <- read.csv("datos/birdbase/birdbase.csv", check.names = FALSE, stringsAsFactors = FALSE)
colibries <- datos[datos$`Family IOC 15.1` == "Trochilidae", ]


# --- DECISION 1. Que columna de masa -----------------------------------------
# Average Mass, solo machos, solo hembras, punto medio de minimo y maximo
# ind sin sexar y se saca el promedio de maximo y minimo

spp_av <- c()
for(i in seq_along(colibries[,1])){
  spp_av[i] <- mean(c(colibries$`Male MaxMass`[i], colibries$`Female MaxMass`[i], 
                      colibries$`Male MinMass` [i], colibries$`Female MinMass` [i]), na.rm = TRUE)
}

masa <- spp_av
masa
# --- DECISION 2. Transformar o no --------------------------------------------
# Sin transformar, logaritmo, raiz cuadrada

log_masa <- log(masa)
hist(log_masa)
# --- DECISION 3. Como resumir la altitud -------------------------------------
# NormMin, NormMax, punto medio del rango normal, punto medio de Xmin y Xmax


# --- DECISION 4. Especies con L, F o M ---------------------------------------
# Descartar, convertir al punto medio, imputar, tratar como categorica

convertir_altitud <- function(x) {
  x <- trimws(as.character(x))
  equivalencias <- c(L = 250, F = 750, M = 1500)
  numerico <- suppressWarnings(as.numeric(x))
  letra <- x %in% names(equivalencias)
  numerico[letra] <- equivalencias[x[letra]]
  numerico
}

norm_min <- convertir_altitud(colibries$NormMin)
norm_max <- convertir_altitud(colibries$NormMax)
altitud <- (norm_min + norm_max)/2

#!xmin <- convertir_altitud(colibries$Xmin)
#xmax <- convertir_altitud(colibries$Xmax)
#puntomedio_x <- (xmin + xmax) / 2
#altitud <- (puntomedio_normal + puntomedio_x)/ 2 

altitud
colibries$"Scientific Name" <- colibries$`Latin (BirdLife > IOC > Clements>AviList)`

tabla <- data.frame(
  especie = colibries$`Scientific Name`,
  log_masa = log_masa,
  altitud_km = altitud / 1000,
  stringsAsFactors = FALSE
)

tabla 
tabla_completa <- tabla[complete.cases(tabla$log_masa,
                                       tabla$altitud_km,
                                       tabla$especie), ]

# Cantidad de NA por columna
colSums(is.na(tabla_completa))

# Cantidad de filas eliminadas
nrow(tabla) - nrow(tabla_completa)

is.na (tabla)


# --- DECISION 5. Que arbol ---------------------------------------------------
# McGuire et al. 2014, rtrees con Jetz et al. 2012, megatree de McTavish 2025
# Y si usas uno solo o una muestra de la posterior

arbol <- read.tree("datos/arboles/McGuire.tre")


library(ape)
library(geiger)

# arbol_mcguire: tu objeto phylo
tabla_completa$especie_arbol <- gsub(" ", "_", tabla_completa$especie)

arbol_mcguire <- read.tree("datos/arboles/McGuire.tre")
plot(arbol_mcguire)
chequeo <- name.check(arbol_mcguire,
                      data.names = tabla_completa$especie_arbol)

length(chequeo$data_not_tree)   # especies  que NO están en el árbol
length(chequeo$tree_not_data)   # especies del árbol que no tienes en la tabla



# --- DECISION 7. Como empatar los nombres ------------------------------------
# Exacto, sinonimia manual con una lista taxonomica, busqueda difusa

library(ape)

# Cargar la filogenia original
arbol_mcguire <- read.tree("datos/arboles/McGuire.tre")

# Crear una copia del árbol
arbol_mcguire_limpio <- arbol_mcguire

# Conservar únicamente género y epíteto específico
arbol_mcguire_limpio$tip.label <- sub(
  "^([^.]+)\\.([^.]+).*",
  "\\1_\\2",
  arbol_mcguire$tip.label
)

# Comprobar los nombres corregidos
head(arbol_mcguire_limpio$tip.label)


# Estandarizar los nombres de la tabla
tabla_completa$especie_arbol <- gsub(
  " ", "_", trimws(tabla_completa$especie)
)

# Especies compartidas
en_ambos <- intersect(
  arbol_mcguire_limpio$tip.label,
  tabla_completa$especie_arbol
)

# Especies que no empataron
no_empataron <- setdiff(
  tabla_completa$especie_arbol,
  arbol_mcguire_limpio$tip.label
)

# Resultados
length(en_ambos)
length(no_empataron)
no_empataron

tabla_completa$especie_arbol <- gsub(" ", "_", tabla_completa$especie)
en_ambos <- intersect(arbol$tip.label, tabla$especie_arbol)

no_empataron <- setdiff(tabla$especie_arbol, arbol$tip.label)
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
write.csv(data.frame(especie = no_empataron), file.path(salida, "nombres_sin_empatar.csv"), row.names = FALSE)

salida
dir.exists(salida)


# ver si quedaron bien empatadas 
# Especies presentes en ambos objetos
en_ambos <- intersect(arbol$tip.label, 
                      tabla_completa$especie_arbol)

length(en_ambos)

# Especies de la tabla que no están en el árbol
setdiff(tabla_completa$especie_arbol, arbol$tip.label)

# Especies del árbol que no están en la tabla
setdiff(arbol$tip.label, tabla_completa$especie_arbol)

#=================== Probar otro arbol  McTavish===========================
arbol <- read.tree("datos/arboles/McTavish.tre")
plot(arbol)


tabla_completa$especie_arbol <- gsub(" ", "_", tabla_completa$especie)
en_ambos <- intersect(arbol$tip.label, tabla_completa$especie_arbol)

no_empataron <- setdiff(tabla_completa$especie_arbol, arbol$tip.label)
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
write.csv(data.frame(especie = no_empataron), file.path(salida, "nombres_sin_empatar.csv"), row.names = FALSE)


# Especies de la tabla que no están en el árbol
setdiff(tabla_completa$especie_arbol, arbol$tip.label)

# Especies del árbol que no están en la tabla
setdiff(arbol$tip.label, tabla_completa$especie_arbol)

# --- DECISION 8. Que especies excluir ----------------------------------------
# Casos completos, imputacion por genero, imputacion filogenetica

arbol <- drop.tip(arbol, setdiff(arbol$tip.label, tabla_completa$especie_arbol))
rownames(tabla_completa) <- tabla_completa$especie_arbol
tabla_completa <- tabla_completa[arbol$tip.label, ]

# Sin este TRUE nada de lo que sigue sirve
all(rownames(tabla_completa) == arbol$tip.label)


# --- DECISION 6. Politomias y ramas de longitud cero -------------------------
# Resolver al azar, colapsar, dejarlas, reemplazar los ceros
# Revisar el arbol antes de confiar en el
is.rooted(arbol) # te dice si el arbol tiene raiz o no
is.binary(arbol) # te dice si el arbol es binario
is.ultrametric(arbol) # te dice si es ultrametrico o no
any(arbol$edge.length == 0)  #algun valor es verdadero


if (!is.binary(arbol)) arbol <- multi2di(arbol)
arbol$edge.length[arbol$edge.length == 0] <- 1e-8

# --- Señal filogenetica ------------------------------------------------------
library(ape)
library(phytools)

# Especies compartidas
en_ambos <- intersect(arbol$tip.label,
                      tabla_completa$especie_arbol)

# Podar la filogenia
arbol_final <- keep.tip(arbol, en_ambos)

# Filtrar la tabla
tabla_final <- tabla_completa[
  tabla_completa$especie_arbol %in% en_ambos, ]

# Verificar que no existan especies duplicadas
stopifnot(anyDuplicated(tabla_final$especie_arbol) == 0,
          anyDuplicated(arbol_final$tip.label) == 0)

# Ordenar la tabla según la filogenia
tabla_final <- tabla_final[
  match(arbol_final$tip.label, tabla_final$especie_arbol), ]

# Recuperar la masa transformada
log_masa_final <- tabla_final$log_masa

# Asignar los nombres de las especies
names(log_masa_final) <- tabla_final$especie_arbol


# Cuanto se parecen las especies emparentadas ------ MASA -------
phylosig(arbol_final, log_masa_final, method = "lambda", test = TRUE) #mas cerca a 1 mejor
phylosig(arbol_final, log_masa_final, method = "K", test = TRUE) # valor de comparacion

# lamda = 0.984552 
# K= 0.898702 


# Verlo ayuda mas que el numero
contMap(arbol_final, log_masa_final, fsize = 0.3)

# --- Modelos de evolucion de caracteres continuos ----------------------------

# Movimiento browniano. Deriva al azar
bm <- fitContinuous(arbol_final, log_masa_final, model = "BM")

# Ornstein-Uhlenbeck. Hay un optimo que atrae al rasgo
ou <- fitContinuous(arbol_final, log_masa_final, model = "OU")

# Early burst. Los cambios grandes ocurrieron temprano en la radiacion
eb <- fitContinuous(arbol_final, log_masa_final, model = "EB")

bm$opt$aicc 
ou$opt$aicc 
eb$opt$aicc 

comparacion <- data.frame(
  modelo = c("BM", "OU", "EB"),
  aicc = c(bm$opt$aicc, ou$opt$aicc, eb$opt$aicc)
)
comparacion[order(comparacion$aicc), ]
# modelo     aicc
#1     BM 50.22104
#2     OU 52.01696
#3     EB 52.28849

# --- DECISION 9. Que modelo --------------------------------------------------
# corBrownian, corPagel, corMartins, modelo mixto. Y si incluyes error de medicion



modelo <- gls(log_masa ~ altitud_km,
              correlation = corBrownian(1, phy = arbol_final, form = ~especie_arbol),
              data = tabla_final, method = "ML")

summary(modelo)


# --- Guardar -----------------------------------------------------------------

coeficientes <- summary(modelo)$tTable
intervalo <- confint(modelo)

resultados <- data.frame(
  equipo = equipo,
  respuesta = "log(masa corporal)",
  predictor = "Normin y Normax - Promedio",
  estimado = coeficientes["altitud_km", "Value"],
  error_estandar = coeficientes["altitud_km", "Std.Error"],
  ic_inferior = intervalo["altitud_km", 1],
  ic_superior = intervalo["altitud_km", 2],
  valor_p = coeficientes["altitud_km", "p-value"],
  n = nrow(tabla),
  modelo = "Modelo de movimiento Browniano (corBrownian)",
  arbol = "Arbol McTavish 2025 - habia mayor representatividad",
  stringsAsFactors = FALSE
)

write.csv(resultados, file.path(salida, "resultados.csv"), row.names = FALSE)

png(file.path(salida, "figura.png"), width = 1400, height = 1200, res = 200)
plot(tabla$altitud_km, tabla$log_masa, pch = 16, col = rgb(0, 0, 0, 0.5),
     xlab = "Altitud (km)", ylab = "log masa (g)", main = equipo)
abline(coef(modelo), lwd = 2)
dev.off()

writeLines(capture.output(sessionInfo()), file.path(salida, "sessionInfo.txt"))

# Guarda este archivo como analisis.R tu carpeta de trabajo. Este es el path
file.path(salida, "analisis.R")

# Ahora copiamos el template de decisiones.csv a tu capeta. No olvides llenarlo
file.path(salida, "decisiones.csv")

# Copia a tu path y modifica el README.md
file.path(salida, "README.md")
file.path("equipos/pasto-equipo13/README.md")



