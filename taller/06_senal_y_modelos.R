# Dia 2, bloque 1. Señal filogenetica y modelos de evolucion

#ggtree para plotar arboles lindos
#treedata.table emparejar matrices y filogenias
#phruta nombrar matrices filogeneticas
#lamda e suna forma de cuantificar señal filogenetica, si hay alta señal es que sigue
#bien la estructura del arbol filogenetico
#si se parece a un movimiento borwniano no hay señal...
#hay una forma grafica de ver lo que está pasando en una filogenetica...

#en especies hermanas la independecia no se asocia en terminos de ancestros sino de divergencia
#Contrastes independientes usa especies hermanas, se pierden datos porque no todo se analiza,
#En contrastes independientes se estima solamente la pendiente, el intercepto siempre es cero eso es consecuencia que ya se han estandarizado
#los valores en cada uno de los contrastes
#bayestraits.... 


library(ape)
library(geiger) #Nombres
library(phytools) #aic, las graficas, señan filogenetica con phylosig

load("datos/colibries_listo.RData")

all(rownames(datos) == arbol$tip.label) #mirar si las seucencias coincidan

datos$log_masa <- log(datos$masa) #sacar el log de la masa

# phylosig necesita un vector con nombres, no una columna suelta
masa <- setNames(datos$log_masa, rownames(datos)) #asignar los nombres a los datos
#la masa sin que sea un dataframe, se nombre le vector 
altitud <- setNames(datos$altitud, rownames(datos))


# --- Señal filogenetica ------------------------------------------------------

# Cuanto se parecen las especies emparentadas
phylosig(arbol, masa, method = "lambda", test = TRUE)#si tiene señal filogenetica,
#el argumento test sirve para tener le valor p y el LR
phylosig(arbol, masa, method = "K", test = TRUE)#
phylosig(arbol, altitud, method = "K", test = TRUE)#
phylosig(arbol, altitud, method = "lambda", test = TRUE)

# Lambda va de 0 a 1. Uno es movimiento browniano puro, cero es ninguna señal

# Verlo ayuda mas que el numero
contMap(arbol, masa, fsize = 0.1)
contMap(arbol, altitud, fsize = 0.1)


# --- Modelos de evolucion de caracteres continuos ----------------------------

# Movimiento browniano. Deriva al azar
bm <- fitContinuous(arbol, masa, model = "BM")

# Ornstein-Uhlenbeck. Hay un optimo que atrae al rasgo
ou <- fitContinuous(arbol, masa, model = "OU")

# Early burst. Los cambios grandes ocurrieron temprano en la radiacion
eb <- fitContinuous(arbol, masa, model = "EB")

bm$opt$aicc
ou$opt$aicc
eb$opt$aicc

comparacion <- data.frame(
  modelo = c("BM", "OU", "EB"),
  aicc = c(bm$opt$aicc, ou$opt$aicc, eb$opt$aicc)
)
comparacion[order(comparacion$aicc), ]

# Diferencias de AICc menores a 2 no distinguen entre modelos


# --- Reconstruccion del estado ancestral -------------------------------------
#los numero que s even correpsonden al valor ancestral de la masa o altitud
ancestral <- ace(masa, arbol, type = "continuous")
ancestral <- ace(altitud, arbol, type = "continuous")

head(ancestral$ace)

plot(arbol, cex = 0.1, col = "red", no.margin = TRUE)
nodelabels(round(ancestral$ace, 1), cex = 0.25,, col = "red", frame = "none")


# --- Contrastes independientes -----------------------------------------------

# La forma mas intuitiva de ver que hace la correccion filogenetica
dev.off()
cm <- pic(masa, multi2di(arbol))
ca <- pic(altitud, multi2di(arbol))


plot(ca, cm, pch = 16, xlab = "Contrastes de altitud", ylab = "Contrastes de log masa")
abline(h = 0, v = 0, col = "gray70")
abline(lm(cm ~ ca - 1))
# La regresion sobre contrastes va sin intercepto
summary(lm(cm ~ ca - 1))

