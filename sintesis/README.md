# Síntesis de los análisis de los equipos

Esta carpeta tiene el código que reúne los análisis de todos los equipos de `MacroData`. Lo que se hace y por qué está en `plan_analisis.md`. Cómo se codifican las decisiones de cada equipo está en `libro_codigos.md`. Este README explica cómo correr todo.

## Antes de empezar

Todo se corre desde la raíz del repositorio, no desde esta carpeta.

La síntesis usa `ape`, `nlme` y `metafor`. Los scripts de los equipos usan además `msm`, `ggplot2` y `MASS`. Si alguno falta en la máquina que corre la síntesis, el equipo queda marcado como "revisar" y no como excluido, pero conviene instalarlos antes:

```r
install.packages(c("ape", "nlme", "metafor", "msm", "ggplot2", "MASS", "renv"))
renv::init()
```

`renv::init()` deja un registro de las versiones exactas en `renv.lock`. Hay que agregarlo al repositorio junto con los resultados.

## Los pasos

| Script | Qué hace | Lee | Escribe |
| --- | --- | --- | --- |
| `01_inventario.R` | Aplica las seis reglas de inclusión. Vuelve a correr el script de cada equipo en una copia limpia del repositorio y verifica que reproduzca su resultado | `equipos/`, `carpetas_instructores.txt` | `inventario_equipos.csv`, `efectos_reanalisis.csv`, `info_inventario.txt`, `reanalisis/` |
| `02_borrador_codificacion.R` | Construye el borrador de la codificación comparando lo que entró al modelo de cada equipo con todas las opciones posibles | `inventario_equipos.csv`, `reanalisis/`, `datos/` | `codificacion_borrador.csv`, `codificacion_codificador_A.csv`, `codificacion_codificador_B.csv` |
| Paso manual | Dos personas revisan el borrador por separado, cada una en su hoja | `libro_codigos.md` | Las dos hojas completas |
| `03_acuerdo_codificacion.R` | Calcula el alfa de Krippendorff, lista los desacuerdos y escribe la codificación final cuando estén resueltos | Las dos hojas, `desacuerdos_codificacion.csv` | `acuerdo_codificacion.csv`, `desacuerdos_codificacion.csv`, `codificacion.csv` |
| `04_efectos.R` | Convierte cada resultado a Zr y agrupa en rutas de decisión a los equipos que llegaron al mismo resultado | `efectos_reanalisis.csv`, `codificacion.csv` | `efectos.csv` |
| `05_metaanalisis.R` | Metaanálisis principal con taller y ruta como efectos aleatorios, y las variantes de sensibilidad | `efectos.csv` | `resultados/` |
| `06_multiverso.R` | Ajusta todas las combinaciones del espacio de la plantilla y ubica a cada equipo dentro | `datos/`, `categorias.R`, `efectos.csv` | `multiverso/`, `resultados/` |
| `07_figuras_tablas.R` | Figuras y tablas para el manuscrito y el suplemento | Las salidas anteriores | `figuras/`, `resultados/` |

`00_correr_todo.R` corre todos los pasos en orden y se detiene donde hace falta trabajo manual. `correr_equipo.R` lo usa el paso 1 y no se corre a mano. `categorias.R` define una sola vez las categorías de la codificación y el espacio del multiverso.

## Pasos que toman tiempo

El paso 1 corre cada script hasta 10 veces cuando el script tiene un paso aleatorio sin semilla, con un límite de 30 minutos por corrida. Cada corrida queda guardada en `reanalisis/`. Si el script se interrumpe, al volver a correrlo sigue donde iba. Para empezar de cero, se cambia `rehacer <- TRUE`.

El paso 6 es el más largo. La primera vez se corre con `prueba_tiempo <- TRUE`, que ajusta solo el árbol de McGuire y estima cuántas horas tomaría todo. Si el tiempo no es viable, se reduce `arboles_jetz` siguiendo la regla del plan, se registra la decisión en `plan_analisis.md` antes de ver resultados y se cambia `prueba_tiempo <- FALSE`. Cada árbol ajustado queda guardado en `multiverso/`, así que también se puede interrumpir y seguir. En macOS y Linux se puede usar más de un núcleo con `nucleos`.

## Qué revisar en cada salida

Después del paso 1, la consola lista los equipos incluidos, los que requieren revisión manual y los excluidos, cada uno con su regla y su razón. Los que quedan en "revisar" necesitan una regla propia antes de seguir, y esa regla se escribe en el plan.

Después del paso 6, `resultados/multiverso_ubicacion_equipos.csv` compara el Zr de cada equipo con el de la misma combinación en el multiverso. Si un equipo está dentro del espacio de la plantilla y la diferencia no es cercana a cero, hay algo en su análisis que la codificación no capturó (por ejemplo, una sinonimia manual de nombres). Vale la pena mirar esos casos.

## Lo que no se sube al repositorio

`reanalisis/` y `multiverso/` tienen las corridas intermedias y pueden pesar bastante. Se pueden regenerar con el código. Las hojas de cada persona que codifica sí se suben, porque son parte del registro.

Los resultados y las figuras usan códigos de equipo (T01, T02...) ordenados por Zr y no por carpeta. Como el repositorio es público y las carpetas de los equipos también, esos códigos no garantizan anonimato. Los errores se reportan en agregado en el manuscrito.
