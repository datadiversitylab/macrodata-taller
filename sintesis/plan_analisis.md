# Plan de análisis de la síntesis

Este documento describe cómo vamos a sintetizar los análisis de los equipos de `MacroData`.

Estado: borrador. Commit de referencia: [completar al congelar con un commit final].

## La pregunta

Todos los equipos respondieron la misma pregunta con los mismos datos: ¿la altitud predice la masa corporal en Trochilidae? En esta carpeta, queremos saber cuánto cambia la respuesta según las decisiones analíticas de cada equipo, y qué parte de esa variación viene de decisiones justificables y qué parte de errores.

## Por qué este estudio es útil aunque venga de talleres

Todos los equipos tuvieron los mismos datos, la misma pregunta, la misma plantilla y los mismos instructores, y trabajaron el mismo día. Si los resultados varían bajo esas condiciones, lo que uno esperaria es que analistas sin esas restricciones varíen más. Por eso vamos a asumir que la variación que encontraremos es un límite inferior.

Los cuatro talleres (Barranquilla, Bogotá, Pasto y Quibdó) funcionan como cuatro corridas del mismo experimento en poblaciones distintas.

## Fecha de corte de los datos

Analizamos el repositorio tal como esté en la fecha de corte: [fecha a definir con Nati y Kathe]. Antes de esa fecha abrimos una sola ventana de corrección, igual para todos los equipos, anunciada en Mattermost: [fechas de la ventana van aqui]. Después del corte no aceptamos cambios.

## Qué entra y qué no en la sintesis

Cada carpeta dentro de `equipos/` se evalúa con las mismas reglas.

1. La carpeta pertenece a un equipo de estudiantes. Las carpetas de ejemplo de los instructores están listadas en `sintesis/carpetas_instructores.txt`.
2. Existe un script de análisis. Vamos a aceptar `analisis.R` sin importar mayúsculas.
3. Existe un `resultados.csv` entregado. Sin él no hay contra qué verificar la reproducción.
4. El script corre de principio a fin en una sesión limpia, dentro de un límite de tiempo.
5. El script ajusta un modelo del que se puede extraer el efecto de la altitud sobre la masa.
6. El resultado del reanálisis reproduce el resultado entregado, según la tolerancia definida abajo.

Los equipos que pasan las seis reglas entran a la síntesis. Cada equipo recibe una lista de observaciones que no lo excluyen, por ejemplo un nombre de equipo que no coincide con la carpeta, un `resultados.csv` guardado con punto y coma, un README faltante o un texto de la plantilla sin reemplazar. Todo esto queda en `sintesis/inventario_equipos.csv`, con una fila por carpeta.

La inclusión en la síntesis no es lo mismo que la autoría. Los requisitos de autoría siguen siendo los del README del repositorio, incluido el formulario de decisiones.

## Reanálisis

Cada script se corre con `Rscript --vanilla` dentro de una copia temporal del repositorio, desde la raíz. Ninguna carpeta de los equipos se modifica.

Durante la corrida capturamos directamente el último modelo ajustado con `nlme::gls`, usando `trace()`, sin tocar el código del equipo. De ese modelo tomamos el estimado, el error estándar, el valor t, los grados de libertad y el número real de especies. El `resultados.csv` entregado se usa solo para verificar la reproducción. Antes de correr revisamos todos los scripts para identificar los que ajustan su modelo con otra función o resumen varios árboles, y definimos una regla para cada caso antes de verlos correr.

Un resultado se considera reproducido si el estimado del reanálisis difiere del entregado en menos del 1% de su error estándar. Usamos la misma tolerancia para decidir si dos equipos llegaron al mismo resultado.

Varios scripts resuelven politomías al azar con `multi2di()` sin fijar una semilla. En esos casos el script se corre 10 veces. Se considera reproducido si el estimado entregado cae dentro del rango de las 10 corridas, y la falta de semilla queda como observación.

Cada script tiene un límite de 30 minutos. Si un script necesita internet y la descarga falla, lo registramos como falla de infraestructura, lo reintentamos y no lo contamos como falla del equipo.

## Tamaño del efecto

Convertimos el resultado de cada equipo a Zr, igual que Gould et al. A partir del valor t y los grados de libertad del modelo:

r = signo(t) × √(t² / (t² + gl))

Zr = ½ ln[(1 + r) / (1 − r)], con varianza 1 / (n − 3)

Los grados de libertad son n menos el número de coeficientes del modelo. Zr no depende de las unidades de la altitud ni de la transformación de la masa, así que nos deja comparar equipos que reportaron la pendiente por metro, usaron raíz cúbica o raíz cuadrada. Como viene de un PGLS, Zr es una correlación parcial ajustada por filogenia y no una correlación cruda. Lo decimos así en el manuscrito.

## Rutas de decisión y talleres

Los equipos cuyo reanálisis da el mismo resultado, dentro de la tolerancia, comparten una ruta de decisión, aunque su código se vea distinto. Esto evita que una misma ruta cuente varias veces como si fueran análisis independientes.

Los equipos de un mismo taller escucharon las mismas explicaciones, así que tampoco son independientes. Ambas cosas las modelamos con efectos aleatorios.

## Codificación de decisiones y errores

No usamos `decisiones.csv` en el análisis. Las decisiones se codifican a partir de lo que hace cada script, porque el código es lo que produjo el número y los formularios muchas veces no coincidían con el código.

La codificación queda en `sintesis/codificacion.csv`, con una fila por equipo y estas columnas, todas con categorías pre-definidas:

| Columna | Categorías |
| --- | --- |
| `arbol` | McGuire, McTavish, Jetz-Hackett, Jetz-Ericson |
| `muestra_arboles` | uno, posterior |
| `masa` | Average Mass, machos, hembras, punto medio sin sexar |
| `transformacion` | ninguna, log, raíz cuadrada, otra |
| `altitud` | NormMin, NormMax, punto medio Norm, punto medio Xmin-Xmax, otra |
| `letras_LFM` | descartar, punto medio, otra |
| `modelo` | Browniano, Pagel, OU, otro |
| `errores` | lista de códigos del libro de códigos, o ninguno |

Antes de codificar escribimos un libro de códigos con definiciones, valores permitidos, ejemplos y la lista cerrada de tipos de error. Distinguimos una decisión justificable, como usar NormMax en vez del punto medio, de un error, como llamar log a una raíz cuadrada o reportar el tamaño de muestra antes de empatar con el árbol.

Un primer borrador se genera de forma automática a partir del código (qué archivo `.tre` lee, qué estructura de correlación usa, qué transformación aplica). Dos personas lo revisan y corrigen de forma independiente, sin ver el estimado de cada equipo y sin codificar a su propio equipo. Reportamos el acuerdo entre las dos con el alfa de Krippendorff. Los desacuerdos se resuelven conversando y la resolución queda registrada. El script de síntesis rechaza cualquier valor que no esté entre las categorías permitidas.

## Análisis

**1. Inventario y reproducción.** Una fila por carpeta, con su estado, la razón de exclusión si la hay y sus observaciones. Reportamos cuántos equipos entregaron, cuántos corrieron y cuántos reprodujeron su resultado.

**2. Metaanálisis principal.** Un modelo de efectos aleatorios sobre Zr en `metafor`, con REML y pesos por la inversa de la varianza:

```r
rma.mv(zr, vi, random = list(~ 1 | taller, ~ 1 | ruta), data = efectos)
```

Reportamos el Zr combinado y su equivalente en r, la varianza de cada componente (taller y ruta), I² y el intervalo de predicción al 95%. Como en Gould et al., usamos I² solo como referencia, porque supone muestras independientes y todos los equipos usaron los mismos datos. El intervalo de predicción responde de forma más directa qué encontraría otro equipo en las mismas condiciones. Con cuatro talleres, la varianza entre talleres queda mal estimada y lo decimos.

**3. Multiverso.** Recorremos todas las combinaciones de las opciones que la plantilla del taller ofrecía a los estudiantes, con el mismo código para todas:

| Decisión | Opciones |
| --- | --- |
| Árbol | McGuire, McTavish, Jetz-Hackett (50 árboles), Jetz-Ericson (50 árboles) |
| Masa | Average Mass, machos, hembras, punto medio sin sexar |
| Transformación | ninguna, log, raíz cuadrada |
| Altitud | NormMin, NormMax, punto medio Norm, punto medio Xmin-Xmax |
| Letras L, F, M | descartar, punto medio |
| Modelo | Browniano, Pagel, OU |

Son 288 combinaciones por árbol. Con los 102 árboles son cerca de 29,000 ajustes. Para las dos fuentes de Jetz guardamos el resultado de cada árbol (lo que obtendría un equipo que usa uno solo) y también lo combinamos con las reglas de Rubin (lo que obtendría un equipo que usa la posterior). El empate de nombres es exacto, las politomías se resuelven con `multi2di()` con semilla fija y las ramas de longitud cero se reemplazan por 1e-8.

Antes de correr todo medimos cuánto tarda un ajuste con el árbol de McGuire. Si el total no es viable, reducimos el número de árboles de Jetz con una regla fija (por ejemplo, los primeros k árboles de cada archivo), decidida antes de ver los resultados y registrada aquí. Los ajustes que no convergen se registran y reportamos qué fracción falló en cada opción.

Después ubicamos a cada equipo en la combinación que le corresponde según `codificacion.csv`. Los equipos con alguna decisión por fuera de este espacio, como la raíz cúbica, se marcan como fuera del espacio de la plantilla.

**4. Curva de especificación.** Los resultados de los equipos ordenados de menor a mayor, con sus decisiones y errores codificados debajo. Con el número de equipos que tenemos, una metarregresión por decisión no tendría poder. La curva muestra la misma estructura sin pretender significancia.

**5. Sensibilidad.** Repetimos el metaanálisis principal en estas variantes: el taller como efecto fijo en vez de aleatorio; quitando un equipo a la vez; sin los equipos con menos de 30 especies; sin los dos valores más altos y los dos más bajos de Zr, como en Gould et al.; sin los equipos con errores codificados; y contando cada equipo por separado en vez de agruparlos por ruta.

**6. Pendientes crudas.** Para los equipos que modelaron el logaritmo de la masa contra la altitud en kilómetros, reportamos la pendiente en una tabla suplementaria. Zr es la comparación correcta entre equipos, pero es difícil de leer en términos biológicos.

## Lo que no hacemos

- No usamos `decisiones.csv`, por las razones de la sección de codificación. Con eso también dejamos de lado el análisis de decisiones tomadas antes y después de ver los resultados.

- No calculamos predicciones fuera de la muestra, como hicieron Gould et al. Nunca se las pedimos a los equipos, y calcularlas nosotros exigiría modificar sus scripts. Además, los equipos resumieron la altitud de formas distintas, así que los mismos percentiles corresponden a altitudes distintas.

- No hay calificaciones de pares. Gould et al. las usaron para explicar desviaciones, no como pesos. Nosotros no planeamos una ronda de revisión.

- No controlamos por experiencia. Todos los equipos eran principiantes, y eso enmarca el estudio en vez de ser algo a controlar. No recogimos el tamaño de los equipos, la experiencia previa ni la etapa de formación, y no los vamos a pedir ahora.

## Ética y autoría

Los estudiantes son a la vez coautores y objeto de estudio, y el manuscrito va a reportar errores. Por eso los errores se reportan en agregado o con códigos de equipo que no se puedan vincular a nombres. Antes de publicar consultamos con el comité de ética de la University of Arizona si el estudio requiere revisión o una determinación de exención: [estado de la consulta por definir].

## Entorno de la síntesis

El código de la síntesis está en base R hasta donde sea razonable. Las dependencias son `ape`, `nlme` y `metafor`, y se agregan `geiger` o `phytools` solo si el multiverso las necesita. Fijamos versiones con `renv` y registramos `sessionInfo()` en cada salida. Todas las salidas quedan en `sintesis/`.

## Limitaciones conocidas

- Todos los equipos usaron los mismos datos, así que sus estimados no son independientes y el error estándar del efecto combinado es demasiado pequeño. La heterogeneidad entre equipos es el resultado que importa.

- Cuatro talleres son pocos para estimar bien la varianza entre talleres.

- El multiverso solo cubre el empate exacto de nombres. La sinonimia manual es un juicio humano que no se puede enumerar.

