# Libro de códigos

Este libro define cómo se codifica cada análisis en `codificacion.csv`. Lo escribimos antes de codificar y no lo cambiamos durante la codificación. Si una situación no está cubierta, se codifica como `otra` u `otro` y se describe en la columna `notas`.

## Qué se codifica

Se codifica lo que entró al modelo que reportó el equipo, no lo que el equipo dijo que hizo. El script `sintesis/02_borrador_codificacion.R` deja un borrador construido a partir de los datos que entraron a ese modelo durante el reanálisis, con la evidencia de cada valor. El trabajo de quien codifica es confirmar o corregir ese borrador leyendo el script del equipo, y registrar los errores.

Quien codifica no abre `resultados.csv`, `inventario_equipos.csv` ni `efectos_reanalisis.csv`, y no mira la figura del equipo. Así el resultado no influye en si algo se llama decisión o error. Nadie codifica a su propio equipo.

## Decisión o error

Una decisión es una opción defendible que el código ejecuta tal como el equipo la describe en su código, sus comentarios o su README. Usar NormMax en vez del punto medio es una decisión. Convertir la letra M a 2000 m en vez de 1500 m también lo es, aunque no sea la opción de la plantilla.

Un error es algo que hace que el código no haga lo que el equipo describe, o que cambia los datos que entran al modelo sin que el equipo lo sepa. La pregunta para decidir es siempre la misma: ¿el equipo habría hecho esto si lo hubiera visto?

## Columnas

| Columna | Valores permitidos | Cómo se decide |
| --- | --- | --- |
| `carpeta` | nombre de la carpeta | Lo llena el borrador |
| `arbol` | McGuire, McTavish, Jetz-Hackett, Jetz-Ericson, otro | El árbol cuyas puntas y longitudes de rama coinciden con el árbol del modelo |
| `muestra_arboles` | uno, posterior | posterior si el equipo ajustó el mismo modelo sobre varios árboles y resumió los resultados |
| `masa` | Average Mass, machos, hembras, punto medio sin sexar, otra | La columna de masa que entró al modelo. Machos, hembras y sin sexar son el punto medio entre el mínimo y el máximo de ese grupo |
| `transformacion` | ninguna, log, raiz cuadrada, otra | La transformación aplicada a la masa. Logaritmo natural es log. Raíz cúbica o log10 son otra |
| `altitud` | NormMin, NormMax, punto medio Norm, Xmin, Xmax, punto medio Xmin-Xmax, Elevational Range, otra | El resumen de altitud que entró al modelo |
| `unidad_altitud` | m, km, otra | Unidad del predictor. Es descriptiva y no cuenta como decisión |
| `letras_LFM` | descartar, punto medio, otra, no aplica | Qué pasó con las especies cuyo límite es L, F o M. punto medio es L = 250, F = 750, M = 1500. no aplica si la columna usada no tiene letras |
| `modelo` | Browniano, Pagel, OU, otro | La estructura de correlación del modelo reportado |
| `errores` | códigos de la tabla de abajo separados por barra vertical, o ninguno | Ver abajo |
| `notas` | texto libre | Todo lo que se codifique como otra u otro, y cualquier duda |

## Errores

| Código | Error | Ejemplo |
| --- | --- | --- |
| E1 | La respuesta que reporta el equipo no corresponde a la transformación que aplicó | El código aplica `sqrt()` y el equipo reporta log(masa corporal) |
| E2 | El tamaño de muestra reportado no corresponde al del modelo | Se reporta el número de especies antes de empatar con el árbol |
| E3 | El predictor que describe el equipo no corresponde a la altitud que entró al modelo | El README dice punto medio y el modelo usa NormMax |
| E4 | Una operación cambia los datos de una forma que el equipo no buscaba | `datos[-is.na(x), ]` en vez de `datos[!is.na(x), ]`, o `(x + x) / 2` como punto medio |
| E5 | Las especies de los datos no corresponden a las puntas del árbol en el modelo | Nombres que no están en el árbol o datos ordenados distinto al árbol sin usar `form` |
| E6 | Otro error | Describir en notas |

El borrador marca E1, E2 y E5 cuando los puede detectar solo. Quien codifica los confirma o los quita, y agrega E3, E4 y E6 leyendo el código.

## Cómo codificar

1. Abrir la hoja propia: `sintesis/codificacion_codificador_A.csv` o `sintesis/codificacion_codificador_B.csv`. Cada persona trabaja solo en la suya y no mira la otra.
2. Para cada fila, leer la columna `evidencia` y abrir el script del equipo.
3. Si el valor del borrador coincide con lo que hace el código, dejarlo. Si no, cambiarlo por uno de los valores permitidos.
4. Revisar el código buscando los errores de la tabla y escribir sus códigos en `errores`.
5. Escribir `si` en `revisado` cuando la fila esté terminada.

Cuando las dos hojas estén completas, `sintesis/03_acuerdo_codificacion.R` calcula el acuerdo entre las dos personas y lista los desacuerdos. Los desacuerdos se resuelven conversando y la resolución queda escrita en `codificacion.csv`.
