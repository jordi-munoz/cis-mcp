# Guía de uso de cis-mcp

cis-mcp conecta un asistente de inteligencia artificial, como Claude, con las encuestas del Centro de Investigaciones Sociológicas (CIS). Preguntas en lenguaje corriente y el asistente busca en el catálogo, lee los cuestionarios y las fichas técnicas, y calcula porcentajes, medias y tendencias a partir de los microdatos.

Esta guía es para quien quiere usarlo en su investigación, su docencia o su trabajo. No hace falta saber programar, salvo copiar unas pocas líneas en R para instalarlo.

Es un proyecto independiente: no está afiliado al CIS ni cuenta con su respaldo. Está en desarrollo y puede cambiar.

**Contenido**

1. [Instalación](#1-instalación)
2. [Los microdatos: dos maneras de obtenerlos](#2-los-microdatos-dos-maneras-de-obtenerlos)
3. [Qué puedes preguntar](#3-qué-puedes-preguntar)
4. [Cómo leer los resultados](#4-cómo-leer-los-resultados)
5. [Tendencias](#5-tendencias)
6. [Antes de publicar una cifra](#6-antes-de-publicar-una-cifra)
7. [Qué no puede hacer](#7-qué-no-puede-hacer)
8. [Problemas frecuentes](#8-problemas-frecuentes)
9. [Privacidad](#9-privacidad)
10. [Ajustes](#10-ajustes)

## 1. Instalación

Necesitas [R](https://cran.r-project.org/) 4.1 o posterior y un asistente que pueda usar servidores MCP instalados en tu ordenador, como Claude Desktop o Claude Code. La versión de Claude que se abre en el navegador no sirve, porque no puede poner en marcha programas en tu equipo.

### Paso 1. Instalar el paquete

En R:

```r
install.packages("remotes")
remotes::install_github("jordi-munoz/cis-mcp")
cismcp::check()
```

La última línea consulta un estudio del CIS y lee su ficha técnica. Si muestra el título del estudio 3505, todo funciona.

### Paso 2. Conectarlo con el asistente

Primero averigua dónde está el programa `Rscript`. En R:

```r
file.path(R.home("bin"), "Rscript")
```

**Claude Desktop.** Abre *Configuración → Desarrollador → Editar configuración*. Se abrirá la carpeta del archivo `claude_desktop_config.json`. Escribe en él lo siguiente, con la ruta que te ha dado R en lugar de la del ejemplo:

```json
{
  "mcpServers": {
    "cis": {
      "command": "C:/Program Files/R/R-4.5.2/bin/Rscript.exe",
      "args": ["-e", "cismcp::serve()"]
    }
  }
}
```

Usa barras normales (`/`) también en Windows. Si el archivo ya tenía otros servidores, añade solo el bloque `"cis"` dentro de `"mcpServers"`. Después cierra Claude Desktop del todo y vuelve a abrirlo.

**Claude Code.** En la terminal:

```bash
claude mcp add --scope user cis -- Rscript -e "cismcp::serve()"
```

`--scope user` hace que esté disponible en todas tus carpetas. Si la terminal no encuentra `Rscript`, escribe la ruta completa entre comillas.

### Paso 3. Probarlo

Pregunta al asistente:

> ¿Qué estudios ha hecho el CIS sobre vivienda desde 2020?

El asistente te pedirá permiso la primera vez que use cada herramienta. Todas son de consulta: ninguna modifica tus archivos ni envía nada en tu nombre.

### Actualizar

Cierra el asistente, repite `remotes::install_github("jordi-munoz/cis-mcp")` en R y vuelve a abrirlo. En Windows, la instalación puede fallar si el asistente sigue abierto.

## 2. Los microdatos: dos maneras de obtenerlos

Buscar preguntas y estudios, y leer documentos, funciona desde el primer momento. Para calcular cifras hacen falta los microdatos del estudio, es decir, el archivo con las respuestas de cada entrevista.

### Descarga automática

Está apagada hasta que aceptas las condiciones del CIS. Hazlo una sola vez, en R:

```r
cismcp::accept_cis_terms()
```

Verás un resumen en inglés y la pregunta de si aceptas. Responde `si` o `no`. En resumen, las [condiciones de reutilización del CIS](https://www.cis.es/es/condiciones-reutilizaci%C3%B3n-datos-del-cis) permiten usar los datos libremente, también con fines comerciales, si:

- citas la fuente: «Origen de los datos: Centro de Investigaciones Sociológicas»;
- indicas la fecha de la última actualización de los datos, cuando conste;
- no desvirtúas el sentido de la información;
- no das a entender que el CIS participa en lo que haces, lo patrocina o lo apoya.

Desde entonces, el servidor descarga cada estudio la primera vez que lo necesita y lo guarda en tu ordenador.

**Ten en cuenta que el CIS no tendrá tu correo.** Su web lo pide antes de cada descarga, para sus estadísticas y para avisar de los cambios en los archivos. Este paquete no pasa por ese formulario, así que el CIS no podrá avisarte. A cambio, comprueba una vez por semana si hay una versión nueva de cada archivo. Si prefieres registrarte, usa la otra manera.

Las condiciones tienes que aceptarlas tú. El asistente no puede hacerlo, aunque se lo pidas. Para volver a apagar la descarga, ejecuta `cismcp::revoke_cis_terms()`; los archivos ya descargados se conservan.

### Tus propios archivos

1. Descarga el ZIP de la página del estudio en [cis.es](https://www.cis.es/es/estudios).
2. Guárdalo en una carpeta **sin cambiarle el nombre** (`MD3505.zip`). También sirve el archivo de SPSS, si se llama `3505.sav`.
3. Indica esa carpeta al servidor con la variable `CIS_MCP_DATA_DIR`.

En Claude Desktop, añade una línea `env` al bloque del servidor:

```json
"cis": {
  "command": "C:/Program Files/R/R-4.5.2/bin/Rscript.exe",
  "args": ["-e", "cismcp::serve()"],
  "env": { "CIS_MCP_DATA_DIR": "C:/Datos/CIS" }
}
```

En Claude Code:

```bash
claude mcp add --scope user cis -e CIS_MCP_DATA_DIR="C:/Datos/CIS" -- Rscript -e "cismcp::serve()"
```

Las dos maneras son compatibles. El servidor mira siempre primero en tu carpeta.

## 3. Qué puedes preguntar

Escribe como le hablarías a un colega. Cuanto más concretes el tema, las fechas y el territorio, mejor. Si conoces el número del estudio, dalo.

| Para… | Puedes preguntar… |
|---|---|
| Saber si se ha preguntado algo | «¿Ha preguntado el CIS por la confianza en los partidos políticos? ¿Con qué escala y en qué años?» |
| Encontrar estudios | «Busca los estudios preelectorales de Cataluña desde 2010.» |
| Conocer un estudio | «Dame la ficha técnica del estudio 3505: muestra, fechas, método y ponderación.» |
| Leer un cuestionario | «¿Cómo se formula en el 3505 la pregunta sobre los principales problemas?» |
| Ver las variables | «¿Qué variables sobre ideología y recuerdo de voto hay en el 3505?» |
| Calcular porcentajes | «¿Cuáles eran los principales problemas de España en abril de 2025?» |
| Cruzar variables | «Cruza la intención de voto con los grupos de edad en el 3505.» |
| Calcular medias | «Calcula la media de autoubicación ideológica por comunidad autónoma.» |
| Comparar grupos | «¿Hay diferencias entre hombres y mujeres en ideología? ¿Son significativas?» |
| Analizar un territorio | «Repite el análisis solo para Cataluña.» |
| Ver una evolución | «¿Cómo ha cambiado la preocupación por la vivienda desde 2018?» |
| Saber qué tienes | «¿Qué microdatos del CIS tengo en el ordenador?» |

### Consejos

- **La búsqueda va por palabras, no por significado.** Si no aparece lo que esperas, propón sinónimos o términos de otra época: «inmigrantes» y «extranjeros», «paro» y «desempleo».
- **Pide ver la redacción de la pregunta** antes de interpretar una cifra y, sobre todo, antes de comparar dos estudios. Una escala de 1 a 10 y otra de 0 a 10 no son comparables.
- **Comprueba qué variable ha usado.** Muchos archivos tienen una versión original y otra recodificada de la misma pregunta.
- **Pide una tabla o un gráfico**, si tu asistente sabe hacerlos. Pídele que incluya la nota de fuente.
- **Ten paciencia la primera vez.** La primera búsqueda de preguntas tarda unos 20 segundos y la primera tendencia puede tardar cerca de un minuto.

### Un ejemplo completo

> ¿Se sitúan las mujeres más a la izquierda que los hombres? Usa el barómetro de abril de 2025.

El asistente busca la variable (`ESCIDEOL`, la escala de 1 a 10), aparta a quienes no contestan, aplica la ponderación y compara los dos grupos:

| | Media | Intervalo del 95 % | Entrevistas |
|---|---|---|---|
| Hombres | 4,88 | 4,71 a 5,05 | 2.056 |
| Mujeres | 4,68 | 4,50 a 4,86 | 1.816 |
| Diferencia | −0,20 | −0,45 a 0,05 | |

La media de las mujeres es algo más baja, pero el intervalo de la diferencia incluye el cero (p = 0,12). Con este estudio solo **no se puede afirmar** que haya una diferencia. Es el tipo de conclusión que debería darte el asistente; si te presenta la diferencia como un hecho, pídele que compruebe si es significativa.

## 4. Cómo leer los resultados

Cada resultado incluye los datos necesarios para valorarlo. Si el asistente no los menciona, pídeselos.

**Ponderación.** El servidor elige la del archivo y dice cuál es. Para cifras de toda España usa la nacional (`PESO`). Si filtras por una sola comunidad autónoma, usa la autonómica (`PESOCCAA`), si existe. Si el archivo parece tener una ponderación que no se puede usar, el análisis se detiene en vez de darte una cifra sin ponderar. Cuando no encuentra ninguna, lo dice: es lo correcto en las muestras proporcionales, pero conviene mirarlo en la ficha técnica.

**Base.** Es el número de entrevistas con el que se ha calculado la cifra. Por debajo de 50 casos, el resultado lleva un aviso (`low_base`). Por debajo de 10, no se muestra.

**Quienes no contestan.** En los porcentajes, «N.S.» y «N.C.» cuentan como categorías, igual que en las tablas del CIS. En las medias se excluyen. «No procede» se excluye siempre. Si quieres porcentajes solo sobre quienes responden, pídelo, y dilo cuando los uses.

**Intervalos de confianza.** Son aproximados. Los archivos del CIS no identifican los puntos de muestreo, así que en las encuestas presenciales el margen real es mayor que el que se muestra.

**Diferencias entre grupos.** Para saber si dos grupos difieren, pide que los compare. Mirar si sus intervalos se solapan puede llevar a error.

**Preguntas con varias respuestas.** En «los tres principales problemas de España», los porcentajes suman más de 100. Indican qué parte de las personas ha mencionado cada problema.

**Voto.** La intención de voto que se calcula es la **respuesta directa**, no la estimación del CIS, y no debe presentarse como un pronóstico. El recuerdo de voto tampoco coincide con el resultado electoral: hay quien olvida, calla o cambia lo que votó. Cuando el CIS ha publicado una estimación para ese estudio, el resultado incluye el enlace y puedes pedir al asistente que la lea.

## 5. Tendencias

Las tendencias usan [cislongitudinal](https://github.com/hmeleiro/cislongitudinal), un archivo de Héctor Meleiro (Spain Electoral Project) que reúne las respuestas de 333 estudios desde 1984 con nombres y categorías comunes. Incluye voto, ideología, principales problemas, valoración de líderes, situación económica y política, religión y otros temas. **No es un archivo oficial del CIS**, y conviene citarlo.

Se descarga la primera vez que hace falta (unos 40 MB), si has aceptado las condiciones del CIS. Puedes dejarlo preparado desde R con `cismcp::load_study("cislongitudinal")`.

> ¿Cómo ha cambiado la preocupación por la vivienda desde 2018? Dame un dato por año.

| Año | Menciona la vivienda entre los tres principales problemas |
|---|---|
| 2018 | 2,6 % |
| 2020 | 0,9 % |
| 2022 | 2,8 % |
| 2024 | 15,6 % |
| 2025 | 33,3 % |
| 2026 | 45,1 % |

(Se muestran seis de los nueve años. Los de 2026 llegan hasta donde llegaba el archivo, actualizado el 3 de noviembre de 2026.)

Puedes pedir un dato por **estudio** o por **año**. Para periodos largos es mejor por año.

### Qué debes tener en cuenta

- **Cambios de método.** Los barómetros pasaron de ser presenciales a telefónicos en abril de 2020, y desde marzo de 2025 su ponderación tiene en cuenta el nivel de estudios. Un salto en esas fechas puede deberse al método y no a la opinión. El resultado lo avisa.
- **Cambios de escala.** Si el extremo inferior de una escala cambia de un estudio a otro, también lo avisa.
- **Estudios excluidos.** Doce estudios, como el 3117, el 3242 o el 3263, quedan fuera de las cifras nacionales. En ellos se hicieron más entrevistas en algunas comunidades de las que les corresponden por población, y cislongitudinal no incluye la ponderación que lo corrige. Otros dos, el 1444 y el 1654, quedan fuera de las cifras por comunidad autónoma, porque tienen mal los nombres. El resultado siempre los enumera.
- **Categorías agrupadas.** El autor del archivo ha agrupado partidos y respuestas. El texto original está en las variables que terminan en `_raw`.

### Si la pregunta no está en cislongitudinal

Da los números de los estudios y pide que use los archivos originales del CIS:

> Compara esta pregunta en los estudios 3505, 3528 y 3577 con los archivos originales.

Admite hasta 24 estudios. Si un mismo código significa cosas distintas en dos de ellos, se detiene.

### Las series del CIS

El CIS publica además unas 4.000 series temporales. El servidor puede encontrarlas y decirte qué fechas y estudios abarcan, pero no da sus valores: el CIS pide que los programas no accedan a ellos. Recibirás el enlace para consultarlas en su web.

## 6. Antes de publicar una cifra

Un asistente puede elegir mal la variable, confundir un estudio con otro o redactar una conclusión más fuerte de lo que permiten los datos. Las cifras las calcula R y no el modelo, pero la elección y la interpretación hay que revisarlas.

- [ ] La redacción de la pregunta es la que crees. Compruébala en el cuestionario.
- [ ] La variable, las categorías y los filtros son los correctos.
- [ ] La ponderación y la base tienen sentido.
- [ ] Si hablas de una diferencia, la has contrastado.
- [ ] Si hablas de una tendencia, has tenido en cuenta los cambios de método.
- [ ] Si el CIS publica la misma cifra en sus resultados, coinciden. Puedes pedir al asistente que lo compruebe en el documento de resultados.
- [ ] Citas la fuente.

Para citar, usa la **nota de fuente** que acompaña a cada resultado:

> Origen de los datos: Centro de Investigaciones Sociológicas (CIS), estudio 3505. Cálculo propio a partir de los microdatos: ponderado con PESO; n = 3.872; intervalos de confianza del 95%. No son cifras oficiales del CIS.

### Reproducir el cálculo

Los mismos cálculos están disponibles en R, y así puedes guardar el código con tu trabajo:

```r
library(cismcp)

ds <- load_study("3505")
svy_mean(ds, "ESCIDEOL", by = "SEXO")
svy_compare(ds, "ESCIDEOL", by = "SEXO", statistic = "mean")
svy_multiple(ds, c("PESPANNA1", "PESPANNA2", "PESPANNA3"))
svy_mean(ds, "ESCIDEOL", filters = "CCAA=9")

svy_trend(load_study("cislongitudinal"), "ideol", statistic = "mean", wave = "anyo")
```

Puedes pedir al asistente que te escriba el código equivalente a lo que ha hecho.

### Hasta qué punto son fiables las cifras

Los cálculos se han comparado con los resultados que publica el CIS en 13 estudios de 1977 a 2025: en 964 de 1.071 preguntas la diferencia es de una décima como máximo. La comparación lee las tablas de los PDF de forma automática, de modo que parte de las 107 restantes puede deberse a la lectura. Solo ocho de ellas se han revisado una por una.

## 7. Qué no puede hacer

- Dar los valores de las series del CIS ni las estimaciones de voto por su cuenta. Las estimaciones puede leerlas en los documentos del CIS.
- Analizar estudios cuyos microdatos no ha publicado el CIS.
- Leer los cuestionarios escaneados, que son casi todos los anteriores a 2020. El texto de esas preguntas sale del catálogo.
- Seguir a las mismas personas en los estudios de panel.
- Ajustar modelos, como una regresión. Para eso, carga los datos en R.

## 8. Problemas frecuentes

Los mensajes del servidor están en inglés. El asistente suele explicarlos.

| Qué ocurre | Qué hacer |
|---|---|
| El servidor no aparece en Claude Desktop | Revisa la ruta de `Rscript` y las comas y llaves del archivo de configuración. Cierra el programa del todo y vuelve a abrirlo. |
| `there is no package called 'cismcp'` | El paquete no está instalado en la versión de R que usa el asistente. Instálalo desde esa misma versión. |
| `The microdata of study … are not on this computer` | Acepta las condiciones con `cismcp::accept_cis_terms()`, o descarga el archivo tú. Véase el [apartado 2](#2-los-microdatos-dos-maneras-de-obtenerlos). |
| `The CIS publishes no microdata for study …` | El CIS no ofrece ese archivo. Puedes leer los resultados publicados, si los hay. |
| `there were too many requests` | El CIS ha limitado las peticiones. El servidor espera al menos 15 minutos; el mensaje dice hasta cuándo. Lo que ya está en tu ordenador sigue funcionando. |
| `The CIS website did not let the server through` | La web ha pedido una comprobación y el servidor no intenta saltársela. Descarga el archivo a mano. |
| `… seems to have a weight, but none can be used automatically` | Mira en la ficha técnica cómo se pondera el estudio y díselo al asistente. |
| `The mean of … would include codes that are not answers` | Hay códigos que no son puntos de la escala. Indica al asistente cuáles debe excluir. |
| `The archive … has no .sav file` o `more than one` | Extrae tú el archivo correcto, llámalo como el estudio (`3505.sav`) y ponlo en tu carpeta. |
| La respuesta tarda mucho o se corta | Si era la primera tendencia o la primera vez que usas un estudio, repite la pregunta: los archivos descargados se conservan. Si vuelve a ocurrir, pide menos años. |
| No encuentra una pregunta que sabes que existe | Prueba con otras palabras, o da el número del estudio y pide la lista de sus preguntas. |

Si el problema continúa, ejecuta `cismcp::check()` en R y abre una [incidencia en GitHub](https://github.com/jordi-munoz/cis-mcp/issues) con el resultado, el número del estudio y tu pregunta.

## 9. Privacidad

- **El servidor funciona en tu ordenador**, y los microdatos se quedan en él. Al asistente le llegan los resultados agregados, las descripciones de las variables y el texto de los documentos, no las respuestas de cada entrevista.
- **Lo que escribes y los resultados sí pasan por el asistente**, según las condiciones de su proveedor.
- **Al CIS le llegan las búsquedas y las descargas**, con el nombre `cis-mcp` y sin ningún dato sobre ti, aparte de la dirección IP, como en cualquier visita a una web. Lo mismo vale para la web de cislongitudinal.

Los archivos se guardan en la carpeta `.cache/cis-mcp` de tu usuario. Puedes borrarla cuando quieras: se perderán las descargas y tendrás que aceptar de nuevo las condiciones.

## 10. Ajustes

Son opcionales. Se definen como `CIS_MCP_DATA_DIR`, en el apartado `env` de la configuración.

| Variable | Para qué sirve | Valor inicial |
|---|---|---|
| `CIS_MCP_DATA_DIR` | Carpeta con los archivos que descargas tú | ninguna |
| `CIS_MCP_CACHE_DIR` | Carpeta donde se guardan las descargas | `.cache/cis-mcp` |
| `CIS_MCP_MIN_BASE` | Base por debajo de la cual se avisa | 50 |
| `CIS_MCP_SUPPRESS_BASE` | Base por debajo de la cual no se muestra la cifra | 10 |
| `CIS_MCP_MAX_DOWNLOAD_MB` | Tamaño máximo de una descarga, en MB | 200 |
| `CIS_MCP_DOWNLOAD_TIMEOUT` | Tiempo máximo de una descarga, en segundos | 300 |

## Créditos

cis-mcp es obra de Jordi Muñoz y se distribuye con licencia GPL-3. La manera de localizar los microdatos sigue a [opencis](https://github.com/hmeleiro/opencis), y las tendencias usan [cislongitudinal](https://github.com/hmeleiro/cislongitudinal), ambos de Héctor Meleiro.
