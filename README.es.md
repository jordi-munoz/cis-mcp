# cis-mcp

[English](README.md) · **Español**

Un servidor MCP para las encuestas del Centro de Investigaciones Sociológicas (CIS), en R. Permite que un asistente de inteligencia artificial busque entre 2.600 estudios, 176.000 preguntas y 4.000 series temporales, lea cuestionarios, fichas técnicas y resultados, y calcule estimaciones ponderadas y tendencias a partir de los microdatos.

**En desarrollo.** Las herramientas y sus nombres todavía pueden cambiar.

Es un proyecto independiente. No está afiliado al CIS ni cuenta con su respaldo.

**¿Es la primera vez que lo usas?** La [guía de uso](docs/guia-de-uso.md) explica paso a paso la instalación, qué puedes preguntar, cómo leer los resultados y cómo resolver los problemas más frecuentes.

## Instalación

Necesitas R 4.1 o posterior. En R:

```r
install.packages("remotes")
remotes::install_github("jordi-munoz/cis-mcp")
cismcp::check()
```

`check()` consulta un estudio y lee su ficha técnica. Después, añade el servidor a tu asistente. En Claude Code:

```bash
claude mcp add --scope user cis -- Rscript -e "cismcp::serve()"
```

En Claude Desktop, en `claude_desktop_config.json` (Configuración → Desarrollador → Editar configuración):

```json
{ "mcpServers": { "cis": { "command": "Rscript", "args": ["-e", "cismcp::serve()"] } } }
```

Si no encuentra `Rscript`, lo que es habitual en Windows, escribe su ruta completa. En R, `file.path(R.home("bin"), "Rscript")` te la muestra.

Para actualizar, cierra el asistente, ejecuta de nuevo `remotes::install_github()` y vuelve a abrirlo.

## Qué puedes preguntar

- ¿Ha preguntado el CIS por la confianza en los partidos políticos? ¿Con qué escala y en qué años?
- Enséñame la ficha técnica del estudio 3505.
- ¿Cuáles eran los principales problemas de España en abril de 2025?
- ¿Hay diferencias de ideología entre hombres y mujeres? ¿Son significativas?
- Repite el análisis solo para Cataluña.
- ¿Cómo ha cambiado la preocupación por la vivienda desde 2018?

El asistente elige las variables y redacta las conclusiones, y puede equivocarse. Comprueba la redacción de la pregunta, la variable y la base antes de publicar una cifra.

## Herramientas

| Herramienta | Qué hace |
|---|---|
| `cis_search_questions` | Busca preguntas por su redacción, con los estudios y las fechas en que se hicieron, o enumera las preguntas de un estudio |
| `cis_search_studies` | Busca estudios por título, resumen, tema o año |
| `cis_get_study` | Fecha, muestra, documentos, series y microdatos de un estudio |
| `cis_read_document` | Lee un cuestionario, una ficha técnica, unos resultados, unos cruces o una estimación de voto, o busca en ellos |
| `cis_search_series`, `cis_get_series` | Busca series temporales, con sus fechas, sus estudios y los cambios en la recogida de datos |
| `cis_list_variables`, `cis_describe_variables` | Variables de los microdatos de un estudio: etiquetas, categorías, valores perdidos y ponderaciones |
| `cis_frequencies`, `cis_crosstab` | Porcentajes ponderados, con intervalos de confianza |
| `cis_multiple_response` | Preguntas con varias respuestas, como los tres principales problemas de España |
| `cis_summarize`, `cis_compare` | Medias de escalas e índices, y diferencias entre grupos |
| `cis_trend` | Evolución de una respuesta o una media desde 1984, por estudio o por año |
| `cis_available_datasets` | Microdatos que ya están en tu ordenador |

Las nueve últimas usan los microdatos: véase [Obtener los microdatos](#obtener-los-microdatos).

Conviene saber que:

- La búsqueda va por palabras, en español. El asistente tiene instrucciones de probar sinónimos.
- La primera búsqueda de preguntas tarda unos 20 segundos, porque guarda una lista de todos los estudios. Las siguientes tardan entre uno y cinco.
- Los cuestionarios anteriores a 2020, aproximadamente, son imágenes escaneadas sin texto. La redacción de sus preguntas sale del catálogo.
- No se ofrecen los valores de las series temporales. El archivo `robots.txt` del CIS cierra su dirección a los programas, así que el servidor da el enlace a la página.

## Obtener los microdatos

Hay dos maneras, y los archivos que ya tienes se usan siempre primero.

**Tus propios archivos.** Descarga el ZIP de la página del estudio en [cis.es](https://www.cis.es/es/estudios), conserva su nombre (`MD3505.zip`) e indica la carpeta donde los guardas en la variable de entorno `CIS_MCP_DATA_DIR`. También sirven los archivos con nombres como `3505.sav`.

**Descarga automática, que tienes que activar.** Ejecuta esto una vez en R:

```r
cismcp::accept_cis_terms()
```

Muestra las [condiciones del CIS para reutilizar sus datos](https://www.cis.es/es/condiciones-reutilizaci%C3%B3n-datos-del-cis) y pregunta si las aceptas. Hasta entonces no se descarga ningún microdato. `cismcp::revoke_cis_terms()` la desactiva.

Antes de activarla, ten en cuenta que:

- La web del CIS pide un correo electrónico antes de cada descarga, para sus estadísticas y para avisar de los cambios en un archivo. Este paquete lee la dirección del archivo en la página del estudio, así que **el CIS no tendrá tu correo y no podrá avisarte**. El paquete comprueba una vez por semana la fecha de actualización de cada archivo.
- Las peticiones se envían con el nombre `cis-mcp`, una por segundo de media y hasta diez seguidas, sin ningún dato sobre ti.
- Si el CIS dice que hay demasiadas peticiones, el servidor no envía ninguna durante al menos 15 minutos.
- Si el CIS responde con una comprobación o un rechazo, la descarga se detiene y se te indica cómo obtener el archivo a mano. El paquete no intenta saltárselo.
- Un asistente de inteligencia artificial no debe aceptar las condiciones por ti. El servidor no lo ofrece como herramienta.

## Tendencias

`cis_trend` usa [cislongitudinal](https://github.com/hmeleiro/cislongitudinal), un archivo de Héctor Meleiro (Spain Electoral Project) con las respuestas de 333 estudios desde 1984 bajo nombres comunes: voto, ideología, principales problemas, valoración de líderes y ministros, situación económica y política, y otros temas. **No es un archivo oficial del CIS.** El servidor lo descarga de la web de su autor (unos 40 MB) la primera vez que hace falta, si has aceptado las condiciones del CIS. La primera tendencia tarda unos 45 segundos. Las siguientes, entre uno y veinte, pero las preguntas con varias respuestas a lo largo de muchos años pueden tardar más de un minuto.

Las demás herramientas de análisis también pueden usarlo, con `cislongitudinal` como estudio.

- **Doce estudios quedan fuera de las cifras nacionales**, como el 3117, el 3242 y el 3263. En ellos se hicieron más entrevistas en algunas comunidades de las que les corresponden por población, y el archivo no tiene la ponderación que lo corrige. El servidor los detecta por sí mismo, y el resultado los enumera. El archivo propio del CIS puede tenerla.
- **Dos estudios quedan fuera de las cifras por comunidad autónoma** (el 1444 y el 1654), porque los nombres de las comunidades están mal.
- **Se señalan las rupturas**: entrevistas telefónicas desde abril de 2020, nivel de estudios en la ponderación desde marzo de 2025 y cambios en los extremos de una escala.
- **Para preguntas que no están en el archivo**, da los números de los estudios y se usarán los archivos del CIS. La tendencia se detiene si un código significa cosas distintas en dos estudios.

`dev/merged-check/` compara la media de ideología y su base con las de los archivos del CIS. De los 21 estudios entre 1987 y 2026 que se han podido comparar, 20 dan las mismas cifras y uno difiere en 0,0006 puntos.

## Estimaciones

Las herramientas usan estas funciones de R, que también puedes llamar tú:

```r
library(cismcp)

ds <- load_study("3505")
svy_mean(ds, "ESCIDEOL")
svy_crosstab(ds, "INTENCIONGR", "SEXO")
svy_multiple(ds, c("PESPANNA1", "PESPANNA2", "PESPANNA3"))
svy_trend(load_study("cislongitudinal"), "ideol", statistic = "mean", wave = "anyo")
```

Cada resultado tiene un bloque `method` con la ponderación, los casos excluidos y la base, y una nota `source_note` con la cita que pide el CIS. Los análisis usan la ponderación nacional del archivo, o la autonómica cuando los filtros dejan una sola comunidad. Si un archivo parece tener una ponderación que no se puede usar, el análisis se detiene en vez de hacerse sin ponderar.

Sobre los datos, conviene saber que:

- **Los intervalos de confianza son aproximados**, y demasiado estrechos en las encuestas presenciales, porque los archivos del CIS no identifican los puntos de muestreo.
- **La intención de voto no es la estimación del CIS.** Los resultados sobre variables de voto son las respuestas directas, lo indican, y enlazan con la estimación del CIS cuando el estudio la tiene.
- **Estudios antiguos sin archivo de SPSS.** Alrededor de una quinta parte de una muestra de archivos, sobre todo de 1995 a 2015, solo tiene los datos en bruto y un programa de SPSS. El servidor lee ese programa, sin ejecutarlo, y convierte los datos. En 26 estudios que tienen también el archivo de SPSS, los valores eran los mismos, salvo el redondeo de dos ponderaciones.

En comparación con los resultados que publica el CIS de 13 estudios entre 1977 y 2025, 964 de 1.071 preguntas coinciden con una diferencia máxima de 0,1 puntos. La comprobación lee las tablas de los PDF de forma automática, así que también falla cuando una pregunta está maquetada de otra manera. `dev/published-tables/` la repite.

## Ajustes

Son variables de entorno opcionales, para el apartado `env` de la configuración del asistente.

| Variable | Qué ajusta | Valor inicial |
|---|---|---|
| `CIS_MCP_DATA_DIR` | Carpeta con los archivos que descargas tú | ninguna |
| `CIS_MCP_CACHE_DIR` | Carpeta para lo que descarga el servidor | `.cache/cis-mcp` en tu carpeta de usuario |
| `CIS_MCP_MIN_BASE` | Las estimaciones con menos casos llevan un aviso | 50 |
| `CIS_MCP_SUPPRESS_BASE` | Las estimaciones con menos casos no se muestran | 10 |
| `CIS_MCP_MAX_DOWNLOAD_MB` | Tamaño máximo de una descarga, en MB | 200 |
| `CIS_MCP_DOWNLOAD_TIMEOUT` | Duración máxima de una descarga, en segundos | 300 |

## Desarrollo

| Ruta | Contenido |
|---|---|
| `R/conventions.R` | Todas las reglas propias del CIS: ponderaciones, valores perdidos, variables de voto, cita |
| `R/tools.R`, `R/tools-analysis.R`, `R/tools-trend.R`, `R/server.R` | Las herramientas MCP y el servidor |
| `R/search.R`, `R/catalogue.R`, `R/documents.R` | Estudios, preguntas, series y documentos |
| `R/http.R` | El único acceso a la red |
| `R/access.R`, `R/raw.R` | Localizar y descargar microdatos, y convertir datos en bruto |
| `R/microdata.R`, `R/stats.R`, `R/multiple.R`, `R/compare.R` | Leer archivos y calcular estimaciones |
| `R/merged.R`, `R/trend.R` | cislongitudinal, sus estudios con problemas y las tendencias |
| `tests/` | Pruebas sin conexión |
| `dev/search-benchmark/` | Comprobación en vivo de que las búsquedas encuentran lo que esperaría un investigador |
| `dev/published-tables/` | Comprobación en vivo de las estimaciones con los resultados que publica el CIS |
| `dev/merged-check/` | Comprobación de cislongitudinal con los archivos del CIS |
| `reference/` | Copias de solo lectura de los proyectos de origen, que git ignora |

Las pruebas nunca contactan con el CIS. Para añadir las comprobaciones con barómetros reales, indica en `CIS_MCP_TEST_DATA` una carpeta que los contenga.

Para recuperar `reference/`:

```bash
git clone https://github.com/jordi-munoz/ceo-mcp.git reference/ceo-mcp   # a partir de a4ef1ba
git clone https://github.com/hmeleiro/opencis.git reference/opencis      # a partir de eb3cd49
git clone https://github.com/hmeleiro/cislongitudinal.git reference/cislongitudinal   # a partir de f5bf0c5
```

## Créditos y licencia

GPL-3 (véase `LICENSE.md`). El núcleo estadístico y la lectura de documentos están adaptados de [ceo-mcp](https://github.com/jordi-munoz/ceo-mcp). La manera de localizar los microdatos sigue a [opencis](https://github.com/hmeleiro/opencis), y las tendencias usan los datos de [cislongitudinal](https://github.com/hmeleiro/cislongitudinal), ambos de Héctor Meleiro.
