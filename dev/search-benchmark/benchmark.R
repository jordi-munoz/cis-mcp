# Does the search find what a researcher would expect? Live queries to the CIS
# API, in Spanish, with the right answer among the first ten results.
#
#   Rscript dev/search-benchmark/benchmark.R        (from the package folder)
#
# `expected` is a regular expression on the title, without accents or capitals,
# or study numbers. With `wording`, it applies to the text of the question: some
# topics are one item of a long list and the title does not name them. Run it after changing R/search.R; it is not part of the
# tests because it needs the network and the catalogue changes.

suppressWarnings(pkgload::load_all(".", quiet = TRUE))

case <- function(kind, query, expected, alternatives = NULL, wording = FALSE) {
  list(kind = kind, query = query, expected = expected, alternatives = alternatives, wording = wording)
}

cases <- list(
  # Questions
  case("questions", "satisfacción con la democracia", "satisfaccion con el funcionamiento de la democracia en espana"),
  case("questions", "problemas de España", "principal(es)? problemas?.*espana", "principal problema"),
  case("questions", "situación económica de España", "valoracion de la situacion economica.*espana"),
  case("questions", "confianza en la monarquía", "instituciones.*la monarquia", "confianza en la Corona", wording = TRUE),
  case("questions", "matrimonio homosexual", "matrimonio.*(homosexual|mismo sexo)|(homosexual|mismo sexo).*matrimonio", "matrimonio entre personas del mismo sexo"),
  case("questions", "interés por la política", "interes por la politica"),
  case("questions", "recuerdo de voto elecciones generales 2023", "recuerdo de voto.*2023"),
  case("questions", "cambio climático preocupación", "preocupacion por el cambio climatico"),
  case("questions", "organización territorial del Estado", "(organizacion|alternativas|formulas).*(territorial|estado)", "Estado de las autonomías preferencia"),
  case("questions", "identidad nacional subjetiva español catalán", "identidad|sentimiento", "sentimiento nacionalista"),
  case("questions", "inmigrantes", "inmigra", list("inmigración", "extranjeros")),
  case("questions", "aborto", "aborto", "interrupción voluntaria del embarazo"),
  case("questions", "tareas domésticas reparto", "tareas.*(domesticas|hogar)|reparto.*tareas", list("trabajo doméstico", "tareas del hogar")),
  case("questions", "uso de redes sociales", "redes sociales"),
  case("questions", "cercanía a un partido", "cerca|simpatia", list("partido más cercano", "simpatía por un partido")),
  # Studies
  case("studies", "barómetro abril 2025", "3505"),
  case("studies", "preelectoral elecciones generales 2023", "3411|3409|3407"),
  case("studies", "postelectoral elecciones generales 2023", "3420"),
  case("studies", "violencia de género", "violencia de genero|violencia contra la mujer", "violencia contra la mujer"),
  case("studies", "calidad de los servicios públicos", "calidad de los servicios publicos"),
  case("studies", "fecundidad y valores", "2639"),
  case("studies", "religión", "religi", "religiosidad"),
  case("studies", "barómetro sanitario", "barometro sanitario"),
  # Series
  case("series", "autoubicación ideológica", "A.3.06.01.087"),
  case("series", "valoración situación política España", "situacion politica"),
  case("series", "satisfacción democracia", "satisfaccion.*democracia"),
  case("series", "confianza en el presidente del Gobierno Pedro Sánchez", "confianza en el presidente del gobierno.*sanchez")
)

run <- function(x) {
  fun <- switch(x$kind, questions = search_questions, studies = search_studies, series = search_series)
  time <- system.time(res <- fun(x$query, x$alternatives, limit = 10))[["elapsed"]]
  found <- vapply(res[[x$kind]], function(r) {
    paste(r$code %||% "", normalise_text(paste(r$title, if (x$wording) r$wording)))
  }, character(1))
  rank <- which(grepl(x$expected, found, perl = TRUE))[1]
  data.frame(kind = x$kind, query = x$query, rank = rank, seconds = round(time, 1), first = substr(found[1], 1, 70))
}

results <- do.call(rbind, lapply(cases, run))
print(results, right = FALSE, row.names = FALSE)
cat(sprintf(
  "\nFound in the first ten: %d of %d. In first place: %d. Median time: %.1f s\n",
  sum(!is.na(results$rank)), nrow(results), sum(results$rank == 1, na.rm = TRUE), stats::median(results$seconds)
))
