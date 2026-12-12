# Synthetic surveys shaped like CIS files: "N.S." and "N.C." are ordinary
# labelled codes, "No procede" marks questions that did not apply, and the
# weight has a numeric label for every value.

codes <- function(x) as.numeric(unclass(x))

DKNA <- c("N.S." = 98, "N.C." = 99)

labelled_weight <- function(values, label = "Ponderación") {
  values <- round(values, 3)
  u <- sort(unique(values))
  haven::labelled_spss(values, labels = stats::setNames(u, sub("0.", ",", format(u), fixed = TRUE)), label = label)
}

make_survey_data <- function(n = 400) {
  set.seed(3)
  data.frame(
    ESTU = rep(9999, n),
    P1 = haven::labelled_spss(sample(c(1, 2, 98, 99), n, replace = TRUE, prob = c(0.5, 0.4, 0.07, 0.03)),
      labels = c("Sí" = 1, "No" = 2, DKNA), label = "¿Está usted de acuerdo?"
    ),
    A = haven::labelled_spss(sample(0:10, n, replace = TRUE), labels = c("Nada" = 0, "Mucho" = 10, DKNA)),
    B = haven::labelled_spss(sample(c(0:10, 98), n, replace = TRUE), labels = c("Nada" = 0, "Mucho" = 10, DKNA)),
    P2 = haven::labelled_spss(sample(c(1:5, 96, 98, 99), n, replace = TRUE),
      labels = c("Muy mal" = 1, "Mal" = 2, "Regular" = 3, "Bien" = 4, "Muy bien" = 5, "No procede" = 96, DKNA)
    ),
    SEXO = haven::labelled_spss(rep(1:2, length.out = n) * 1, labels = c("Hombre" = 1, "Mujer" = 2)),
    EDADGR = haven::labelled_spss(rep(c(1, 2, 3), length.out = n), labels = c("18-34" = 1, "35-64" = 2, "65+" = 3)),
    PROV = haven::labelled_spss(c(rep(8, n - 30), rep(17, 25), rep(25, 5)), labels = c("Barcelona" = 8, "Girona" = 17, "Lleida" = 25)),
    CCAA = haven::labelled_spss(rep(c(1, 9), each = n / 2), labels = c("Andalucía" = 1, "Cataluña" = 9)),
    INTENCIONG = haven::labelled_spss(sample(1:4, n, replace = TRUE),
      labels = c("PP" = 1, "PSOE" = 2, "VOX" = 3, "Sumar" = 4),
      label = "Intención de voto en supuestas elecciones generales"
    ),
    INTENCIONGR = haven::labelled_spss(sample(1:3, n, replace = TRUE),
      labels = c("PP" = 1, "PSOE" = 2, "Otros" = 3),
      label = "Intención de voto en supuestas elecciones generales [recodificada]"
    ),
    RECUVOTOG = haven::labelled_spss(sample(1:3, n, replace = TRUE), labels = c("PP" = 1, "PSOE" = 2, "Otros" = 3)),
    PESO = labelled_weight(runif(n, 0.5, 1.5)),
    MUNSEC = sprintf("08019%05d", rep(1:40, length.out = n)),
    ESTRATO = rep(1:4, length.out = n) * 1
  )
}

survey_ds <- function(data = make_survey_data()) as_cis_dataset(data, "9999", "Prueba")
