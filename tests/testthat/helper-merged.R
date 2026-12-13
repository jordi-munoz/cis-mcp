# A small file like cislongitudinal: nine studies of 200 interviews, from 2016 to
# 2024, with the problems of the real one. Study 103 gives too many interviews to
# one region and has no weights, 104 has the names of the regions changed, and
# there are a 106 and an EM001_106.

REGIONS <- c("Andalucía", "Aragón", "Cataluña")
MERGED_STUDIES <- c("101", "102", "103", "104", "105", "106", "EM001_106", "107", "108")

merged_data <- function() {
  set.seed(3)
  one <- function(i) {
    n <- 200
    name <- MERGED_STUDIES[i]
    region <- rep(REGIONS, if (name == "103") c(40, 120, 40) else c(100, 30, 70))
    if (name == "104") region <- c("Andalucía" = "Cataluña", "Aragón" = "Andalucía", "Cataluña" = "Aragón")[region]
    weighted <- i >= 8
    ideology <- rep(c(1:10, 3, 4, 5, 5, 6, 98, 99, if (i < 4) 88 else 97, 5, 5), length.out = n)
    year <- c(2016, 2017, 2018, 2019, 2021, 2022, 2022, 2024, 2025)[i]
    data.frame(
      estudio = name, id = seq_len(n), fecha = as.Date(sprintf("%d-05-05", year)), ccaa = region,
      peso = if (weighted) rep(c(0.5, 1.5), length.out = n) else 1, peso_ccaa = 1, peso_recuerdo = if (weighted) 0.9 else NA,
      tipo_estudio = "Barómetro", estu = rep(c("Sí, ha ido a la escuela", "No, es analfabeto"), length.out = n),
      ideol = ideology,
      # The scale of this leader started at 1, and later at 0.
      val_lider = rep(c(if (i < 6) 1 else 0, 3, 7, 10, 99), length.out = n),
      val_min_perez = if (i == 2) rep(c(4, 6, 42), length.out = n) else NA,
      idv = rep(c("PSOE", "PP", "No sabe", "N.P."), length.out = n),
      siteco_per = rep(if (i < 5) c("Buena", "MALA", "N.S", "0") else c("(NO LEER) Regular", "Mala", "Buena", "N.S."), length.out = n),
      prob_gen_1 = rep(c("El paro", "La vivienda"), length.out = n), prob_gen_2 = rep(c("La vivienda", "Ninguno"), each = n / 2),
      menciones_1_raw = rep(c("El paro", "La vivienda"), length.out = n), menciones_2_raw = rep(c("La vivienda", "Ninguno"), each = n / 2),
      nuevo = if (i > 6) rep(c("Sí", "No"), length.out = n) else NA_character_, vacia = NA_real_,
      raking_applied = weighted
    )
  }
  data <- do.call(rbind, rev(lapply(seq_along(MERGED_STUDIES), one)))
  data$ccaa <- factor(data$ccaa, REGIONS)
  data$idv <- factor(data$idv, c("PSOE", "PP", "Vox", "No sabe", "N.P."))
  data$prob_gen_1 <- factor(data$prob_gen_1, c("El paro", "La vivienda", "Ninguno"))
  data$prob_gen_2 <- factor(data$prob_gen_2, levels(data$prob_gen_1))
  data
}

write_merged <- function(dir, data = merged_data()) {
  path <- file.path(dir, "cis-longitudinal.parquet")
  nanoparquet::write_parquet(data, path)
  path
}

# The file in the user's folder, and an empty cache.
local_merged <- function(env = parent.frame(), data = merged_data()) {
  dir <- withr::local_tempdir(.local_envir = env)
  write_merged(dir, data)
  withr::local_envvar(CIS_MCP_DATA_DIR = dir, CIS_MCP_CACHE_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  .datasets$items <- list()
  withr::defer(.datasets$items <- list(), envir = env)
  load_study("cislongitudinal")
}
