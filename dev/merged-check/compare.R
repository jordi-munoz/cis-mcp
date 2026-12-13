# Does cislongitudinal agree with the CIS's own files?
#
#   Rscript dev/merged-check/compare.R        (from the package folder)
#
# Compares the mean ideology and its base, with the default settings, in the
# studies whose files are already on this computer. It downloads no study.

suppressWarnings(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))

merged <- load_study("cislongitudinal")
codes <- merged$studies$code[merged$studies$code < 10000]
codes <- codes[vapply(codes, function(code) has_microdata_here(as.character(code)), logical(1))]

ideology <- function(ds, var, ...) {
  tryCatch(
    {
      res <- svy_mean(ds, var, ...)$overall
      c(res$mean, res$n_unweighted)
    },
    error = function(e) c(NA, NA)
  )
}

rows <- lapply(codes, function(code) {
  ds <- load_study(code)
  labels <- normalise_text(vapply(ds$variables, function(v) variable_label(ds, v), character(1)))
  var <- ds$variables[grepl("escala.*autoubicacion ideologica", labels)][1]
  own <- if (is.na(var)) c(NA, NA) else ideology(ds, var)
  pooled <- ideology(merged, "ideol", filters = list(estudio = code))
  data.frame(
    study = code, own_mean = own[1], own_n = own[2], merged_mean = pooled[1], merged_n = pooled[2],
    problem = merged$studies$problem[merged$studies$code == code]
  )
})
rows <- do.call(rbind, rows)
rows$equal <- rows$own_mean == rows$merged_mean & rows$own_n == rows$merged_n
print(rows, row.names = FALSE)

cat("\nStudies that cislongitudinal has with problems:\n")
print(merged$studies[nzchar(merged$studies$problem), c("name", "date", "n", "problem")], row.names = FALSE)
