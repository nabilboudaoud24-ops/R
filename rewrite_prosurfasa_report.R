#!/usr/bin/env Rscript

# Réécrit un Rmd PRO-SURFASA complet en appliquant automatiquement
# les correctifs demandés.
# Usage:
#   Rscript rewrite_prosurfasa_report.R input.Rmd output.Rmd

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) {
  stop("Usage: Rscript rewrite_prosurfasa_report.R <input.Rmd> <output.Rmd>")
}

infile <- args[[1]]
outfile <- args[[2]]

if (!file.exists(infile)) stop("Fichier introuvable: ", infile)

txt <- readLines(infile, warn = FALSE, encoding = "UTF-8")

replace_all <- function(x, pattern, replacement, fixed = TRUE) {
  gsub(pattern, replacement, x, fixed = fixed)
}

# 1) custom_summary_table: ON detection robuste
txt <- gsub('grepl\\("ON\\$", v\\)', 'grepl("_ON($|_)", v)', txt)

# 2) sprintf bug dans render_visit_table
txt <- replace_all(
  txt,
  'cat(sprintf("**\'%s\' : non rempli.**\\n\\n", visit_name, min_non_date_fields))',
  'cat(sprintf("**\'%s\' : non rempli.**\\n\\n", visit_name))'
)

# 3) fallback vars_auto_ignore sans %||%
txt <- replace_all(
  txt,
  'vars_auto_ignore=v$ignore %||% character(0)',
  'vars_auto_ignore=if (!is.null(v$ignore)) v$ignore else character(0)'
)

# 4) run_controle: signature pure + appels explicites
txt <- replace_all(
  txt,
  'run_controle <- function(toto, cols, labels) {',
  'run_controle <- function(toto, cols, labels, centre_col, ref_col) {'
)

txt <- replace_all(
  txt,
  'run_controle(toto, "FLAG", label)',
  'run_controle(toto, "FLAG", label, centre_col = centre_col, ref_col = ref_col)'
)

# 5) helpers locaux du chunk controles (ne pas écraser les globaux)
txt <- replace_all(txt, 'is_filled <- function(x) !is.na(x) & trimws(as.character(x)) != ""',
                   'is_filled_local <- function(x) !is.na(x) & trimws(as.character(x)) != ""')
txt <- replace_all(txt, 'is_yes <- function(x) {', 'is_yes_local <- function(x) {')

txt <- replace_all(txt, ' !is_filled(data_final[[th_dat_col]])', ' !is_filled_local(data_final[[th_dat_col]])')
txt <- replace_all(txt, ' !is_yes(data_final[["J90_CTC_REP_ON"]])', ' !is_yes_local(data_final[["J90_CTC_REP_ON"]])')
txt <- replace_all(txt, ' flag <- is_yes(data_final[["FIN_INTERRUPTION"]])', ' flag <- is_yes_local(data_final[["FIN_INTERRUPTION"]])')
txt <- replace_all(txt, ' fin_on <- is_yes(data_final[["FIN_ON"]])', ' fin_on <- is_yes_local(data_final[["FIN_ON"]])')
txt <- replace_all(txt, ' !is_filled(data_final[["FIN_RAISON"]])', ' !is_filled_local(data_final[["FIN_RAISON"]])')

# 6) pmax_date_row robuste (évite -Inf)
old_block <- c(
  'pmax_date_row <- function(df, vars) {',
  '  if (!length(vars)) return(rep(as.Date(NA), nrow(df)))',
  '  dd <- lapply(vars, function(v) as_date_safe(df[[v]]))',
  '  do.call(pmax, c(dd, na.rm = TRUE))',
  '}'
)
new_block <- c(
  'pmax_date_row <- function(df, vars) {',
  '  vars <- intersect(vars, names(df))',
  '  if (!length(vars)) return(rep(as.Date(NA), nrow(df)))',
  '  mat <- vapply(vars, function(v) as.numeric(as_date_safe(df[[v]])), numeric(nrow(df)))',
  '  row_max <- apply(mat, 1, function(r) if (all(is.na(r))) NA_real_ else max(r, na.rm = TRUE))',
  '  as.Date(row_max, origin = "1970-01-01")',
  '}'
)

# remplacement de bloc multiline
find_block <- function(lines, block) {
  n <- length(block)
  for (i in seq_len(length(lines) - n + 1L)) {
    if (all(lines[i:(i + n - 1L)] == block)) return(i)
  }
  NA_integer_
}

idx <- find_block(txt, old_block)
if (!is.na(idx)) {
  txt <- c(txt[seq_len(idx - 1L)], new_block, txt[(idx + length(old_block)):length(txt)])
}

# 7) fallback %||% (ajout si absent)
if (!any(grepl('`%\\|\\|%` <- function', txt))) {
  insert_after <- grep('NDNA_LEVELS <- c\\(', txt)[1]
  if (!is.na(insert_after)) {
    txt <- append(
      txt,
      values = c('', '# Fallback local pour %||%', '`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x', ''),
      after = insert_after + 2
    )
  }
}

writeLines(txt, outfile, useBytes = TRUE)
cat("OK - fichier réécrit : ", outfile, "\n", sep = "")
