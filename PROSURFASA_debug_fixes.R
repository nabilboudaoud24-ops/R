# Correctifs ciblés pour le script Rmd PRO-SURFASA
# Appliquer ces fonctions/changements dans le document source.

# 1) helper fallback pour %||% (évite "could not find function '%||%'")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# 2) render_visit_table: corriger sprintf avec mauvais nombre d'arguments
# Remplacer :
# cat(sprintf("**'%s' : non rempli.**\n\n", visit_name, min_non_date_fields))
# Par :
# cat(sprintf("**'%s' : non rempli.**\n\n", visit_name))

# 3) run_controle: rendre la fonction pure (ne pas dépendre de variables globales)
run_controle <- function(toto, cols, labels, centre_col, ref_col) {
  df <- purrr::map2_dfr(cols, labels, function(col, lbl) {
    if (!col %in% names(toto)) return(NULL)
    toto %>%
      dplyr::filter(!is.na(.data[[col]])) %>%
      dplyr::group_by(.data[[centre_col]]) %>%
      dplyr::summarise(
        Effectif = dplyr::n_distinct(.data[[ref_col]]),
        Patients = paste(sort(unique(.data[[ref_col]])), collapse = ", "),
        .groups  = "drop"
      ) %>%
      dplyr::rename(Centre = dplyr::all_of(centre_col)) %>%
      dplyr::mutate(Controle = lbl)
  })

  if (!nrow(df)) {
    cat("Aucune requête/query\n\n")
    return(invisible(NULL))
  }

  knitr::kable(dplyr::select(df, Controle, Centre, Effectif, Patients),
               booktabs = TRUE, format = "latex", escape = TRUE,
               row.names = FALSE, longtable = TRUE,
               col.names = c("Contrôle", "Centre", "N", "Patients")) %>%
    kableExtra::kable_styling(full_width = FALSE, position = "left", font_size = 9,
                              latex_options = c("repeat_header", "striped")) %>%
    kableExtra::column_spec(1, width = "5.5cm") %>%
    kableExtra::column_spec(2, width = "1.5cm") %>%
    kableExtra::column_spec(3, width = "0.8cm") %>%
    kableExtra::column_spec(4, width = "5.5cm")
}

# 4) custom_summary_table: détecter toutes les variantes ON (_ON, _ON_L1, etc.)
# Remplacer : if (grepl("ON$", v)) {
# Par :      if (grepl("_ON($|_)", v)) {

# 5) controles chunk: éviter la redéfinition de helpers globaux
# Renommer helpers locaux:
# is_filled -> is_filled_local
# is_yes    -> is_yes_local

# 6) pmax_date_row robuste (évite -Inf quand toutes les dates sont NA)
pmax_date_row <- function(df, vars) {
  vars <- intersect(vars, names(df))
  if (!length(vars)) return(rep(as.Date(NA), nrow(df)))
  mat <- vapply(vars, function(v) as.numeric(as_date_safe(df[[v]])), numeric(nrow(df)))
  row_max <- apply(mat, 1, function(r) if (all(is.na(r))) NA_real_ else max(r, na.rm = TRUE))
  as.Date(row_max, origin = "1970-01-01")
}

# 7) Appel render_visit_table: fallback robuste sans dépendre de %||%
# Remplacer : vars_auto_ignore=v$ignore %||% character(0)
# Par :      vars_auto_ignore=if (!is.null(v$ignore)) v$ignore else character(0)
