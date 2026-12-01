#' @export
remplace_tous_les_NA <- function(df_avec_NA) {
  df_avec_NA |>
    dplyr::mutate(
      # Pour les colonnes numériques : remplace NA, NaN, Inf et -Inf par 0
      dplyr::across(
        dplyr::where(is.numeric),
        ~ replace(., !is.finite(.), 0)
      ),
      # Pour les colonnes textuelles : remplace NA par ""
      dplyr::across(
        dplyr::where(is.character),
        ~ tidyr::replace_na(., "")
      )
    )
}

#' @export
corrige_encodage <- function(df_Latin_1) {
  (
    df_Latin_1
    %>% mutate(across(where(is.character),
                      ~ iconv(iconv(.x, from = "UTF-8", to = "ISO-8859-1"),
                              from = "ISO-8859-15", to = "UTF-8")))
  )
}

#' @export
doublons <- function(df, colonne) {
  (
    df
    %>% count( {{ colonne }} )
    %>% arrange(desc(n))
    %>% filter(n > 1)
  )
}

#' @export
rows_update_teradata <- function(x, y, by = NULL, copy = FALSE) {
  if (!inherits(x, "tbl_sql")) {
    rlang::abort("`x` doit être une table distante (tbl_sql).")
  }

  con <- dbplyr::remote_con(x)
  x_name <- dbplyr::remote_name(x)

  if (is.null(x_name)) {
    rlang::abort("`x` doit pointer vers une table physique ou volatile existante, pas une sous-requête.")
  }

  # Gestion de `y` (copie en table volatile si dataframe local)
  temp_table_created <- FALSE
  if (!inherits(y, "tbl_sql")) {
    if (!copy) {
      rlang::abort("`y` est local. Passez `copy = TRUE` pour créer une table volatile Teradata temporaire.")
    }
    temp_name <- paste0("vt_upd_", floor(runif(1, 1e5, 9e5)))
    DBI::dbWriteTable(con, temp_name, y, temporary = TRUE, overwrite = TRUE)
    y <- dplyr::tbl(con, temp_name)
    temp_table_created <- TRUE
  }

  on.exit({
    if (temp_table_created) {
      try(DBI::dbExecute(con, paste0("DROP TABLE ", temp_name)), silent = TRUE)
    }
  })

  x_cols <- colnames(x)
  y_cols <- colnames(y)

  # Reproduction du comportement original : si `by` est omis, on prend la 1ère colonne de y
  if (is.null(by)) {
    by <- y_cols[1]
    rlang::inform(paste0("Paramètre `by` omis : utilisation par défaut de la colonne « ", by, " »."))
  }

  if (!all(by %in% x_cols) || !all(by %in% y_cols)) {
    rlang::abort("Toutes les colonnes de `by` doivent être présentes dans `x` et `y`.")
  }

  update_cols <- setdiff(intersect(x_cols, y_cols), by)
  if (length(update_cols) == 0) {
    rlang::abort("Aucune colonne commune à mettre à jour en dehors des clés `by`.")
  }

  y_sql <- dbplyr::sql_render(y)

  set_clause <- paste0(
    DBI::dbQuoteIdentifier(con, update_cols), " = src.", DBI::dbQuoteIdentifier(con, update_cols),
    collapse = ",\n    "
  )

  where_clause <- paste0(
    x_name, ".", DBI::dbQuoteIdentifier(con, by), " = src.", DBI::dbQuoteIdentifier(con, by),
    collapse = " AND "
  )

  sql_query <- paste0(
    "UPDATE ", x_name, "\n",
    "FROM (\n  ", y_sql, "\n) src\n",
    "SET ", set_clause, "\n",
    "WHERE ", where_clause, ";"
  )

  rows_affected <- DBI::dbExecute(con, sql_query)
  rlang::inform(paste0(rows_affected, " ligne(s) mise(s) à jour dans ", x_name, "."))

  invisible(x)
}
