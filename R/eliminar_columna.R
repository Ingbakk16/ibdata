#' Eliminar Columna de Dataframe
#'
#' Elimina la columna seleccionada del dataframe.
#'
#' @param df Un dataframe.
#' @param columna El nombre de una columna.
#'
#' @returns El dataframe sin la columna seleccionada.
#'
#' @examples
#' eliminar_columna(registro_historico_pumas, jugador)
#'
#' @export
eliminar_columna <- function(df, columna) {
  dplyr::select(df, -{{columna}})
}
