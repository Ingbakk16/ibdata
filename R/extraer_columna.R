
#' Extraer columna de Dataframe
#'
#' Funcion para seleccionar columna a extrear de un dataframe.
#'
#' @param df Un dataframe.
#' @param columna El nombre de una columna.
#'
#' @returns Un dataframe compuesto por la columna seleccionada.
#'
#' @examples
#' extraer_columna(registro_historico_pumas, jugador)
#'
#' @export
extraer_columna <- function(df, columna){

  dplyr::select(df, {{columna}})

}
