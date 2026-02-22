#' Separar una columna en dos
#'
#' Separa las filas de una columna en dos columnas nuevas. Los valores de la fila deben tener una ", " que los separe.
#'
#' @param df Un dataframe.
#' @param columna Una columna del dataframe. Los valores de esta deben estar separados por una coma (",") seguida de un espacio (" ").
#' @param nombre1 Nombre de la nueva columna con los valores a la izquierda de la coma.
#' @param nombre2 Nombre de la nueva columna con los valores a la derecha de la coma.
#'
#' @returns Un dataframe con dos columnas nuevas. Estas columnas reciben los nombres seleccionados.
#'
#' @examples
#' separar_columna(registro_historico_pumas, jugador, apellido, nombre)
#'
#'
#' @export
separar_columna <- function(df, columna, nombre1, nombre2) {

  df |>
    tidyr::separate(
      col = {{ columna }},
      into = c(nombre1, nombre2),
      sep = ", ",
      remove = FALSE
    )
}
