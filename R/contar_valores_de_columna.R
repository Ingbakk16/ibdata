#' Cuenta los valores de una columna
#'
#' Cuenta los alores de una columna seleccionada y los ordena de forma descendiente.
#'
#' @param df Un dataframe.
#' @param columna Una columna del dataframe seleccionado.
#'
#' @returns Un dataframe compuesto por los valores de la columna seleccionada ordenados de forma descendiente.
#' @export
contar_valores_de_columna <- function(df, columna) {
  df |>
    dplyr::group_by({{ columna }}) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(desc(n))
}
