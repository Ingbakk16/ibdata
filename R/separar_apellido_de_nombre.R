separar_apellido_de_nombre <- function(df, columna) {

  df |>
    tidyr::separate(
      col = {{ columna }},
      into = c("apellido", "nombre"),
      sep = ", ",
      remove = FALSE
    )
}

