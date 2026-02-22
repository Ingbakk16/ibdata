registro_pumas_historico <- readr::read_csv("data-raw/pumas_registro_historico.csv")
tabla_uniones <- readr::read_csv("data-raw/tabla_uniones.csv")

# Limpia los nombres de las columnas
limpiar_nombres <- function(df) {
  names(df) <- tolower(names(df))
  names(df) <- gsub("\\s+", "_", names(df))
  return(df)
}

# Formatea la fecha para que quede dd/mm/yy
formatear_fecha_es <- function(df, fecha_del_debut) {

  Sys.setlocale("LC_TIME", "Spanish")

  df[[fecha_del_debut]] <- lubridate::dmy(df[[fecha_del_debut]])

  return(df)
}

# Creaa una tabla con los clubes contados y ordenados de forma descendiente
contar_valores <- function(df, columna) {
  df |>
    dplyr::group_by({{ columna }}) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(desc(n))
}


registro_historico_pumas <- limpiar_nombres(registro_pumas_historico)

registro_historico_pumas <- formatear_fecha_es(
  registro_historico_pumas,
  "fecha_del_debut"
)

# Crea una tabla con los clubes ordenados
clubes_contados <- contar_valores(registro_historico_pumas, club_de_origen)

# Agrega la columna "union" a la anterior tabla
clubes_con_union <- dplyr::left_join(
  clubes_contados,
  tabla_uniones,
  by = "club_de_origen"
)

# Agrega la tabla "union" al registro completo
registro_historico_pumas <- registro_historico_pumas |>
  dplyr::left_join(
    clubes_con_union |> dplyr::select(club_de_origen, union),
    by = "club_de_origen"
  )

# Limpia los nombres de los clubes
registro_historico_pumas <- registro_historico_pumas |>
  dplyr::mutate(
    club_de_origen = dplyr::recode(
      club_de_origen,
      "Teqüe RC (Mendoza)" = "Teqüe RC",
      "Santiago LT" = "Santiago Lawn Tennis",
      "Universitario (T)" = "Universitario (Tucumán)",
      "Duendes (Rosario)" = "Duendes",
      "Duendes de Rosario" = "Duendes",
      "Huirapuca (T)" = "Huirapuca (Tucumán)",
      "Los Tarcos (Tucumán)" = "Los Tarcos",
      "Estudiantes de Paraná" = "Estudiantes (Paraná)",
      "Hindú" = "Hindú Club",
      "Jockey Club (R)" = "Jockey Club (Rosario)",
      "Universitario (Tucuman)" = "Universitario (Tucumán)",
      "Tucumán Rugby" = "Tucumán RC",
      "Jockey Villa María (Cba)" = "Jockey Club Villa María",
      "Jockey de Villa María (Córdoba)" = "Jockey Club Villa María",
      "Jockey de Córdoba" = "Jockey Club (Córdoba)",
      "Buenos Aires CR&C" = "Buenos Aires C&RC",
      "Palermo Bajo" = "Palermo Bajo (Córdoba)",
      "Gimnasia y Esgrima (R)" = "Gimnasia y Esgrima (Rosario)",
      "Tucumán LT" = "Tucumán Lawn Tennis",
      "Los Tarcos (T)" = "Los Tarcos",
      "Univ. de La Plata" = "Universitario de La Plata",
      "La Plata RC" = "La Plata",
      "Buenos Aires" = "Buenos Aires C&RC",
      "Los Tordos (Mendoza)" = "Los Tordos",
      "Tala (Córdoba)" = "Tala RC",
      "La Tablada (Córdoba)" = "La Tablada"
    )



  )



# Limpia las uniones mal asignadas
registro_historico_pumas <- registro_historico_pumas |>
  dplyr::mutate(
    union = dplyr::recode(
      union,
      "URV" = "URC",))


# Limpia clubes con uniones mal asignadas
registro_historico_pumas <- registro_historico_pumas |>
  dplyr::mutate(
    union = dplyr::case_when(
      club_de_origen == "Jockey (VM)/ La Tablada" ~ "URC",
      club_de_origen == "Pampas de Rufino/Duendes" ~ "URR",
      club_de_origen == "Los Tarcos / Tucumán LT" ~ "URT",
      club_de_origen == "Tucumán LT /Univer." ~ "URT",
      club_de_origen == "Belgrano/Alumni" ~ "URBA",
      club_de_origen == "La Salle/SIC" ~ "URBA",
      club_de_origen == "Curupaytí / CASI" ~ "URBA",
      club_de_origen == "Gimnasia / Pucará" ~ "URBA",
      club_de_origen == "CASI / SIC" ~ "URBA",
      club_de_origen == "Logaritmo / Duendes" ~ "URR",
      club_de_origen == "Old Georgian/Pueyrredón" ~ "URBA",

      TRUE ~ union
    )
  )

View(registro_historico_pumas)

usethis::use_data(registro_historico_pumas, overwrite = TRUE)
