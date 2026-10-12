# =============================================================================
# israel_2026_completo.R
# Israel, elección de la Knéset del 27-oct-2026: mapa descriptivo (Schofield y
# Sened, uso semicuantitativo). Validación de datos + Figuras 1, 1b, 2, 3 y 4 +
# tablas derivadas. Sin modelos ni inferencia: solo conteos, sumas y posiciones.
#
# Cómo correrlo (Windows, macOS o Linux; R >= 4.2):
#   1. Abrir codigo-reporte.Rproj en RStudio y luego abrir este archivo y presionar "Source".
#   2. O desde una terminal ubicada en la carpeta del proyecto:
#        Rscript israel_2026_completo.R
# Las rutas se resuelven con {here} a partir de la carpeta del proyecto (la que
# contiene codigo-reporte.Rproj), así que no hay rutas absolutas ni setwd().
#
# Estructura esperada:
#   codigo-reporte.Rproj
#   israel_2026_completo.R   <- este archivo
#   Datos/                   <- CSV de entrada (no se modifican)
#   output/                  <- figuras y tablas (se crea si no existe)
# =============================================================================

# ---- 0. Paquetes y raíz del proyecto -----------------------------------------
pk <- c("here", "tidyverse", "ggrepel", "ggraph", "igraph", "scales", "patchwork", "ragg")
falta <- pk[!vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
if (length(falta)) install.packages(falta, repos = "https://cloud.r-project.org")

suppressPackageStartupMessages({
  library(tidyverse)
  library(ggrepel)
  library(ggraph)
  library(igraph)
})

# Declara dónde está este archivo dentro del proyecto; here() parte de ahí.
here::i_am("israel_2026_completo.R")

# =============================================================================
# PARTE 1. FUNCIONES Y CONSTANTES
# =============================================================================

# Consola en UTF-8 en macOS/Linux (Rscript puede arrancar con locale "C"); solo
# afecta la impresión. En Windows, R >= 4.2 ya usa UTF-8.
if (.Platform$OS.type != "windows") {
  invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))
}

# ---- Rutas (relativas a la raíz del proyecto, vía {here}) --------------------
DATA_DIR <- here::here("Datos")
OUT_DIR  <- here::here("output")
if (!file.exists(file.path(DATA_DIR, "nodos_partidos.csv"))) {
  stop("No encuentro Datos/nodos_partidos.csv en la raíz del proyecto (",
       here::here(), "). Revisa que la carpeta Datos/ esté junto a este script.")
}
dir.create(OUT_DIR, showWarnings = FALSE)

# Ruta para imprimir: relativa al proyecto, sin la parte de cada computadora
rel <- function(path) {
  raiz <- paste0(here::here(), "/")
  ifelse(startsWith(path, raiz), substring(path, nchar(raiz) + 1), path)
}

# ---- Lectura: todo como texto, sin adivinar tipos ----------------------------
# na = character() conserva "" como "" para decidir los NA explícitamente.
read_chr <- function(file) {
  readr::read_csv(
    file.path(DATA_DIR, file),
    col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = "UTF-8"),
    na = character(),
    trim_ws = TRUE,
    progress = FALSE
  )
}

blank_to_na <- function(x) dplyr::if_else(x == "", NA_character_, x)

load_raw <- function() {
  list(
    partidos   = read_chr("nodos_partidos.csv"),
    lideres    = read_chr("nodos_lideres.csv"),
    posiciones = read_chr("posiciones_variables.csv"),
    encuestas  = read_chr("encuestas_escanos.csv"),
    vetos      = read_chr("vetos_lideres.csv")
  )
}

# ---- Constantes del proyecto -------------------------------------------------
PARTY_IDS <- sprintf("P%02d", 1:14)
LEADER_IDS <- sprintf("L%02d", 1:17)
VARS <- c("A", "B", "C", "D")

POS_REGEX <- "^[+-]?[0-2]$"

EXPECTED_NA <- c("P03-A", "P10-B", "P11-B", "P11-D", "P14-A")

ENC_PRINCIPAL <- "Maariv/Lazar"
ENC_SENSIB    <- "N12/Midgam"

# Bloques definidos a mano (nodos_partidos.bloque es texto libre)
BLOQUES <- tibble::tribble(
  ~partido_id, ~bloque_std,
  "P01", "Bloque de Netanyahu",
  "P06", "Bloque de Netanyahu",
  "P07", "Bloque de Netanyahu",
  "P08", "Bloque de Netanyahu",
  "P09", "Bloque de Netanyahu",
  "P12", "Bloque de Netanyahu",
  "P02", "Oposición sionista",
  "P03", "Oposición sionista",
  "P04", "Oposición sionista",
  "P05", "Oposición sionista",
  "P14", "Oposición sionista",
  "P10", "Partidos árabes",
  "P11", "Partidos árabes",
  "P13", "Sin alinear"
)
BLOQUE_NIVELES <- c("Bloque de Netanyahu", "Oposición sionista",
                    "Partidos árabes", "Sin alinear")

# Sumas esperadas por bloque y encuesta (aserción, no ajuste)
BLOQUE_SUMAS_ESPERADAS <- tibble::tribble(
  ~encuesta,       ~bloque_std,            ~esperado,
  "Maariv/Lazar",  "Bloque de Netanyahu",  52L,
  "Maariv/Lazar",  "Oposición sionista",   52L,
  "Maariv/Lazar",  "Partidos árabes",      12L,
  "Maariv/Lazar",  "Sin alinear",           4L,
  "N12/Midgam",    "Bloque de Netanyahu",  49L,
  "N12/Midgam",    "Oposición sionista",   54L,
  "N12/Midgam",    "Partidos árabes",      13L,
  "N12/Midgam",    "Sin alinear",           4L
)

# Líder principal de los partidos con más de un líder en nodos_lideres
LIDER_PRINCIPAL_MANUAL <- c(P01 = "L01", P03 = "L03", P09 = "L17", P13 = "L14")

# ---- Tablas limpias ----------------------------------------------------------
clean_posiciones <- function(pos_raw) {
  pos_raw |>
    mutate(
      posicion_txt = posicion,
      posicion = as.numeric(blank_to_na(posicion)), # "+1" -> 1; "" -> NA
      clave = paste(partido_id, variable, sep = "-")
    )
}

clean_encuestas <- function(enc_raw) {
  enc_raw |> mutate(escanos = as.integer(escanos))
}

# partido_id -> leader_id principal (falla si un partido no tiene regla única)
lider_principal <- function(lideres) {
  auto <- lideres |>
    group_by(partido_id) |>
    summarise(n = n(), leader_id = first(leader_id), .groups = "drop")
  out <- setNames(auto$leader_id, auto$partido_id)
  multi <- auto$partido_id[auto$n > 1]
  sin_regla <- setdiff(multi, names(LIDER_PRINCIPAL_MANUAL))
  if (length(sin_regla) > 0) {
    stop("Partidos con varios líderes y sin líder principal definido: ",
         paste(sin_regla, collapse = ", "))
  }
  out[names(LIDER_PRINCIPAL_MANUAL)] <- LIDER_PRINCIPAL_MANUAL
  out[sort(names(out))]
}

# ---- Resolución de IDs en vetos ----------------------------------------------
# Devuelve una fila por arista resuelta (un objetivo compuesto da varias filas).
# tipo_resolucion: "lider", "partido->lider", "placeholder", "no_resuelto"
resolve_id <- function(id, lp) {
  id <- str_trim(id)
  if (str_detect(id, "^\\(")) {
    return(tibble(parte = id, leader_id = NA_character_,
                  partido_id_obj = NA_character_, tipo_resolucion = "placeholder"))
  }
  partes <- str_split(id, "/", simplify = FALSE)[[1]] |> str_trim()
  purrr::map_dfr(partes, function(p) {
    if (p %in% LEADER_IDS) {
      tibble(parte = p, leader_id = p, partido_id_obj = NA_character_,
             tipo_resolucion = "lider")
    } else if (p %in% PARTY_IDS && p %in% names(lp)) {
      tibble(parte = p, leader_id = unname(lp[p]), partido_id_obj = p,
             tipo_resolucion = "partido->lider")
    } else {
      tibble(parte = p, leader_id = NA_character_, partido_id_obj = NA_character_,
             tipo_resolucion = "no_resuelto")
    }
  })
}

resolve_vetos <- function(vetos, lideres) {
  lp <- lider_principal(lideres)
  lid2party <- setNames(lideres$partido_id, lideres$leader_id)

  em <- vetos |>
    select(veto_id, emisor_id) |>
    mutate(r = purrr::map(emisor_id, resolve_id, lp = lp)) |>
    unnest(r) |>
    transmute(veto_id, emisor_id,
              from = leader_id,
              res_emisor = tipo_resolucion)

  ob <- vetos |>
    select(veto_id, objetivo_id) |>
    mutate(r = purrr::map(objetivo_id, resolve_id, lp = lp)) |>
    unnest(r) |>
    transmute(veto_id, objetivo_id, objetivo_parte = parte,
              to = leader_id, res_objetivo = tipo_resolucion)

  vetos |>
    select(veto_id, emisor, objetivo, objetivo_tipo, apunta_a, tipo_veto,
           variable, confianza) |>
    left_join(em, by = "veto_id") |>
    left_join(ob, by = "veto_id", relationship = "one-to-many") |>
    mutate(
      partido_emisor  = unname(lid2party[from]),
      partido_objetivo = unname(lid2party[to])
    ) |>
    relocate(veto_id, emisor_id, from, partido_emisor, objetivo_id,
             objetivo_parte, to, partido_objetivo)
}

# ---- Clasificación de filas de vetos -----------------------------------------
# Según codebook.csv (versión del 2026-10-12 04:26):
#   demanda_cartera = no es veto (V21) -> fuera del grafo y de los conteos de veto.
#   respaldo        = respaldo positivo (V29, V30) -> se dibuja aparte y no cuenta
#                     como veto recibido.
#   objetivo entre paréntesis (placeholder) -> fuera del grafo (incluye V14,
#   "Likud sin Netanyahu", recodificado así en el CSV).
TIPOS_VETO <- c("exclusion", "condicionado", "apoyo", "respaldo", "demanda_cartera")

classify_vetos <- function(res) {
  res |>
    mutate(
      clase = case_when(
        tipo_veto == "demanda_cartera" ~ "demanda_cartera",
        tipo_veto == "respaldo"        ~ "respaldo",
        TRUE                           ~ "veto"
      ),
      motivo_no_grafo = case_when(
        clase == "demanda_cartera" ~ "demanda_cartera: no es veto (exigencia de cartera)",
        res_objetivo == "placeholder" ~ "Objetivo no es un líder ni un partido (condición de política, grupo, forma de gobierno o partido sin su líder)",
        TRUE ~ NA_character_
      ),
      dibujado = is.na(motivo_no_grafo),
      estilo = tipo_veto
    )
}

# ---- Etiquetas cortas --------------------------------------------------------
PARTIDO_CORTO <- c(
  P01 = "Likud", P02 = "Yashar", P03 = "B'Yachad", P04 = "Los Demócratas",
  P05 = "Yisrael Beiteinu", P06 = "Otzma Yehudit", P07 = "RZ–Zehut",
  P08 = "Shas", P09 = "UTJ", P10 = "Lista Conjunta", P11 = "Ra'am",
  P12 = "Amcha Yisrael", P13 = "Reservistas", P14 = "Azul y Blanco"
)

# Paleta Okabe-Ito (apta para daltonismo)
PAL_BLOQUE <- c(
  "Bloque de Netanyahu" = "#0072B2",
  "Oposición sionista"  = "#E69F00",
  "Partidos árabes"     = "#009E73",
  "Sin alinear"         = "#CC79A7"
)
ALPHA_CONF <- c(B = 1, C = 0.55)

VAR_ETIQ <- c(
  A = "A. Seguridad / cuestión palestina\n(−2 separación, dos Estados … +2 soberanía, anexión)",
  B = "B. Religión–Estado / reclutamiento\n(−2 servicio universal con sanciones … +2 exenciones haredíes)",
  C = "C. Actitud hacia Netanyahu\n(−2 veto total … +2 apoyo explícito)",
  D = "D. Reforma judicial\n(−2 revertirla … +2 profundizarla)"
)

# ---- Tabla por partido (posiciones, confianza, escaños, vetos) ---------------
build_party_table <- function(raw) {
  pos <- clean_posiciones(raw$posiciones)
  enc <- clean_encuestas(raw$encuestas)
  res <- classify_vetos(resolve_vetos(raw$vetos, raw$lideres))

  pos_w <- pos |> select(partido_id, variable, posicion) |>
    pivot_wider(names_from = variable, values_from = posicion)
  conf_w <- pos |> select(partido_id, variable, confianza) |>
    pivot_wider(names_from = variable, values_from = confianza, names_prefix = "conf_")
  seats <- enc |> select(encuesta, partido_id, escanos) |>
    pivot_wider(names_from = encuesta, values_from = escanos) |>
    rename(escanos_maariv = all_of(ENC_PRINCIPAL), escanos_n12 = all_of(ENC_SENSIB))

  # Conteos: una fila de veto cuenta una vez por partido emisor / objetivo
  # (P10/P11 cuenta para ambos). demanda_cartera fuera; respaldos en columnas
  # aparte; objetivos placeholder no cuentan como recibidos.
  cnt <- function(d, col, nm) {
    d |> filter(!is.na(.data[[col]])) |> distinct(veto_id, .data[[col]]) |>
      count(.data[[col]], name = nm) |> rename(partido_id = 1)
  }
  v_ <- res |> filter(clase == "veto")
  r_ <- res |> filter(clase == "respaldo")

  raw$partidos |>
    select(partido_id, partido, lider) |>
    mutate(partido_corto = unname(PARTIDO_CORTO[partido_id])) |>
    left_join(BLOQUES, by = "partido_id") |>
    left_join(pos_w, by = "partido_id") |>
    left_join(conf_w, by = "partido_id") |>
    left_join(seats, by = "partido_id") |>
    left_join(cnt(v_, "partido_emisor",  "n_vetos_emitidos"),     by = "partido_id") |>
    left_join(cnt(v_, "partido_objetivo", "n_vetos_recibidos"),    by = "partido_id") |>
    left_join(cnt(r_, "partido_emisor",  "n_respaldos_emitidos"),  by = "partido_id") |>
    left_join(cnt(r_, "partido_objetivo", "n_respaldos_recibidos"), by = "partido_id") |>
    mutate(across(starts_with("n_"), ~ replace_na(.x, 0L)),
           bloque = factor(bloque_std, levels = BLOQUE_NIVELES)) |>
    select(-bloque_std)
}

poll_label <- function(raw, encuesta) {
  e <- raw$encuestas |> filter(.data$encuesta == !!encuesta) |> slice(1)
  sprintf("%s (campo %s, n=%s)", e$encuesta, e$fecha_campo, e$n)
}

save_png <- function(plot, file, width = 10, height = 8) {
  ggsave(file.path(OUT_DIR, file), plot, device = ragg::agg_png,
         width = width, height = height, dpi = 300, units = "in", bg = "white")
  file.path(OUT_DIR, file)
}

# ---- Desplazamiento determinista de puntos coincidentes ----------------------
# Puntos con la misma coordenada se colocan en un círculo de radio r alrededor
# de la coordenada verdadera, ordenados por partido_id (sin aleatoriedad).
offset_coincident <- function(d, r = 0.18) {
  d |>
    group_by(x_true, y_true) |>
    arrange(partido_id, .by_group = TRUE) |>
    mutate(
      n_grupo = n(),
      ang = if_else(n_grupo > 1, 3 * pi / 4 - 2 * pi * (row_number() - 1) / n_grupo, 0),
      x_plot = x_true + if_else(n_grupo > 1, r * cos(ang), 0),
      y_plot = y_true + if_else(n_grupo > 1, r * sin(ang), 0)
    ) |>
    ungroup()
}

# ---- Mapa de posiciones (Fig. 1, 1b y 2) -------------------------------------
# xv, yv: variables ("A","B","C","D"); seats_col: columna de escaños.
POS_SD <- -3.0    # coordenada de la franja "sin dato"
DIV_SD <- -2.55   # divisor punteado
plot_position_map <- function(pt, xv, yv, seats_col, titulo, subtitulo, caption,
                              notas_especiales = TRUE, max_size = 22) {
  d <- pt |>
    transmute(
      partido_id, partido_corto, bloque,
      x = .data[[xv]], y = .data[[yv]],
      cx = .data[[paste0("conf_", xv)]], cy = .data[[paste0("conf_", yv)]],
      escanos = .data[[seats_col]]
    ) |>
    mutate(
      sin_dato = is.na(x) | is.na(y),
      # confianza del punto: la más baja de los ejes con dato (C si alguno es C)
      conf = case_when(
        is.na(x) ~ cy, is.na(y) ~ cx,
        cx == "C" | cy == "C" ~ "C", TRUE ~ "B"
      ),
      x_true = if_else(is.na(x), POS_SD, x),
      y_true = if_else(is.na(y), POS_SD, y),
      bajo_umbral = escanos == 0,
      etiqueta = if_else(bajo_umbral,
                         paste0(partido_corto, " (bajo umbral)"),
                         paste0(partido_corto, " (", escanos, ")"))
    ) |>
    offset_coincident()

  if (notas_especiales && xv == "A") {
    d <- d |> mutate(etiqueta = if_else(partido_id == "P09",
                                        paste0(etiqueta, "\nA dividido"), etiqueta))
  }

  cruces <- d |> filter(n_grupo > 1) |> distinct(x_true, y_true)
  # la franja "sin dato" solo se agrega en el eje que tiene NA
  lim_x <- c(if (any(is.na(d$x))) POS_SD - 0.45 else -2.45, 2.45)
  lim_y <- c(if (any(is.na(d$y))) POS_SD - 0.45 else -2.45, 2.45)
  brk_x <- if (any(is.na(d$x))) c(POS_SD, -2:2) else -2:2
  brk_y <- if (any(is.na(d$y))) c(POS_SD, -2:2) else -2:2
  num <- c("−2", "−1", "0", "+1", "+2")
  lab_x <- if (any(is.na(d$x))) c("sin\ndato", num) else num
  lab_y <- if (any(is.na(d$y))) c("sin\ndato", num) else num

  p <- ggplot(d, aes(x_plot, y_plot))

  # franja "sin dato" sombreada y separada con línea punteada
  if (any(is.na(d$x))) p <- p +
    annotate("rect", xmin = lim_x[1], xmax = DIV_SD, ymin = lim_y[1], ymax = lim_y[2], fill = "grey93") +
    geom_vline(xintercept = DIV_SD, linetype = "dashed", colour = "grey45")
  if (any(is.na(d$y))) p <- p +
    annotate("rect", xmin = lim_x[1], xmax = lim_x[2], ymin = lim_y[1], ymax = DIV_SD, fill = "grey93") +
    geom_hline(yintercept = DIV_SD, linetype = "dashed", colour = "grey45")

  p <- p +
    geom_hline(yintercept = 0, colour = "grey55", linewidth = 0.5) +
    geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.5) +
    geom_point(data = cruces, aes(x_true, y_true), inherit.aes = FALSE,
                      shape = 3, size = 3, colour = "grey40", stroke = 0.6)

  # UTJ dividido en A: segmento de 0 a +1
  if (notas_especiales && xv == "A") {
    utj <- d |> filter(partido_id == "P09")
    p <- p + geom_segment(data = utj, aes(x = 0, xend = x_plot, y = y_plot, yend = y_plot),
                          inherit.aes = FALSE, colour = PAL_BLOQUE[["Bloque de Netanyahu"]],
                          linewidth = 1.1, lineend = "round")
  }

  p +
    # con dato y escaños > 0: relleno, área ∝ escaños
    geom_point(data = filter(d, !sin_dato, !bajo_umbral),
               aes(size = escanos, fill = bloque, alpha = conf),
               shape = 21, colour = "grey15", stroke = 0.4,
               show.legend = TRUE) + # dibuja la clave de bloques sin puntos rellenos
    # sin dato en un eje (escaños > 0): hueco, área ∝ escaños
    geom_point(data = filter(d, sin_dato, !bajo_umbral),
               aes(size = escanos, colour = bloque, alpha = conf),
               shape = 21, fill = NA, stroke = 1.3) +
    # bajo umbral: marcador hueco pequeño de tamaño fijo
    geom_point(data = filter(d, bajo_umbral),
               aes(colour = bloque, alpha = conf),
               shape = 21, fill = NA, size = 3.2, stroke = 1.3) +
    ggrepel::geom_text_repel(
      aes(label = etiqueta), size = 3.6, lineheight = 0.9, seed = 42,
      box.padding = 0.7, point.padding = 0.5, min.segment.length = 0,
      segment.colour = "grey50", segment.size = 0.3, max.overlaps = Inf
    ) +
    scale_size_area(max_size = max_size, name = "Escaños",
                    breaks = c(5, 10, 20)) +
    scale_fill_manual(values = PAL_BLOQUE, name = "Bloque", drop = FALSE) +
    scale_colour_manual(values = PAL_BLOQUE, guide = "none", drop = FALSE) +
    scale_alpha_manual(values = ALPHA_CONF, name = "Confianza",
                       labels = c(B = "B: prensa seria (2+ fuentes)",
                                  C = "C: fuente única"), drop = FALSE) +
    scale_x_continuous(breaks = brk_x, labels = lab_x, limits = lim_x, expand = expansion(0)) +
    scale_y_continuous(breaks = brk_y, labels = lab_y, limits = lim_y, expand = expansion(0)) +
    coord_fixed() +
    labs(x = VAR_ETIQ[[xv]], y = VAR_ETIQ[[yv]],
         title = titulo, subtitle = subtitulo, caption = caption) +
    guides(fill = guide_legend(order = 1, override.aes = list(
             size = 5, shape = 21, alpha = 1, fill = unname(PAL_BLOQUE))),
           size = guide_legend(order = 2, override.aes = list(fill = "grey70")),
           alpha = guide_legend(order = 3, override.aes = list(size = 5, fill = "grey30"))) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey90"),
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot",
      plot.caption = element_text(hjust = 0, size = 9, colour = "grey25", lineheight = 1.1),
      plot.caption.position = "plot",
      legend.position = "right",
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

# =============================================================================
# PARTE 2. VALIDACIÓN (Paso 0): reporte PASS/FAIL/WARN
# Se detiene con error si hay algún FAIL; no se "arregla" ningún dato.
# =============================================================================
report <- tibble(estado = character(), chequeo = character(), detalle = character())
check <- function(ok, chequeo, detalle_fail = "", detalle_ok = "") {
  report <<- add_row(report, estado = if (isTRUE(ok)) "PASS" else "FAIL",
                     chequeo = chequeo,
                     detalle = if (isTRUE(ok)) detalle_ok else detalle_fail)
  invisible(ok)
}
warn <- function(chequeo, detalle) {
  report <<- add_row(report, estado = "WARN", chequeo = chequeo, detalle = detalle)
}
fmt <- function(x) if (length(x) == 0) "(ninguno)" else paste(x, collapse = ", ")

raw <- load_raw()

# ---- 0. Sin retornos de carro residuales (archivos CRLF) ---------------------
cr <- purrr::imap_int(raw, ~ sum(purrr::map_int(.x, function(col) sum(str_detect(col, "\r")))))
check(all(cr == 0), "Sin '\\r' residual tras leer CRLF",
      paste(names(cr)[cr > 0], collapse = ", "))

# ---- 1. Conteos de filas ------------------------------------------------------
n_esp <- c(partidos = 14, lideres = 17, posiciones = 56, encuestas = 28, vetos = 31)
for (t in names(n_esp)) {
  check(nrow(raw[[t]]) == n_esp[[t]], sprintf("Filas en %s = %d", t, n_esp[[t]]),
        sprintf("hay %d", nrow(raw[[t]])))
}

# ---- 2. Llaves únicas y completas --------------------------------------------
p <- raw$partidos; l <- raw$lideres; v <- raw$vetos
check(setequal(p$partido_id, PARTY_IDS) && !anyDuplicated(p$partido_id),
      "partido_id = P01..P14, únicos", fmt(p$partido_id))
check(setequal(l$leader_id, LEADER_IDS) && !anyDuplicated(l$leader_id),
      "leader_id = L01..L17, únicos", fmt(l$leader_id))
check(setequal(v$veto_id, sprintf("V%02d", 1:31)) && !anyDuplicated(v$veto_id),
      "veto_id = V01..V31, únicos", fmt(v$veto_id))

pos_key <- paste(raw$posiciones$partido_id, raw$posiciones$variable)
check(!anyDuplicated(pos_key) &&
        setequal(pos_key, as.vector(outer(PARTY_IDS, VARS, paste))),
      "posiciones: 14 x 4 (partido x A-D), sin duplicados",
      fmt(pos_key[duplicated(pos_key)]))

enc_key <- paste(raw$encuestas$encuesta, raw$encuestas$partido_id)
check(!anyDuplicated(enc_key) &&
        setequal(unique(raw$encuestas$encuesta), c(ENC_PRINCIPAL, ENC_SENSIB)) &&
        all(table(raw$encuestas$encuesta) == 14),
      "encuestas: 2 encuestas x 14 partidos, sin duplicados",
      fmt(enc_key[duplicated(enc_key)]))

for (t in c("posiciones", "encuestas", "lideres")) {
  huerf <- setdiff(raw[[t]]$partido_id, p$partido_id)
  check(length(huerf) == 0, sprintf("partido_id de %s existe en nodos_partidos", t),
        fmt(huerf))
}

# Nombres de partido coherentes entre tablas (detecta filas cruzadas)
nm <- setNames(p$partido, p$partido_id)
mis_pos <- raw$posiciones |> filter(partido != nm[partido_id])
mis_enc <- raw$encuestas  |> filter(partido != nm[partido_id])
check(nrow(mis_pos) == 0 && nrow(mis_enc) == 0,
      "Nombre de partido coincide con partido_id en posiciones y encuestas",
      fmt(c(paste("pos", mis_pos$partido_id, mis_pos$variable),
            paste("enc", mis_enc$encuesta, mis_enc$partido_id))))

# ---- 3. Posiciones -----------------------------------------------------------
pr <- raw$posiciones
no_vacias <- pr$posicion[pr$posicion != ""]
malas <- pr |> filter(posicion != "", !str_detect(posicion, POS_REGEX))
check(nrow(malas) == 0, "posicion no vacía cumple ^[+-]?[0-2]$",
      fmt(paste0(malas$partido_id, "-", malas$variable, "='", malas$posicion, "'")),
      sprintf("%d valores; distintos: %s", length(no_vacias),
              fmt(sort(unique(no_vacias)))))

pos <- clean_posiciones(pr)
incoh <- pos |> filter(is.na(posicion) != (estado == "sin_dato"))
check(nrow(incoh) == 0, "is.na(posicion) <=> estado == 'sin_dato'", fmt(incoh$clave))
check(all(pos$estado %in% c("dato", "sin_dato")), "estado ∈ {dato, sin_dato}",
      fmt(unique(pos$estado)))
na_obs <- pos$clave[is.na(pos$posicion)]
check(setequal(na_obs, EXPECTED_NA), "Exactamente 5 NA: P03-A, P10-B, P11-B, P11-D, P14-A",
      sprintf("observados: %s", fmt(na_obs)), fmt(na_obs))
check(all(pos$confianza %in% c("B", "C")), "confianza de posiciones ∈ {B, C}",
      fmt(unique(pos$confianza)),
      sprintf("B=%d, C=%d", sum(pos$confianza == "B"), sum(pos$confianza == "C")))

# ---- 4. Encuestas y bloques --------------------------------------------------
check(all(str_detect(raw$encuestas$escanos, "^[0-9]+$")), "escanos son enteros >= 0",
      fmt(raw$encuestas$escanos[!str_detect(raw$encuestas$escanos, "^[0-9]+$")]))
enc <- clean_encuestas(raw$encuestas)

tot <- enc |> group_by(encuesta) |> summarise(total = sum(escanos), .groups = "drop")
for (i in seq_len(nrow(tot))) {
  check(tot$total[i] == 120, sprintf("%s suma 120", tot$encuesta[i]),
        sprintf("suma %d", tot$total[i]))
}

check(setequal(BLOQUES$partido_id, PARTY_IDS) && !anyDuplicated(BLOQUES$partido_id),
      "Mapeo de bloques cubre P01..P14 una sola vez", fmt(setdiff(PARTY_IDS, BLOQUES$partido_id)))

bsum <- enc |> left_join(BLOQUES, by = "partido_id") |>
  group_by(encuesta, bloque_std) |>
  summarise(obs = sum(escanos), partidos = paste(partido_id, collapse = "+"),
            .groups = "drop") |>
  full_join(BLOQUE_SUMAS_ESPERADAS, by = c("encuesta", "bloque_std"))
for (i in seq_len(nrow(bsum))) {
  b <- bsum[i, ]
  check(isTRUE(b$obs == b$esperado),
        sprintf("Bloque %s / %s = %d", b$encuesta, b$bloque_std, b$esperado),
        sprintf("observado %s (%s)", b$obs, b$partidos))
}

cero <- enc |> filter(escanos == 0) |> mutate(k = paste(encuesta, partido_id))
check(setequal(cero$k, c("Maariv/Lazar P14", "N12/Midgam P14", "N12/Midgam P12")),
      "Partidos con 0 escaños: P14 (ambas), P12 (N12)", fmt(cero$k), fmt(cero$k))

# ---- 5. Vetos ----------------------------------------------------------------
tipos_ok  <- TIPOS_VETO
apunta_ok <- c("persona", "partido", "politica", "grupo_personas", "mixto")
check(all(v$tipo_veto %in% tipos_ok), "tipo_veto ∈ categorías esperadas",
      fmt(unique(setdiff(v$tipo_veto, tipos_ok))))
check(all(v$apunta_a %in% apunta_ok), "apunta_a ∈ categorías esperadas",
      fmt(unique(setdiff(v$apunta_a, apunta_ok))))
check(all(v$confianza %in% c("B", "C")), "confianza de vetos ∈ {B, C}",
      fmt(unique(v$confianza)),
      sprintf("B=%d, C=%d", sum(v$confianza == "B"), sum(v$confianza == "C")))

dc <- v |> filter(tipo_veto == "demanda_cartera")
check(identical(dc$veto_id, "V21"), "demanda_cartera solo en V21 (se excluye del grafo)",
      fmt(dc$veto_id))

lp <- lider_principal(l)
check(all(PARTY_IDS %in% names(lp)), "Cada partido tiene un líder principal",
      fmt(setdiff(PARTY_IDS, names(lp))), fmt(paste0(names(lp), "→", lp)))

res <- resolve_vetos(v, l)
no_res <- res |> filter(res_emisor == "no_resuelto" | res_objetivo == "no_resuelto")
check(nrow(no_res) == 0, "Todo emisor_id / objetivo_id se resuelve o es placeholder",
      fmt(paste0(no_res$veto_id, " (", no_res$emisor_id, " -> ", no_res$objetivo_parte, ")")))
check(all(res$res_emisor != "placeholder"), "Ningún emisor es placeholder",
      fmt(res$veto_id[res$res_emisor == "placeholder"]))

ph <- res |> filter(res_objetivo == "placeholder")
warn("Vetos con objetivo placeholder (no van al grafo)",
     fmt(paste0(ph$veto_id, " ", ph$objetivo_id)))

# --- Revisiones semánticas (WARN, no se corrige nada) ---
ot <- v |> filter(!objetivo_tipo %in% c("persona", "partido", "politica", "grupo_personas"))
if (nrow(ot)) warn("objetivo_tipo fuera de {persona, partido, politica, grupo_personas}",
                   fmt(paste0(ot$veto_id, "=", ot$objetivo_tipo)))

mm <- v |> filter(
  (apunta_a == "persona" & !str_detect(objetivo_id, "^L")) |
  (apunta_a %in% c("partido", "politica") & str_detect(objetivo_id, "^L\\d"))
)
if (nrow(mm)) warn("apunta_a no coincide con el tipo de objetivo_id",
                   fmt(paste0(mm$veto_id, " apunta_a=", mm$apunta_a, " objetivo_id=",
                              mm$objetivo_id, " ('", mm$objetivo, "')")))

rp <- v |> filter(tipo_veto == "respaldo")
check(setequal(rp$veto_id, c("V29", "V30")), "respaldo (no es veto) solo en V29, V30",
      fmt(rp$veto_id), fmt(paste0(rp$veto_id, " ", rp$emisor, " -> ", rp$objetivo)))
ap <- v |> filter(tipo_veto == "apoyo")
warn("Filas tipo 'apoyo' (= no sostiene una fórmula de gobierno)",
     fmt(paste0(ap$veto_id, " ", ap$emisor, " -> ", ap$objetivo)))

arab <- v |> filter(objetivo_id %in% c("P10", "P11"),
                    str_detect(objetivo, regex("partidos árabes", ignore_case = TRUE)))
if (nrow(arab)) warn("objetivo_id de un solo partido pero el texto dice 'partidos árabes'",
                     fmt(paste0(arab$veto_id, " objetivo_id=", arab$objetivo_id,
                                " ('", arab$objetivo, "')")))

dup <- res |> filter(!is.na(to), tipo_veto != "demanda_cartera") |>
  group_by(from, to) |> filter(n() > 1) |>
  summarise(vetos = paste(veto_id, collapse = "+"), .groups = "drop")
if (nrow(dup)) warn("Pares emisor→objetivo repetidos (se dibujan en abanico)",
                    fmt(paste0(dup$from, "→", dup$to, " [", dup$vetos, "]")))

# ---- 6. Tabla resumen por partido -------------------------------------------
any_fail <- any(report$estado == "FAIL")

if (!any_fail) {
  party_summary <- build_party_table(raw) |>
    select(partido_id, partido, lider, bloque, A, B, C, D,
           escanos_maariv, escanos_n12, n_vetos_emitidos, n_vetos_recibidos,
           n_respaldos_emitidos, n_respaldos_recibidos)
  readr::write_csv(party_summary, file.path(OUT_DIR, "party_summary.csv"), na = "NA")
}

# ---- Reporte -----------------------------------------------------------------
cat("\n================ REPORTE DE VALIDACIÓN (Paso 0) ================\n")
cat(sprintf("Proyecto: %s\nDatos: %s/   Salidas: %s/\n\n", here::here(), rel(DATA_DIR), rel(OUT_DIR)))
for (i in seq_len(nrow(report))) {
  r <- report[i, ]
  cat(sprintf("[%s] %s%s\n", r$estado, r$chequeo,
              if (nzchar(r$detalle)) paste0("\n        ", r$detalle) else ""))
}
cat(sprintf("\nResumen: %d PASS, %d FAIL, %d WARN\n",
            sum(report$estado == "PASS"), sum(report$estado == "FAIL"),
            sum(report$estado == "WARN")))

if (any_fail) stop("Validación con FAIL: no se generan tablas ni figuras.")

cat("\nEscrito: output/party_summary.csv\n")
options(width = 200)
print(as.data.frame(party_summary), row.names = FALSE)

# =============================================================================
# PARTE 3. FIGURAS Y TABLAS DE VETOS
# =============================================================================
raw <- load_raw()
pt  <- build_party_table(raw)
creados <- character()

FUENTE <- "Elaboración propia con prensa israelí e IDI, 2025–oct 2026."
NOTA_ORDINAL <- paste(
  "Posiciones ordinales (−2 a +2) codificadas a partir de declaraciones de 2025–oct 2026; no son estimaciones.",
  "Los puntos con la misma posición se separan en un círculo pequeño alrededor de la coordenada real (marcada con +);",
  "el desplazamiento es solo visual.", sep = "\n")
NOTA_MARCAS <- paste(
  "Círculo hueco: sin dato en uno de los ejes (franja gris, fuera de la cuadrícula; no se imputa).",
  "Marcador hueco pequeño: 0 escaños en la encuesta (bajo el umbral de 3.25%). Transparencia: confianza C (fuente única).",
  sep = "\n")

# ---- Fig. 1 y 1b: A x B -------------------------------------------------------
caption_ab <- function(enc) paste(
  paste(FUENTE, "Escaños:", poll_label(raw, enc), "— área de la burbuja proporcional."),
  NOTA_ORDINAL, NOTA_MARCAS,
  "UTJ en A: dividido (Agudat Yisrael +1, Degel HaTorah 0); el segmento va de 0 a +1.",
  "Lista Conjunta sin dato en B: no comparable (rechaza el reclutamiento por antimilitarismo, no por motivos religiosos).",
  sep = "\n")

for (cfg in list(
  list(col = "escanos_maariv", enc = ENC_PRINCIPAL, file = "fig1_mapa_seguridad_religion.png"),
  list(col = "escanos_n12",    enc = ENC_SENSIB,    file = "fig1b_mapa_seguridad_religion_N12.png")
)) {
  p <- plot_position_map(
    pt, "A", "B", cfg$col,
    titulo = "Israel 2026: seguridad y religión–Estado no ordenan igual a los partidos",
    subtitulo = sprintf("Posición de 14 listas en los ejes A y B; tamaño según %s", cfg$enc),
    caption = caption_ab(cfg$enc)
  )
  creados <- c(creados, save_png(p, cfg$file))
}

# ---- Fig. 2: C x D ------------------------------------------------------------
p2 <- plot_position_map(
  pt, "C", "D", "escanos_maariv",
  titulo = "Israel 2026: Netanyahu y la reforma judicial como ejes internos",
  subtitulo = sprintf("Posición de 14 listas en los ejes C y D; tamaño según %s", ENC_PRINCIPAL),
  caption = paste(
    paste(FUENTE, "Escaños:", poll_label(raw, ENC_PRINCIPAL), "— área de la burbuja proporcional."),
    NOTA_ORDINAL, NOTA_MARCAS,
    "Ra'am sin dato en D: no quiso fijar posición (Ynet, 22-sep-2026). Muchas posiciones en D provienen de un solo cuestionario de Ynet (confianza C).",
    sep = "\n")
)
creados <- c(creados, save_png(p2, "fig2_mapa_netanyahu_reforma.png"))

# ---- Fig. 3: matriz de posiciones --------------------------------------------
pos <- clean_posiciones(raw$posiciones)
orden <- pt |> arrange(desc(escanos_maariv), partido_id) |>
  mutate(fila = sprintf("%s (%d)", partido_corto, escanos_maariv))
hm <- pos |>
  left_join(select(orden, partido_id, fila), by = "partido_id") |>
  mutate(
    fila = factor(fila, levels = rev(orden$fila)),
    col = factor(variable, levels = VARS,
                 labels = c("A.\nSeguridad\n", "B.\nReligión–\nEstado", "C.\nNetanyahu\n", "D.\nReforma\njudicial")),
    marca = case_when(clave == "P09-A" ~ "*", clave == "P10-B" ~ "**", TRUE ~ ""),
    txt = if_else(is.na(posicion), paste0("s/d", marca),
                  paste0(if_else(posicion > 0, "+", ""), posicion, marca,
                         if_else(confianza == "C", "\n(C)", "")))
  )

p3 <- ggplot(hm, aes(col, fila)) +
  geom_tile(aes(fill = posicion, alpha = confianza), colour = "white", linewidth = 1) +
  geom_tile(data = filter(hm, is.na(posicion)), fill = "grey88", colour = "white", linewidth = 1) +
  geom_text(aes(label = txt), size = 3.8, lineheight = 0.85) +
  scale_fill_distiller(palette = "RdBu", direction = -1, limits = c(-2, 2),
                       breaks = -2:2, labels = c("−2", "−1", "0", "+1", "+2"),
                       na.value = "grey88", name = "Posición") +
  scale_alpha_manual(values = ALPHA_CONF, name = "Confianza",
                     labels = c(B = "B", C = "C (fuente única)")) +
  scale_x_discrete(position = "top") +
  labs(
    x = NULL, y = NULL,
    title = "Qué sabemos de cada partido",
    subtitle = sprintf("Posición ordinal por eje; filas ordenadas por escaños (%s)", ENC_PRINCIPAL),
    caption = paste(
      FUENTE,
      "s/d = sin dato 2025–oct 2026 (no se imputa). (C) = confianza C, también con transparencia.",
      "* UTJ dividido en A: Agudat Yisrael +1, Degel HaTorah 0.",
      "** Lista Conjunta no comparable en B (antimilitarismo, no religión).",
      sep = "\n")
  ) +
  guides(alpha = guide_legend(override.aes = list(fill = "#B2182B"))) +
  theme_minimal(base_size = 13) +
  theme(panel.grid = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 9, colour = "grey25"),
        plot.caption.position = "plot",
        axis.text.y = element_text(size = 11),
        plot.background = element_rect(fill = "white", colour = NA))
creados <- c(creados, save_png(p3, "fig3_matriz_posiciones.png", width = 7, height = 8))

# ---- Fig. 4: red de vetos ----------------------------------------------------
res <- classify_vetos(resolve_vetos(raw$vetos, raw$lideres))
veto_extra <- raw$vetos |> select(veto_id, condicion_de_levantamiento, nota)

edges_out <- res |> left_join(veto_extra, by = "veto_id")
readr::write_csv(edges_out, file.path(OUT_DIR, "veto_edges_resolved.csv"), na = "")
creados <- c(creados, file.path(OUT_DIR, "veto_edges_resolved.csv"))

no_grafo <- edges_out |> filter(!dibujado) |>
  distinct(veto_id, emisor, objetivo_id, objetivo = objetivo, apunta_a, tipo_veto,
           variable, condicion_de_levantamiento, confianza, motivo_no_grafo)
readr::write_csv(no_grafo, file.path(OUT_DIR, "vetos_no_grafo.csv"), na = "")
creados <- c(creados, file.path(OUT_DIR, "vetos_no_grafo.csv"))

lid <- raw$lideres |>
  left_join(select(pt, partido_id, partido_corto, bloque, escanos_maariv), by = "partido_id") |>
  mutate(apellido = word(nombre, 2, -1),
         etiqueta = sprintf("%s\n(%s)", apellido, partido_corto),
         bajo_umbral = escanos_maariv == 0)

e <- res |> filter(dibujado) |>
  transmute(from, to, veto_id, estilo, confianza)

g <- graph_from_data_frame(e, vertices = select(lid, leader_id, everything()), directed = TRUE)

ESTILOS <- tibble::tribble(
  ~estilo,         ~etiq,                         ~color,    ~lt,
  "exclusion",     "Exclusión",                   "#8B0000", "solid",
  "condicionado",  "Condicionado",                "#D55E00", "dashed",
  "apoyo",         "No sostiene la fórmula",      "#0072B2", "dotted",
  "respaldo",      "Respaldo (no es veto)",       "#1B7837", "dotdash"
) |> filter(estilo %in% e$estilo)

set.seed(20261027)
lay <- create_layout(g, layout = "stress")

p4 <- ggraph(lay) +
  geom_edge_fan(
    aes(edge_colour = estilo, edge_linetype = estilo, edge_alpha = confianza),
    arrow = arrow(length = unit(3, "mm"), type = "closed"),
    start_cap = circle(5, "mm"), end_cap = circle(7, "mm"),
    edge_width = 0.7, strength = 0.6
  ) +
  geom_node_point(data = function(d) filter(d, !bajo_umbral),
                  aes(size = escanos_maariv, fill = bloque),
                  shape = 21, colour = "grey15", stroke = 0.4) +
  geom_node_point(data = function(d) filter(d, bajo_umbral),
                  aes(colour = bloque), shape = 21, fill = "white", size = 2.5, stroke = 1.1,
                  show.legend = FALSE) +
  geom_node_text(aes(label = if_else(bajo_umbral, paste0(etiqueta, "\nbajo umbral"), etiqueta)),
                 repel = TRUE, size = 3.1, lineheight = 0.85, seed = 42,
                 box.padding = 0.6, point.padding = 0.6) +
  scale_edge_colour_manual(values = setNames(ESTILOS$color, ESTILOS$estilo),
                           labels = setNames(ESTILOS$etiq, ESTILOS$estilo), name = "Tipo") +
  scale_edge_linetype_manual(values = setNames(ESTILOS$lt, ESTILOS$estilo),
                             labels = setNames(ESTILOS$etiq, ESTILOS$estilo), name = "Tipo") +
  scale_edge_alpha_manual(values = c(B = 0.9, C = 0.4), name = "Confianza",
                          labels = c(B = "B", C = "C (fuente única)")) +
  scale_size_area(max_size = 14, name = sprintf("Escaños del partido\n(%s)", ENC_PRINCIPAL),
                  breaks = c(5, 10, 20)) +
  scale_fill_manual(values = PAL_BLOQUE, name = "Bloque", drop = FALSE) +
  scale_colour_manual(values = PAL_BLOQUE, guide = "none") +
  guides(fill = guide_legend(override.aes = list(size = 5), order = 1),
         size = guide_legend(order = 2, override.aes = list(fill = "grey70")),
         edge_colour = guide_legend(order = 3, override.aes = list(edge_width = 1.1)),
         edge_linetype = guide_legend(order = 3),
         edge_alpha = guide_legend(order = 4)) +
  labs(
    title = "Red de vetos entre líderes, Israel 2026",
    subtitle = "Flecha: del líder que emite al objetivo",
    caption = paste(
      FUENTE,
      "Supuesto: un veto o respaldo dirigido a un partido se asigna a su líder principal (Likud→Netanyahu, B'Yachad→Bennett,",
      "UTJ→Asher, Reservistas→Hendel); un objetivo compuesto (p. ej. Shas/UTJ) genera una flecha por partido.",
      sprintf("No se dibujan %d filas: %d cuyo objetivo es una condición de política, un grupo o una forma de gobierno, y la demanda de cartera (V21);",
              nrow(no_grafo), sum(no_grafo$tipo_veto != "demanda_cartera")),
      "se listan en output/vetos_no_grafo.csv. Flechas paralelas = declaraciones distintas sobre el mismo par.",
      sep = "\n")
  ) +
  theme_graph(base_family = "", base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 16),
        plot.caption = element_text(hjust = 0, size = 9, colour = "grey25"),
        plot.caption.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA))
creados <- c(creados, save_png(p4, "fig4_red_vetos.png"))

# ---- Conteos de vetos (se imprimen, no se grafican) --------------------------
v_rows <- raw$vetos |> mutate(clase = case_when(
  tipo_veto == "demanda_cartera" ~ "demanda_cartera",
  tipo_veto == "respaldo" ~ "respaldo", TRUE ~ "veto"))
solo_v <- filter(v_rows, clase == "veto")

lid_nombre <- setNames(raw$lideres$nombre, raw$lideres$leader_id)
conteos <- bind_rows(
  count(solo_v, categoria = apunta_a) |> mutate(dimension = "apunta_a"),
  count(solo_v, categoria = tipo_veto) |> mutate(dimension = "tipo_veto"),
  solo_v |> filter(str_detect(objetivo_id, "^L\\d+$")) |>
    count(categoria = unname(lid_nombre[objetivo_id])) |>
    mutate(dimension = "persona_objetivo_directo (objetivo_id = líder)"),
  solo_v |> filter(apunta_a == "persona") |>
    count(categoria = objetivo) |>
    mutate(dimension = "objetivo de vetos con apunta_a = persona"),
  count(v_rows, categoria = clase) |> mutate(dimension = "clase (todas las filas)")
) |>
  group_by(dimension) |> arrange(desc(n), categoria, .by_group = TRUE) |> ungroup() |>
  select(dimension, categoria, n)
readr::write_csv(conteos, file.path(OUT_DIR, "veto_conteos.csv"))
creados <- c(creados, file.path(OUT_DIR, "veto_conteos.csv"))

cat("\n================ CONTEOS DE VETOS (sin V21 ni respaldos) ================\n")
cat(sprintf("Filas: %d total; %d vetos; %d respaldos; %d demanda de cartera\n",
            nrow(v_rows), nrow(solo_v), sum(v_rows$clase == "respaldo"),
            sum(v_rows$clase == "demanda_cartera")))
for (dm in unique(conteos$dimension)) {
  cat("\n-- ", dm, "\n", sep = "")
  x <- filter(conteos, dimension == dm)
  cat(sprintf("   %-45s %2d\n", x$categoria, x$n), sep = "")
}

cat("\n================ ARCHIVOS CREADOS ================\n")
cat(paste0(" - ", rel(c(file.path(OUT_DIR, "party_summary.csv"), creados))), sep = "\n")

cat("\n================ ENTORNO ================\n")
cat(R.version.string, "\n")
for (x in pk) cat(sprintf("   %-10s %s\n", x, as.character(utils::packageVersion(x))))
