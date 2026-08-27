#!/usr/bin/env Rscript
# =============================================================================
#  merge_location.R  --  Reconstruccion del origen de Base6.xlsx
#
#  Base6.xlsx es una muestra anonimizada de `weatherAUS` (paquete rattle):
#  se le quitaron Date y Location. Este script las recupera usando las seis
#  variables numericas que sobrevivieron como huella digital de cada fila.
#
#  Fuente identificada: rattle.data 1.0.2 (145.460 obs, 2007-11-01/2017-06-25)
#  Tasa de match verificada: 100.00% (7001/7001), 0 claves ambiguas.
#
#  Uso:
#    Rscript merge_location.R              # merge + validacion
#    Rscript merge_location.R --full       # ademas trae todas las vars fuente
#    Rscript merge_location.R --offline    # falla si no hay cache, no descarga
# =============================================================================

suppressMessages({
  library(data.table)
  library(readxl)
  library(writexl)
})

args      <- commandArgs(trailingOnly = TRUE)
FULL      <- "--full"    %in% args
OFFLINE   <- "--offline" %in% args

BASE      <- "Base6.xlsx"
DIR_CACHE <- "datos_fuente"
DIR_OUT   <- "salida"

# Las seis variables que Base6 comparte con weatherAUS, en orden.
# koppen y estacion quedan FUERA a proposito: son derivadas (koppen = f(Location),
# estacion = f(Date)) y por eso sirven como validacion independiente del match.
VARS <- c("Rainfall", "Sunshine", "Humidity9am", "Humidity3pm", "Temp9am", "Temp3pm")
MAPA_COLS <- c(lluvia = "Rainfall", sol = "Sunshine", hum9am = "Humidity9am",
               hum3pm = "Humidity3pm", temp9am = "Temp9am", temp3pm = "Temp3pm")

# -----------------------------------------------------------------------------
# Utilidades
# -----------------------------------------------------------------------------

log_msg <- function(...) cat(sprintf(...), "\n", sep = "")

# Separador de miles a la chilena, sin que R se queje de que "." es tambien
# el separador decimal.
nfmt <- function(x) {
  s <- format(round(as.numeric(x)), scientific = FALSE, trim = TRUE)
  gsub("(?<=\\d)(?=(\\d{3})+$)", ".", s, perl = TRUE)
}

titulo <- function(txt) {
  cat("\n", strrep("=", 72), "\n", txt, "\n", strrep("=", 72), "\n", sep = "")
}

# La clave: los seis valores formateados a un decimal fijo. Formato fijo y no
# round() para que 8 y 8.0 colapsen al mismo string y no dependamos de la
# representacion binaria del double.
hacer_clave <- function(D, cols = VARS) {
  do.call(paste, c(lapply(D[, ..cols], function(x) sprintf("%.1f", x)), sep = "|"))
}

# Estaciones del hemisferio sur: dic-feb verano, mar-may otonio, etc.
estacion_sur <- function(fechas) {
  c("Verano", "Verano", "Otono", "Otono", "Otono", "Invierno",
    "Invierno", "Invierno", "Primavera", "Primavera", "Primavera", "Verano")[
      as.integer(format(as.Date(fechas), "%m"))]
}

# Base6 escribe "Otoño"; comparamos sin tildes para no depender del encoding.
sin_tildes <- function(x) {
  chartr("áéíóúñÁÉÍÓÚÑ",
         "aeiounAEIOUN", x)
}

# -----------------------------------------------------------------------------
# 1. Obtencion de la fuente
#    Se prueban candidatos en orden y se elige el de mayor tasa de match.
#    Cada candidato se cachea en datos_fuente/ para poder correr sin red.
# -----------------------------------------------------------------------------

CANDIDATOS <- list(
  list(id    = "rattle.data_1.0.2",
       desc  = "rattle.data 1.0.2 (CRAN Archive) -- fuente confirmada",
       url   = "https://cran.r-project.org/src/contrib/Archive/rattle.data/rattle.data_1.0.2.tar.gz",
       tar   = "rattle.data_1.0.2.tar.gz",
       dentro = "rattle.data/data/weatherAUS.RData"),
  list(id    = "rattle_5.2.0",
       desc  = "rattle 5.2.0 (CRAN Archive) -- respaldo, datos hasta 2018",
       url   = "https://cran.r-project.org/src/contrib/Archive/rattle/rattle_5.2.0.tar.gz",
       tar   = "rattle_5.2.0.tar.gz",
       dentro = "rattle/data/weatherAUS.RData"),
  list(id    = "togaware_actual",
       desc  = "weatherAUS.csv actual de togaware.com -- respaldo, datos revisados",
       url   = "https://rattle.togaware.com/weatherAUS.csv",
       csv   = "weatherAUS.csv")
)

descargar <- function(url, destino) {
  if (OFFLINE) return(FALSE)
  log_msg("  descargando %s ...", basename(url))
  ok <- tryCatch({
    utils::download.file(url, destino, quiet = TRUE, mode = "wb")
    file.exists(destino) && file.size(destino) > 1024
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) log_msg("  ! fallo la descarga de %s", basename(url))
  ok
}

# Devuelve un data.table con Date/Location/VARS, o NULL si no se pudo obtener.
cargar_candidato <- function(cand) {
  dir.create(DIR_CACHE, showWarnings = FALSE)
  # El cache guarda solo las columnas que se pidieron, asi que --full necesita
  # su propio archivo o reutilizaria una copia recortada.
  rds <- file.path(DIR_CACHE, paste0(cand$id, if (FULL) "_full", ".rds"))
  if (file.exists(rds)) {
    log_msg("  cache: %s", basename(rds))
    return(readRDS(rds))
  }

  w <- NULL
  if (!is.null(cand$csv)) {
    # El CSV puede estar suelto en el proyecto (ya descargado) o en el cache.
    ruta <- if (file.exists(cand$csv)) cand$csv else file.path(DIR_CACHE, cand$csv)
    if (!file.exists(ruta) && !descargar(cand$url, ruta)) return(NULL)
    w <- tryCatch(fread(ruta, showProgress = FALSE), error = function(e) NULL)
  } else {
    tarball <- file.path(DIR_CACHE, cand$tar)
    if (!file.exists(tarball) && !descargar(cand$url, tarball)) return(NULL)
    tmp <- file.path(tempdir(), cand$id)
    dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
    ok <- tryCatch({ utils::untar(tarball, files = cand$dentro, exdir = tmp); TRUE },
                   error = function(e) FALSE)
    rda <- file.path(tmp, cand$dentro)
    if (!ok || !file.exists(rda)) return(NULL)
    env <- new.env(); load(rda, env)
    w <- tryCatch(as.data.table(get("weatherAUS", env)), error = function(e) NULL)
  }

  if (is.null(w) || !all(c("Date", "Location", VARS) %in% names(w))) return(NULL)
  w <- w[, c("Date", "Location", if (FULL) setdiff(names(w), c("Date", "Location")) else VARS),
         with = FALSE]
  saveRDS(w, rds)
  w
}

# Construye el diccionario clave -> Location. Colapsa por clave y solo se
# compromete con una Location si TODOS los candidatos de esa clave coinciden;
# la colision solo importa si apunta a ciudades distintas.
construir_lookup <- function(w) {
  f <- w[complete.cases(w[, ..VARS])]
  f[, .clave := hacer_clave(f)]
  # VARS fuera: ya vienen en Base6 y son identicas por construccion (son la
  # clave), asi que reinyectarlas solo genera colisiones de nombres en el merge.
  cols_extra <- setdiff(names(f), c("Date", "Location", ".clave", VARS))
  lk <- f[, {
    nloc <- uniqueN(Location)
    c(list(n_cand      = .N,
           n_loc       = nloc,
           Location    = if (nloc == 1) Location[1] else NA_character_,
           # El NA sale de la propia columna para conservar su tipo: as.Date(NA)
           # es double y chocaria con un IDate (entero, lo que devuelve fread).
           Date        = Date[if (.N == 1) 1L else NA_integer_]),
      if (FULL) lapply(.SD, function(x) x[if (.N == 1) 1L else NA_integer_]))
  }, by = .clave, .SDcols = if (FULL) cols_extra else character(0)]
  list(lookup = lk, n_fuente = nrow(w), n_completas = nrow(f))
}

# -----------------------------------------------------------------------------
# 2. Carga de Base6
# -----------------------------------------------------------------------------

titulo("1. CARGA DE Base6.xlsx")

if (!file.exists(BASE)) stop("No encuentro ", BASE, " en ", getwd())
base6 <- as.data.table(read_excel(BASE))
faltan <- setdiff(names(MAPA_COLS), names(base6))
if (length(faltan)) stop("A Base6 le faltan columnas: ", paste(faltan, collapse = ", "))

setnames(base6, names(MAPA_COLS), unname(MAPA_COLS))
base6[, .fila := .I]
base6[, .clave := hacer_clave(base6)]

log_msg("filas: %s | columnas: %d", nfmt(nrow(base6)), ncol(base6) - 2L)
log_msg("claves distintas dentro de Base6: %s (duplicadas: %d)",
        nfmt(uniqueN(base6$.clave)), sum(duplicated(base6$.clave)))

# -----------------------------------------------------------------------------
# 3. Seleccion de fuente por tasa de match
# -----------------------------------------------------------------------------

titulo("2. IDENTIFICACION DE LA FUENTE")

mejor <- NULL
for (cand in CANDIDATOS) {
  log_msg("probando: %s", cand$desc)
  w <- cargar_candidato(cand)
  if (is.null(w)) { log_msg("  -> no disponible\n"); next }
  info <- construir_lookup(w)
  tasa <- mean(base6$.clave %in% info$lookup[n_loc == 1, .clave])
  log_msg("  obs=%s  completas=%s  claves ambiguas=%d  -> MATCH %.2f%%",
          nfmt(info$n_fuente),
          nfmt(info$n_completas),
          info$lookup[n_loc > 1, .N], 100 * tasa)
  if (is.null(mejor) || tasa > mejor$tasa) mejor <- c(info, list(cand = cand, tasa = tasa))
  if (tasa >= 0.9999) { log_msg("  -> match perfecto, no sigo probando"); break }
  cat("\n")
}
if (is.null(mejor)) stop("No se pudo obtener ninguna fuente. Revisa la conexion o usa el cache.")

log_msg("\nFUENTE ELEGIDA: %s (match %.2f%%)", mejor$cand$desc, 100 * mejor$tasa)

# -----------------------------------------------------------------------------
# 4. Coordenadas (locationsAUS)
# -----------------------------------------------------------------------------

cargar_coords <- function() {
  rds <- file.path(DIR_CACHE, "locationsAUS.rds")
  if (file.exists(rds)) return(readRDS(rds))
  tarball <- file.path(DIR_CACHE, "rattle.data_1.0.2.tar.gz")
  if (!file.exists(tarball) &&
      !descargar(CANDIDATOS[[1]]$url, tarball)) return(NULL)
  tmp <- file.path(tempdir(), "loc"); dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  dentro <- "rattle.data/data/locationsAUS.RData"
  ok <- tryCatch({ utils::untar(tarball, files = dentro, exdir = tmp); TRUE },
                 error = function(e) FALSE)
  if (!ok || !file.exists(file.path(tmp, dentro))) return(NULL)
  env <- new.env(); load(file.path(tmp, dentro), env)
  L <- as.data.table(get("locationsAUS", env))
  L <- L[, .(Location = name, latitud = latitude, longitud = longitude, estacion_id = stnNum)]
  saveRDS(L, rds)
  L
}

coords <- cargar_coords()

# -----------------------------------------------------------------------------
# 5. Merge
#    left_join sobre Base6: conserva exactamente sus 7001 filas y no deja
#    entrar nada de la fuente. "Los que sobren se eliminan" ya esta resuelto
#    por construccion: nunca entran.
# -----------------------------------------------------------------------------

titulo("3. MERGE")

res <- merge(base6, mejor$lookup, by = ".clave", all.x = TRUE, sort = FALSE)
setorder(res, .fila)
stopifnot(nrow(res) == nrow(base6))

if (!is.null(coords)) res <- merge(res, coords, by = "Location", all.x = TRUE, sort = FALSE)
setorder(res, .fila)

res[, estacion_fuente := estacion_sur(Date)]
n_ok <- res[!is.na(Location), .N]
log_msg("filas de entrada:  %s", nfmt(nrow(base6)))
log_msg("filas de salida:   %s  (intactas)", nfmt(nrow(res)))
log_msg("con Location:      %s (%.2f%%)", nfmt(n_ok), 100 * n_ok / nrow(res))
log_msg("sin Location:      %s", nfmt(nrow(res) - n_ok))

# -----------------------------------------------------------------------------
# 6. Validacion
#    Tres pruebas que no usan nada que haya entrado en la clave.
# -----------------------------------------------------------------------------

titulo("4. VALIDACION")

mt <- res[!is.na(Location)]
pruebas <- list()

# (1) Cobertura.
tasa <- n_ok / nrow(res)
pruebas$cobertura <- list(
  val = tasa,
  ok  = tasa >= 0.95,
  txt = sprintf("Tasa de match: %.2f%%", 100 * tasa))

# (2) koppen ~ Location. Cada ciudad tiene una sola clase de Koppen.
#     Si una aparece con dos, el match esta mal.
choques <- if ("koppen" %in% names(mt)) {
  mt[, .(k = uniqueN(koppen)), by = Location][k > 1]
} else data.table()
pruebas$koppen <- list(
  val = nrow(choques),
  ok  = nrow(choques) == 0,
  txt = sprintf("Locations con mas de un koppen: %d (debe ser 0)", nrow(choques)))

# (3) estacion ~ Date. La prueba fuerte: ~1.00 es coincidencia real,
#     ~0.25 seria acierto por azar entre cuatro estaciones.
conc <- if ("estacion" %in% names(mt) && mt[, sum(!is.na(Date))] > 0) {
  mt[!is.na(Date), mean(sin_tildes(estacion) == estacion_fuente)]
} else NA_real_
pruebas$estacion <- list(
  val = conc,
  ok  = !is.na(conc) && conc >= 0.99,
  txt = sprintf("Concordancia estacional: %.4f (azar ~0.25)", conc))

# (4) Extra: lluvia_hoy ~ RainToday. RainToday nunca entro en la clave,
#     asi que es otra confirmacion independiente.
if (FULL && "RainToday" %in% names(mt) && "lluvia_hoy" %in% names(mt)) {
  sub <- mt[!is.na(RainToday)]
  cr <- sub[, mean((RainToday == "Yes") == (lluvia_hoy == 1))]
  pruebas$raintoday <- list(
    val = cr, ok = cr >= 0.99,
    txt = sprintf("Concordancia lluvia_hoy vs RainToday: %.4f", cr))
}

for (p in pruebas) cat(sprintf("  [%s] %s\n", if (isTRUE(p$ok)) "OK" else "!!", p$txt))

todo_ok <- all(vapply(pruebas, function(p) isTRUE(p$ok), logical(1)))
cat(sprintf("\n  => %s\n", if (todo_ok)
  "El merge es solido. Las asignaciones de Location son confiables."
  else "REVISAR: alguna prueba fallo, no uses el resultado a ciegas."))

if ("koppen" %in% names(mt)) {
  cat("\nMapa koppen -> Locations recuperadas:\n")
  print(mt[, .(n_loc = uniqueN(Location), n_filas = .N,
               locations = paste(sort(unique(Location)), collapse = ", ")),
           by = koppen][order(koppen)])
}

cat(sprintf("\nRango de fechas recuperado: %s a %s\n",
            min(mt$Date, na.rm = TRUE), max(mt$Date, na.rm = TRUE)))

# -----------------------------------------------------------------------------
# 7. Salida
# -----------------------------------------------------------------------------

titulo("5. ESCRITURA DE RESULTADOS")

dir.create(DIR_OUT, showWarnings = FALSE)

# Volvemos a los nombres originales de Base6 y anteponemos lo recuperado.
setnames(res, unname(MAPA_COLS), names(MAPA_COLS))
setnames(res, c("Location", "Date"), c("location", "fecha"))

col_rec <- intersect(c("location", "fecha", "latitud", "longitud", "estacion_id"), names(res))
col_ori <- names(MAPA_COLS)
col_ctx <- intersect(c("lluvia_hoy", "koppen", "estacion"), names(res))
col_dia <- c("n_cand", "n_loc")
col_ext <- if (FULL) setdiff(names(res),
                             c(col_rec, col_ori, col_ctx, col_dia, ".clave", ".fila",
                               "estacion_fuente")) else character(0)

final <- res[, c(col_rec, col_ori, col_ctx, col_ext, col_dia), with = FALSE]

f_xlsx <- file.path(DIR_OUT, "Base6_con_location.xlsx")
f_csv  <- file.path(DIR_OUT, "Base6_con_location.csv")
write_xlsx(list(datos = as.data.frame(final)), f_xlsx)
fwrite(final, f_csv)
log_msg("  %s  (%d filas x %d cols)", f_xlsx, nrow(final), ncol(final))
log_msg("  %s", f_csv)

if (!is.null(coords)) {
  f_loc <- file.path(DIR_OUT, "locations_koppen.csv")
  tabla_loc <- unique(final[!is.na(location),
                            c("location", "latitud", "longitud",
                              intersect("koppen", names(final))), with = FALSE])
  fwrite(tabla_loc[order(location)], f_loc)
  log_msg("  %s  (%d estaciones)", f_loc, nrow(tabla_loc))
}

sin <- final[is.na(location)]
if (nrow(sin)) {
  f_sin <- file.path(DIR_OUT, "sin_match.csv")
  fwrite(sin, f_sin)
  log_msg("  %s  (%d filas sin Location)", f_sin, nrow(sin))
}

f_inf <- file.path(DIR_OUT, "informe_validacion.txt")
writeLines(c(
  "INFORME DE VALIDACION - merge_location.R",
  paste("Generado:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  paste("Fuente:", mejor$cand$desc),
  paste("Observaciones en la fuente:", nfmt(mejor$n_fuente)),
  paste("Observaciones completas en las 6 variables:", nfmt(mejor$n_completas)),
  paste("Claves ambiguas en la fuente:", mejor$lookup[n_loc > 1, .N]),
  "",
  paste("Filas de Base6:", nrow(base6)),
  paste("Filas con Location recuperada:", n_ok),
  paste("Locations distintas:", uniqueN(mt$Location)),
  paste("Rango de fechas:", min(mt$Date, na.rm = TRUE), "a", max(mt$Date, na.rm = TRUE)),
  "",
  "Pruebas:",
  vapply(pruebas, function(p) paste0("  [", if (isTRUE(p$ok)) "OK" else "!!", "] ", p$txt), ""),
  "",
  if (todo_ok) "Conclusion: merge solido." else "Conclusion: REVISAR, alguna prueba fallo."
), f_inf)
log_msg("  %s", f_inf)

cat("\nListo.\n")
