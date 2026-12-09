# Eseguire dalla cartella 01_5SAN:
# Rscript tests/test_redistribuzione_grafica.R
library(dplyr)
library(lubridate)
# Carica solo la funzione pura: nessun avvio Shiny, DB o ricalcolo anomalie.
exprs <- c(parse("01_Code/dashboard/02_dati.R"), parse("01_Code/dashboard/03_grafica.R"))
for (expr in exprs) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      identical(expr[[2]], as.name("redistribuisci_manovre_grafico"))) eval(expr)
}
make <- function(start, end) tibble(
  coupon = "C", gateway_id = "G", sensor_id = "S", cds_name = "NC1",
  sensor_description = "Test", timestamp = as.POSIXct(c(start, end), tz = "Europe/Rome"),
  increment = c(0, 24), gateway_disconnect_affected = c(FALSE, TRUE))
x <- make("2026-11-01 22:30:00", "2026-11-02 01:30:00")
original <- x
result <- redistribuisci_manovre_grafico(x)
stopifnot(identical(x, original), abs(sum(result$attivazioni_orarie) - 24) < 1e-9,
  identical(result$attivazioni_orarie[order(result$hour)], c(4, 8, 8, 4)),
  all(result$redistribuite), n_distinct(result$day) == 2)

# Un altro sensore, anche su un altro gateway, usa la stessa finestra.
# Le letture ai due lati della finestra mantengono il proprio conteggio.
altro <- x[c(1, 2, 2, 2, 2), ] |>
  mutate(gateway_id = "G2", sensor_id = "S2", cds_name = "NC2",
    timestamp = as.POSIXct(c("2026-11-01 22:30:00", "2026-11-01 23:10:00",
      "2026-11-01 23:20:00", "2026-11-02 01:30:00", "2026-11-02 02:10:00"),
      tz = "Europe/Rome"),
    increment = c(5, 6, 12, 12, 7), gateway_disconnect_affected = FALSE)
altra_macchina <- altro |> mutate(coupon = "D")
r <- redistribuisci_manovre_grafico(bind_rows(x, altro, altra_macchina))
r_altro <- r |> filter(coupon == "C", cds_name == "NC2") |> arrange(hour)
stopifnot(identical(r_altro$attivazioni_orarie, c(10, 10, 10, 5, 7)),
  identical(r_altro$redistribuite, c(TRUE, TRUE, TRUE, TRUE, FALSE)),
  sum(r_altro$attivazioni_orarie) == sum(altro$increment),
  !any(r$redistribuite[r$coupon == "D"]),
  sum(r$attivazioni_orarie[r$coupon == "D"]) == sum(altra_macchina$increment))

# La prima lettura tardiva nello stesso giorno porta l'accumulo,
# mentre la seconda lettura e una ripresa in un giorno successivo restano in sede.
tardivo <- x[c(1, 2, 2), ] |>
  mutate(gateway_id = "G2", sensor_id = "FTC1", cds_name = "FTC1",
    timestamp = as.POSIXct(c("2026-11-01 22:30:00", "2026-11-02 07:10:00",
      "2026-11-02 08:15:00"), tz = "Europe/Rome"),
    increment = c(0, 60, 9), gateway_disconnect_affected = FALSE)
giorno_dopo <- tardivo[1:2, ] |>
  mutate(sensor_id = "FTC2", cds_name = "FTC2",
    timestamp = timestamp + hours(c(0, 24)))
risultato <- redistribuisci_manovre_grafico(bind_rows(x, tardivo, giorno_dopo))
r_tardivo <- risultato |> filter(cds_name == "FTC1") |> arrange(hour)
r_dopo <- risultato |> filter(cds_name == "FTC2") |> arrange(hour)
stopifnot(identical(r_tardivo$attivazioni_orarie, c(10, 20, 20, 10, 9)),
  identical(r_tardivo$redistribuite, c(TRUE, TRUE, TRUE, TRUE, FALSE)),
  tail(r_tardivo$hour, 1) == floor_date(tardivo$timestamp[3], "hour"),
  sum(r_tardivo$attivazioni_orarie) == sum(tardivo$increment),
  identical(r_dopo$attivazioni_orarie, c(0, 60)),
  !any(r_dopo$redistribuite))

# Finestre sovrapposte producono una sola ripartizione per sensore.
seconda <- make("2026-11-01 23:00:00", "2026-11-02 02:30:00") |>
  mutate(sensor_id = "S3", cds_name = "NC3")
r <- redistribuisci_manovre_grafico(bind_rows(x, seconda)) |> arrange(hour)
stopifnot(identical(r$attivazioni_orarie[r$cds_name == "NC1"], c(3, 6, 6, 6, 3)),
  identical(r$attivazioni_orarie[r$cds_name == "NC3"], c(3, 6, 6, 6, 3)))

# A cavallo di due finestre contigue la lettura appartiene alla prima.
contigua <- make("2026-11-02 01:30:00", "2026-11-02 03:30:00") |>
  mutate(sensor_id = "S4", cds_name = "NC4", increment = c(12, 24))
r <- redistribuisci_manovre_grafico(bind_rows(x, contigua)) |> arrange(hour)
stopifnot(identical(r$attivazioni_orarie[r$cds_name == "NC1"], c(4, 8, 8, 4)),
  identical(r$attivazioni_orarie[r$cds_name == "NC4"], c(2, 4, 4, 8, 12, 6)))

# I decrementi restano nella propria ora, anche durante l'interruzione.
decremento <- altro[2, ] |> mutate(increment = -2)
r <- redistribuisci_manovre_grafico(bind_rows(x, altro, decremento))
stopifnot(r$attivazioni_orarie[r$cds_name == "NC2" &
  r$hour == floor_date(decremento$timestamp, "hour")] == 8)

y <- mutate(x, gateway_disconnect_affected = FALSE)
stopifnot(!any(redistribuisci_manovre_grafico(y)$redistribuite))
# Estremo esatto: nessuna lettura artificiale alla fine della redistribuzione.
y <- make("2026-11-01 22:00:00", "2026-11-02 01:00:00")
r <- redistribuisci_manovre_grafico(y)
stopifnot(sum(r$attivazioni_orarie) == 24,
  all(r$redistribuite),
  r$attivazioni_orarie[r$hour == y$timestamp[2]] == 0,
  r$redistribuite[r$hour == y$timestamp[2]])
# Ora legale: conserva il totale e distingue le due ore locali ripetute.
y <- make("2026-10-25 00:30:00", "2026-10-25 04:30:00")
r <- redistribuisci_manovre_grafico(y)
stopifnot(abs(sum(r$attivazioni_orarie) - 24) < 1e-9,
  n_distinct(as.numeric(r$hour)) == 6)
# Nessun dato e nessuna evidenza mantengono lo schema.
r <- redistribuisci_manovre_grafico(x[FALSE, ])
stopifnot(nrow(r) == 0, all(c("hour", "attivazioni_orarie", "redistribuite") %in% names(r)))
# Il filtro riguarda soltanto la lettura dashboard, non il file persistito.
for (expr in exprs) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      identical(expr[[2]], as.name("leggi_alerts_dashboard"))) eval(expr)
}
testo_manovre <- identity
path <- tempfile(fileext = ".rds")
alerts <- tibble(alert_type = c("gateway_disconnection", "sensor_open", "activation_daily"),
  period_start = rep(x$timestamp[1], 3), period_end = rep(x$timestamp[2], 3),
  generated_at = rep(x$timestamp[2], 3), signal_description = "Test", signal_data_text = "Test")
saveRDS(alerts, path)
visible <- leggi_alerts_dashboard(path)
stopifnot(nrow(visible) == 2, !any(visible$alert_type == "gateway_disconnection"),
  identical(readRDS(path), alerts))
unlink(path)
cat("OK: totali, mezzanotte, ora legale, finestre macchina, isolamento coupon, input immutati e filtro dashboard.\n")

# Palette temporale: estremi alternati dell'intera palette.
SAN_BLUE <- "#234A66"; SAN_BLUE_2 <- "#5F748C"; SAN_YELLOW <- "#EBBD55"
for (expr in exprs) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      as.character(expr[[2]]) %in% c("palette_sensori_brand", "palette_sensori_alternata")) eval(expr)
}
p <- palette_sensori_brand(8)
stopifnot(identical(palette_sensori_alternata(8), p[c(1,8,2,7,3,6,4,5)]),
  identical(palette_sensori_alternata(2), p[c(1,8)]))
