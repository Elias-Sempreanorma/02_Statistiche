# Test reale controllato: invia un SOLO coupon al portale.
# Non abilita la sincronizzazione ETL e non registra modifiche nel DB.
# Richiede PORTAL_TEST_COUPON e PORTAL_TEST_CONFIRM=YES.
suppressPackageStartupMessages({
  library(DBI)
  library(RPostgres)
  library(dplyr)
  library(lubridate)
  library(jsonlite)
})

source("01_Code/11_Portal_Transport.R")
source("01_Code/12_Portal_Quality.R")

main <- function() {
  coupon <- trimws(Sys.getenv("PORTAL_TEST_COUPON", ""))
  if (!nzchar(coupon) || !grepl("^[A-Za-z0-9_-]+$", coupon))
    stop("Definire PORTAL_TEST_COUPON con il codice di una macchina reale.")
  if (!identical(Sys.getenv("PORTAL_TEST_CONFIRM"), "YES"))
    stop("Invio non autorizzato: richiede PORTAL_TEST_CONFIRM=YES.")
  if (portale_attivo())
    stop("Lasciare PORTAL_SYNC_ENABLED=false: questo test deve essere isolato dall'ETL.")
  if (!nzchar(Sys.getenv("PORTAL_API_PSECRET")))
    stop("Chiave API assente nell'ambiente del container.")
  vars <- c("PG_HOST", "PG_PORT", "PG_DB_STATS", "PG_USER", "PG_PASSWORD")
  if (any(!nzchar(Sys.getenv(vars))))
    stop("Configurazione PostgreSQL incompleta.")
  path <- "02_Output/sensor_count_increment.rds"
  if (!file.exists(path)) stop("Dati ETL mancanti: ", path)

  con <- DBI::dbConnect(RPostgres::Postgres(),
    host = Sys.getenv("PG_HOST"),
    port = as.integer(Sys.getenv("PG_PORT")),
    dbname = Sys.getenv("PG_DB_STATS"),
    user = Sys.getenv("PG_USER"),
    password = Sys.getenv("PG_PASSWORD"))
  transazione <- FALSE
  on.exit({
    if (DBI::dbIsValid(con)) {
      if (transazione) try(DBI::dbRollback(con), silent = TRUE)
      DBI::dbDisconnect(con)
    }
  }, add = TRUE)

  # Le soglie vengono calcolate in transazione e poi annullate:
  # niente migrazioni o aggiornamenti permanenti nel DB di produzione.
  DBI::dbBegin(con)
  transazione <- TRUE
  esiste <- DBI::dbGetQuery(con,
    "SELECT 1 FROM public.progetti_componenti_b10d_san WHERE coupon = $1 LIMIT 1",
    params = list(coupon))
  if (!nrow(esiste)) stop("Coupon assente dall'anagrafica macchine: ", coupon)
  aggiorna_affidabilita_portale(con, readRDS(path))
  prodotti <- prepara_prodotti_portale(con, coupon)
  if (length(prodotti) != 1L || !identical(prodotti[[1]]$coupon, coupon))
    stop("Il test deve contenere esattamente il coupon richiesto.")
  DBI::dbRollback(con)
  transazione <- FALSE

  cat("TEST REALE: ", coupon,
    " | stato=", prodotti[[1]]$stato,
    " | ID storici=", length(prodotti[[1]]$segnalazioni), "\n", sep = "")
  # Attiva l'invio SOLO in questo processo, senza modificare il file .env.
  Sys.setenv(PORTAL_SYNC_ENABLED = "true")
  on.exit(Sys.setenv(PORTAL_SYNC_ENABLED = "false"), add = TRUE)
  invia_prodotti_portale(prodotti)
  cat("Test terminato: verificare che il coupon risulti in 'updated'.\n")
}

main()
