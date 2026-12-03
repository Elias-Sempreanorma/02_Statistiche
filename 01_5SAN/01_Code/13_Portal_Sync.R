# Ultimo step ETL: qualita' e sincronizzazione M2M (opt-in).
# Errori di rete non annullano il consolidamento degli alert gia' completato.
source(here::here("01_Code","11_Portal_Transport.R"), local=TRUE)
source(here::here("01_Code","12_Portal_Quality.R"), local=TRUE)
if (!portale_attivo()) {
  message("Portale: integrazione pronta ma disabilitata. Impostare PORTAL_SYNC_ENABLED=true per attivarla.")
} else {
  tryCatch({
    con_portale <- connetti_postgres(Sys.getenv("PG_DB_STATS"))
    tryCatch({
      aggiorna_affidabilita_portale(con_portale,sensor_count_increment)
      sincronizza_portale(con_portale)
    },finally=DBI::dbDisconnect(con_portale))
  }, error=function(e) {
    warning("Sincronizzazione portale fallita; l'ETL mantiene gli alert. ",
            conditionMessage(e),call.=FALSE)
  })
}
