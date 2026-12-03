# Anteprima sicura API portale: non invia richieste e non lascia scritture nel DB.
# Docker: docker compose run --rm etl Rscript 01_Code/14_Portal_Preview.R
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
  path <- "02_Output/sensor_count_increment.rds"
  if(!file.exists(path)) stop("Dati ETL mancanti: ",path)
  d <- readRDS(path)
  vars <- c("PG_HOST","PG_PORT","PG_DB_STATS","PG_USER","PG_PASSWORD")
  if(any(!nzchar(Sys.getenv(vars)))) stop("Variabili DB PostgreSQL incomplete.")
  con <- DBI::dbConnect(RPostgres::Postgres(),
      host=Sys.getenv("PG_HOST"),port=as.integer(Sys.getenv("PG_PORT")),
      dbname=Sys.getenv("PG_DB_STATS"),user=Sys.getenv("PG_USER"),
      password=Sys.getenv("PG_PASSWORD"))
  on.exit(DBI::dbDisconnect(con),add=TRUE)
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con),add=TRUE,after=FALSE)
  aggiorna_affidabilita_portale(con,d)
  coupon_test <- trimws(Sys.getenv("PORTAL_PREVIEW_COUPON",""))
  payload <- prepara_prodotti_portale(con,
    coupon=if(nzchar(coupon_test)) coupon_test else NULL)
  summary <- data.frame(
    coupon=vapply(payload,function(x)x$coupon,character(1)),
    stato=vapply(payload,function(x)x$stato,logical(1)),
    segnalazioni=vapply(payload,function(x)length(x$segnalazioni),integer(1)))
  cat("\nAnteprima portale: nessuna API chiamata; DB ripristinato dopo la prova.\n")
  cat("Coupon=",nrow(summary),"; stato TRUE=",sum(summary$stato),"\n",sep="")
  if(nrow(summary)) print(utils::head(summary,30L),row.names=FALSE)
  if(length(payload)) {
    cat("\nEsempio JSON, senza credenziale:\n")
    print(jsonlite::prettify(as.character(jsonlite::toJSON(
       list(prodotti=payload[1]),auto_unbox=TRUE,null="null"))))
  }
}
main()
