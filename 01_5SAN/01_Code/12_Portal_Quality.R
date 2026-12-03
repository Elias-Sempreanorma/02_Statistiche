# Idoneita' degli alert per l'icona del portale (NON modifica anomaly detection).
# Tutte le osservazioni usate devono precedere l'inizio dell'evento.
# Valore NULL in qualita' => non idoneo. Si mantiene lo storico degli ID.
aggiorna_affidabilita_portale <- function(con, incrementi) {
  DBI::dbExecute(con, "ALTER TABLE public.alerts ADD COLUMN IF NOT EXISTS portal_trusted BOOLEAN NOT NULL DEFAULT FALSE")
  DBI::dbExecute(con, "ALTER TABLE public.alerts ADD COLUMN IF NOT EXISTS portal_quality JSONB")
  alerts <- DBI::dbGetQuery(con, "
    SELECT alert_id, coupon, sensor_id, alert_type, period_start, period_end,
           signal_data::text AS signal_json
    FROM public.alerts
    WHERE alert_type <> 'gateway_disconnection'
    ORDER BY period_start, alert_id")
  if (!nrow(alerts)) return(invisible(0L))
  cols <- c("coupon","sensor_id","timestamp","count","daily_uptime",
            "gateway_disconnect_affected")
  missing <- setdiff(cols,names(incrementi))
  if (length(missing)) stop("Dati qualita' mancanti: ",paste(missing,collapse=", "))
  dati <- incrementi |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(coupon),!is.na(sensor_id),!is.na(timestamp),
       is.finite(count),is.finite(daily_uptime),daily_uptime>0,
       !is.na(gateway_disconnect_affected),!gateway_disconnect_affected) |>
    dplyr::transmute(coupon=as.character(coupon),
      sensor_id=as.character(sensor_id),
      day=as.Date(timestamp,tz="Europe/Rome"),
      hour=lubridate::floor_date(lubridate::with_tz(timestamp,"Europe/Rome"),"hour")) |>
    dplyr::distinct()
  dati_per_coupon <- split(dati,dati$coupon)
  parse_ids <- function(s) {
    if(is.na(s) || !nzchar(trimws(s))) return(character())
    unique(trimws(strsplit(s,";",fixed=TRUE)[[1]]))
  }
  valuta <- function(i) {
    a <- alerts[i,,drop=FALSE]
    tipo <- a$alert_type[[1]]
    if(tipo %in% c("utilization_weekly","utilization_monthly")) {
      sj <- tryCatch(jsonlite::fromJSON(a$signal_json[[1]]),
                     error=function(e) list())
      periods <- suppressWarnings(as.integer(sj$reference_weeks[1]))
      needed <- if(tipo=="utilization_weekly") 20L else 12L
      ok <- length(periods)==1L && !is.na(periods) && periods>=needed
      return(list(ok=ok,details=list(kind=tipo,reference_periods=if(length(periods)) periods else NULL,
                                    required=needed)))
    }
    ids <- parse_ids(a$sensor_id[[1]])
    if(!length(ids)) return(list(ok=FALSE,details=list(reason="no_sensor_id")))
    d <- dati_per_coupon[[a$coupon[[1]]]]
    if(is.null(d) || !nrow(d))
      return(list(ok=FALSE,details=list(reason="no_historical_data")))
    before <- as.POSIXct(a$period_start[[1]],tz="Europe/Rome")
    if(is.na(before)) return(list(ok=FALSE,details=list(reason="invalid_period")))
    if(tipo=="activation_hourly") {
      # 120 ore distinte, distribuite su almeno 20 giornate per OGNI sensore.
      d <- d[d$hour < before & d$sensor_id %in% ids,,drop=FALSE]
      n <- vapply(ids,function(id) {
        t <- d[d$sensor_id==id,,drop=FALSE]
        c(hours=length(unique(t$hour)),days=length(unique(t$day)))
      },numeric(2))
      if(is.null(dim(n))) n <- matrix(n,nrow=2L)
      ok <- all(n[1,]>=120L & n[2,]>=20L)
      list(ok=ok,details=list(kind=tipo,min_hours=min(n[1,]),
                              min_days=min(n[2,]),required_hours=120L,
                              required_days=20L))
    } else if(tipo %in% c("activation_daily","nok_daily","sensor_open")) {
      # 30 giornate valide e 6 settimane calendario distinte, per OGNI sensore.
      d <- d[d$day < as.Date(before,tz="Europe/Rome") & d$sensor_id %in% ids,,drop=FALSE]
      n <- vapply(ids,function(id) {
        t <- d[d$sensor_id==id,,drop=FALSE]
        c(days=length(unique(t$day)),
          weeks=length(unique(lubridate::floor_date(t$day,"week",week_start=1))))
      },numeric(2))
      if(is.null(dim(n))) n <- matrix(n,nrow=2L)
      ok <- all(n[1,]>=30L & n[2,]>=6L)
      list(ok=ok,details=list(kind=tipo,min_days=min(n[1,]),
                             min_weeks=min(n[2,]),required_days=30L,
                             required_weeks=6L))
    } else list(ok=FALSE,details=list(reason="unsupported_alert_type",kind=tipo))
  }
  for(i in seq_len(nrow(alerts))) {
    result <- valuta(i)
    DBI::dbExecute(con,"
      UPDATE public.alerts
      SET portal_trusted=$2,
          portal_quality=$3::jsonb
      WHERE alert_id=$1",params=list(
      alerts$alert_id[[i]],isTRUE(result$ok),
      as.character(jsonlite::toJSON(result$details,auto_unbox=TRUE,null="null"))))
  }
  message("Portale: qualita' valutata su ",nrow(alerts)," segnalazioni.")
  invisible(nrow(alerts))
}
