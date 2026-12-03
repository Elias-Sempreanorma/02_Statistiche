# Contratto M2M Sempreanorma. Il segreto resta SOLO nelle variabili d'ambiente.
portale_attivo <- function() {
  tolower(Sys.getenv("PORTAL_SYNC_ENABLED", "false")) %in% c("true","1","yes")
}

prepara_prodotti_portale <- function(con, coupon=NULL) {
  if (!DBI::dbExistsTable(con, DBI::Id(schema="public",table="verifiche_near_miss")))
    stop("Tabella verifiche_near_miss assente: sincronizzazione sospesa.")
  has_quality <- DBI::dbGetQuery(con, "
    SELECT EXISTS(
      SELECT 1 FROM information_schema.columns
      WHERE table_schema='public' AND table_name='alerts'
        AND column_name='portal_trusted'
    ) AS presente")$presente[[1]]
  if (!isTRUE(has_quality))
    stop("Prima eseguire l'ETL 5SAN aggiornato: portal_trusted assente.")
  ris <- DBI::dbGetQuery(con, "
    SELECT a.coupon, a.alert_id,
           (a.portal_trusted
            AND a.period_end >= NOW() - INTERVAL '2 months'
            AND a.period_end <= NOW()
            AND NOT EXISTS (
              SELECT 1 FROM public.verifiche_near_miss v
              WHERE v.id_segnalazione = a.alert_id
            )) AS attivo
    FROM public.alerts a
    WHERE a.coupon IS NOT NULL AND BTRIM(a.coupon) <> ''
      AND a.alert_type <> 'gateway_disconnection'
    ORDER BY a.coupon, a.period_start, a.alert_id
  ")
  all_coupons <- if(is.null(coupon)) {
    anagrafe <- DBI::dbGetQuery(con, "
      SELECT DISTINCT coupon FROM public.progetti_componenti_b10d_san
      WHERE coupon IS NOT NULL AND BTRIM(coupon) <> ''")$coupon
    unique(c(as.character(anagrafe),as.character(ris$coupon)))
  } else unique(as.character(coupon))
  all_coupons <- sort(all_coupons[!is.na(all_coupons) & nzchar(trimws(all_coupons))])
  lapply(all_coupons,function(c) {
    idx <- which(ris$coupon == c)
    ids <- unique(as.character(ris$alert_id[idx]))
    ids <- ids[!is.na(ids) & nzchar(ids)]
    list(coupon=c,stato=any(ris$attivo[idx] %in% TRUE),
         segnalazioni=as.list(ids))
  })
}

invia_prodotti_portale <- function(prodotti) {
  if(!length(prodotti)) return(invisible(list()))
  if(!portale_attivo()) {
    message("Portale: sincronizzazione disabilitata (PORTAL_SYNC_ENABLED=false).")
    return(invisible(list()))
  }
  secret <- Sys.getenv("PORTAL_API_PSECRET")
  if(!nzchar(secret)) stop("PORTAL_API_PSECRET non configurato: nessuna richiesta inviata.")
  endpoint <- Sys.getenv("PORTAL_API_URL",
    "https://www.sempreanorma.it/san/api/update_prodotti_sensorstatus")
  if(!identical(endpoint,
      "https://www.sempreanorma.it/san/api/update_prodotti_sensorstatus"))
    stop("PORTAL_API_URL differente dall'endpoint concordato: verificare la configurazione.")
  if(!requireNamespace("curl",quietly=TRUE))
    stop("Package curl mancante: aggiungerlo all'immagine Docker.")
  chunk <- suppressWarnings(as.integer(Sys.getenv("PORTAL_SYNC_CHUNK","100")))
  if(is.na(chunk) || chunk<1L || chunk>300L) chunk <- 100L
  results <- list()
  for(start in seq.int(1L,length(prodotti),by=chunk)) {
    batch <- prodotti[seq.int(start,min(start+chunk-1L,length(prodotti)))]
    body <- as.character(jsonlite::toJSON(
      list(psecret=secret,prodotti=batch),
      auto_unbox=TRUE, null="null"))
    h <- curl::new_handle()
    curl::handle_setopt(h,post=TRUE,postfields=body,connecttimeout=6L,
                        timeout=25L,followlocation=FALSE)
    curl::handle_setheaders(h,
       "Content-Type"="application/json; charset=utf-8",
       "Accept"="application/json")
    response <- curl::curl_fetch_memory(endpoint,handle=h)
    if(response$status_code < 200L || response$status_code>=300L)
      stop("API portale HTTP ",response$status_code,
           " (corpo della risposta non stampato).")
    json <- tryCatch(jsonlite::fromJSON(rawToChar(response$content),
                 simplifyVector=TRUE),error=function(e) NULL)
    if(is.null(json) || !is.list(json) || length(json$status)!=1L ||
       !(json$status %in% c("ok","partial-ok")))
      stop("Risposta dell'API non riconosciuta.")
    notfound <- as.character(json$notfound)
    updated <- as.character(json$updated)
    inviati <- vapply(batch,function(p) as.character(p$coupon),character(1))
    # Il portale restituisce i coupon senza trattini: confronta i codici
    # normalizzati senza alterare i coupon originali nel payload.
    normalizza_coupon <- function(x) gsub("-", "", as.character(x), fixed=TRUE)
    inviati_norm <- normalizza_coupon(inviati)
    risposti_norm <- normalizza_coupon(c(updated,notfound))
    if (anyDuplicated(inviati_norm))
      stop("Coupon ambigui dopo normalizzazione: invio non verificabile.")
    if (length(intersect(normalizza_coupon(updated),
                         normalizza_coupon(notfound))))
      stop("Risposta API contraddittoria: coupon sia updated sia notfound.")
    if(length(setdiff(inviati_norm,risposti_norm)) ||
       length(setdiff(risposti_norm,inviati_norm))) {
      # Diagnostica limitata alla struttura: mai mostrare psecret o il body.
      classi <- function(x) if(is.null(x)) "NULL" else paste(class(x),collapse="/")
      message("Diagnostica API: HTTP=",response$status_code,
        "; status=",json$status,
        "; campi=",paste(names(json),collapse=","),
        "; updated=",classi(json$updated),"/",length(json$updated),
        "; valore updated=",paste(substr(as.character(json$updated),1L,100L),collapse=" | "),
        "; notfound=",classi(json$notfound),"/",length(json$notfound),
        "; sotto-campi updated=",paste(names(json$updated),collapse=","),
        "; sotto-campi notfound=",paste(names(json$notfound),collapse=","))
      stop("Risposta API incompleta: coupon senza esito.")
    }
    if(length(notfound)) warning("Coupon non trovati dal portale: ",
       paste(notfound,collapse=", "),call.=FALSE)
    message("Portale: batch ",start,"-",start+length(batch)-1L,
       ", status=",json$status,", updated=",length(updated),
       ", notfound=",length(notfound))
    results[[length(results)+1L]] <- json
  }
  invisible(results)
}

sincronizza_portale <- function(con,coupon=NULL) {
  prodotti <- prepara_prodotti_portale(con,coupon)
  if(!length(prodotti)) {
    message("Portale: nessun coupon da sincronizzare.")
    return(invisible(prodotti))
  }
  message("Portale: ",length(prodotti)," coupon, ",
    sum(vapply(prodotti,function(p)isTRUE(p$stato),logical(1))),
    " in stato true.")
  invia_prodotti_portale(prodotti)
  invisible(prodotti)
}
