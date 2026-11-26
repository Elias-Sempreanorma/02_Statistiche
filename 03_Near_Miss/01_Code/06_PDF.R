# Report PDF A4 dal database: nessuna scrittura, solo l'ultima revisione.
# Usa esclusivamente il dispositivo PDF di R base: nessuna dipendenza aggiuntiva.
genera_pdf_verifica <- function(file, segnalazione, verifica) {
  stopifnot(nrow(segnalazione)==1L, nrow(verifica)==1L)
  rev <- suppressWarnings(as.integer(verifica$revisione[[1]]))
  if (is.na(rev) || rev <= 0L) stop("Nessuna verifica salvata da esportare.")

  uno <- function(df, nome) {
    if (!nome %in% names(df) || !nrow(df)) return(NULL)
    value <- df[[nome]][[1]]
    if (is.null(value) || !length(value) || (length(value)==1L && is.na(value)))
      return(NULL)
    value
  }
  valore <- function(df, nome) {
    x <- uno(df,nome)
    if(is.null(x)) return("")
    paste(as.character(x),collapse=", ")
  }
  data_ora <- function(x) {
    if(is.null(x) || !length(x) || all(is.na(x))) return("")
    if(inherits(x,"POSIXt"))
      return(format(x[[1]],"%d/%m/%Y %H:%M",tz="Europe/Rome"))
    z <- suppressWarnings(as.POSIXct(x[[1]],tz="Europe/Rome"))
    if(is.na(z)) return(as.character(x[[1]]))
    format(z,"%d/%m/%Y %H:%M",tz="Europe/Rome")
  }
  decodifica <- function(df,nome) {
    x <- uno(df,nome)
    if(is.null(x)) return(list())
    if(is.character(x) && length(x)==1L) {
      parsed <- tryCatch(jsonlite::fromJSON(x,simplifyVector=FALSE),
                         error=function(e) list())
      if(is.null(parsed)) return(list())
      return(parsed)
    }
    if(is.list(x)) return(x)
    as.list(x)
  }
  descrivi <- function(x,catalogo=NULL) {
    values <- unlist(x,use.names=FALSE)
    if(!length(values)) return("")
    values <- as.character(values)
    if(!is.null(catalogo)) values <- vapply(values,function(z) {
      if(z %in% names(catalogo)) paste0(z," - ",unname(catalogo[[z]])) else z
    },character(1),USE.NAMES=FALSE)
    paste(values,collapse="; ")
  }
  selezione <- function(df,nome,catalogo) {
    s <- valore(df,nome)
    if(!nzchar(s)) return("")
    if(s %in% names(catalogo)) unname(catalogo[[s]]) else s
  }
  presente <- function(v) is.character(v) && length(v)==1L &&
    !is.na(v) && nzchar(trimws(v))
  risposta <- function(v) {
    if(identical(v,"YES")) "Sì" else if(identical(v,"NO")) "No"
    else if(identical(v,"UNKNOWN")) "Non determinabile" else v
  }

  # cairo_pdf rende correttamente l'italiano con caratteri Unicode.
  if (isTRUE(capabilities("cairo"))) {
    grDevices::cairo_pdf(file,width=8.27,height=11.69,onefile=TRUE,
                         family="sans",bg="white")
  } else {
    grDevices::pdf(file,width=8.27,height=11.69,onefile=TRUE,
                   family="Helvetica",encoding="ISOLatin1.enc",
                   useDingbats=FALSE,bg="white")
  }
  on.exit(grDevices::dev.off(),add=TRUE)
  opar <- graphics::par(no.readonly=TRUE)
  on.exit(graphics::par(opar),add=TRUE)
  graphics::par(mar=c(0,0,0,0),xaxs="i",yaxs="i",bty="n")

  # Coordinate in millimetri sul foglio A4 (210 x 297).
  col_navy <- "#102B3E"
  col_teal <- "#075E64"
  col_muted <- "#586B79"
  col_light <- "#EDF4F4"
  col_rule <- "#DFE7EB"
  page <- 0L
  y <- 270
  id <- valore(verifica,"id_segnalazione")
  if (!nzchar(id)) id <- valore(segnalazione,"alert_id")

  nuova_pagina <- function() {
    page <<- page + 1L
    graphics::plot.new()
    graphics::plot.window(xlim=c(0,210),ylim=c(0,297),
                          xaxs="i",yaxs="i")
    graphics::rect(0,282,210,297,col=col_navy,border=NA)
    graphics::text(15,290,"5SAN",font=2,cex=1.42,col="white",adj=c(0,.5))
    graphics::text(46,290,"VERIFICA PRELIMINARE DELLA SEGNALAZIONE",
                   font=2,cex=.88,col="white",adj=c(0,.5))
    graphics::text(15,276,paste("ID",id),font=2,cex=.73,
                   col=col_navy,adj=c(0,.5))
    graphics::text(194,276,paste("REV.",rev),font=2,cex=.74,
                   col=col_teal,adj=c(1,.5))
    graphics::segments(15,273,195,273,col=col_rule)
    graphics::segments(15,17,195,17,col=col_rule)
    graphics::text(15,12,"5SAN · Registrazione della verifica preliminare",
                   col=col_muted,cex=.65,adj=c(0,.5))
    graphics::text(194,12,paste("Pagina",page),
                   col=col_muted,cex=.65,adj=c(1,.5))
    y <<- 266
  }
  spazio <- function(mm) if(y-mm < 22) nuova_pagina()

  # Larghezze misurate sul dispositivo PDF, senza tagliare testi lunghi.
  spezza <- function(txt,width,cex=.77,font=1) {
    txt <- gsub("\r","",as.character(txt),fixed=TRUE)
    paras <- strsplit(txt,"\n",fixed=TRUE)[[1]]
    if(!length(paras)) return("")
    result <- character()
    for(p in paras) {
      words <- strsplit(trimws(p),"[[:space:]]+")[[1]]
      if(!length(words) || (length(words)==1L && !nzchar(words))) {
        result <- c(result,"")
        next
      }
      line <- ""
      for(word in words) {
        candidate <- if(nzchar(line)) paste(line,word) else word
        if(graphics::strwidth(candidate,units="user",cex=cex,font=font)<=width) {
          line <- candidate
          next
        }
        if(nzchar(line)) result <- c(result,line)
        line <- ""
        if(graphics::strwidth(word,units="user",cex=cex,font=font)<=width) {
          line <- word
        } else {
          chars <- strsplit(word,"",fixed=TRUE)[[1]]
          for(ch in chars) {
            trial <- paste0(line,ch)
            if(nzchar(line) &&
               graphics::strwidth(trial,units="user",cex=cex,font=font)>width) {
              result <- c(result,line)
              line <- ch
            } else line <- trial
          }
        }
      }
      result <- c(result,line)
    }
    result
  }
  sezione <- function(titolo) {
    spazio(12)
    graphics::rect(15,y-7,195,y+1,col=col_light,border=NA)
    graphics::rect(15,y-7,16,y+1,col=col_teal,border=NA)
    graphics::text(20,y-3,titolo,cex=.80,font=2,col=col_navy,adj=c(0,.5))
    y <<- y-12
  }
  campo <- function(etichetta,contenuto,sempre=FALSE) {
    if(is.null(contenuto) || !length(contenuto)) contenuto <- ""
    contenuto <- paste(as.character(contenuto),collapse="; ")
    if(!presente(contenuto) && !sempre) return(invisible(FALSE))
    if(!presente(contenuto)) contenuto <- "Non registrato"
    labs <- spezza(etichetta,48,cex=.72,font=2)
    vals <- spezza(contenuto,125,cex=.77)
    n <- max(length(labs),length(vals))
    for(i in seq_len(n)) {
      spazio(4.35)
      if(i<=length(labs)) graphics::text(17,y,labs[i],adj=c(0,1),
          cex=.72,font=2,col=col_muted)
      if(i<=length(vals)) graphics::text(70,y,vals[i],adj=c(0,1),
          cex=.77,font=1,col=col_navy)
      y <<- y-4.35
    }
    y <<- y-1.8
    if(y > 22) graphics::segments(17,y,193,y,col=col_rule,lwd=.4)
    y <<- y-1.3
    invisible(TRUE)
  }

  nuova_pagina()
  sezione("01  ·  IDENTIFICAZIONE")
  campo("ID segnalazione",id,sempre=TRUE)
  campo("Revisione",as.character(rev),sempre=TRUE)
  campo("Registrata il",data_ora(uno(verifica,"data_registrazione")),sempre=TRUE)
  campo("Macchina",valore(verifica,"nome_macchina"))
  campo("Codice macchina",valore(verifica,"codice_macchina"))
  campo("Coupon",valore(verifica,"coupon"))
  campo("Periodo osservato",
    paste(data_ora(uno(verifica,"periodo_inizio")),
          data_ora(uno(verifica,"periodo_fine")),sep=" - "))
  campo("Generazione alert",data_ora(uno(verifica,"data_segnalazione")))
  campo("Origine",valore(verifica,"origine"))
  campo("Tipo segnalazione",valore(segnalazione,"alert_type"))
  campo("Descrizione alert",valore(segnalazione,"signal_description"))
  campo("Dettaglio rilevazione",valore(segnalazione,"signal_data_text"))
  campo("Sensori",valore(segnalazione,"sensor_code"))
  campo("Gateway",valore(segnalazione,"gateway_name"))

  sezione("02  ·  PRESA IN CARICO")
  campo("Compilatore",valore(verifica,"operatore_account"),sempre=TRUE)
  campo("Responsabile",valore(verifica,"responsabile_nome"),sempre=TRUE)
  campo("Funzione",selezione(verifica,"responsabile_funzione",
    c(RSPP_HSE="RSPP / HSE",MAINTENANCE="Responsabile manutenzione",
      OTHER="Altro")))
  campo("Ruolo",valore(verifica,"responsabile_ruolo"))
  campo("A09 · Primo invio",data_ora(uno(verifica,"data_primo_invio")),sempre=TRUE)

  sezione("03  ·  ESITO E VERIFICA")
  e <- valore(verifica,"esito")
  campo("A10 · Esito",if(e %in% names(esiti))
        paste0(e,". ",unname(esiti[[e]])) else e,sempre=TRUE)
  campo("A11 · Motivazione",valore(verifica,"motivazione"),sempre=TRUE)
  campo("Riferimento aziendale",valore(verifica,"riferimento"))
  campo("Evidenze",descrivi(decodifica(verifica,"evidenze"),evidenze))
  campo("Azione immediata",valore(verifica,"azione_immediata"))

  if(identical(e,"4")) {
    sezione("04  ·  CONDIZIONI E PERICOLI")
    campo("Condizioni critiche",descrivi(decodifica(verifica,"criticita"),criticita))
    campo("Altra criticità",valore(verifica,"criticita_altro"))
    campo("Pericoli",descrivi(decodifica(verifica,"pericoli"),pericoli))
    campo("Altro pericolo",valore(verifica,"pericolo_altro"))
    campo("Fonti del riscontro",descrivi(decodifica(verifica,"fonti"),fonti))
    campo("Riferimento fonti",valore(verifica,"fonti_nota"))

    sezione("05  ·  QUALIFICAZIONE")
    qualificazioni <- c(NC="Non conformità / situazione di pericolo",
      NEAR_MISS="Near miss",INJURY_EVENT="Evento con danno",
      UNDETERMINED="Non determinabile",REVIEW_NEEDED="Da riesaminare")
    campo("Qualificazione",selezione(verifica,"qualificazione",qualificazioni))
    campo("Episodio",risposta(valore(verifica,"episodio")))
    campo("Danno alla persona",risposta(valore(verifica,"danno")))
    campo("Potenziale lesivo",risposta(valore(verifica,"potenziale")))
    campo("Limiti / chiarimenti",valore(verifica,"chiarimenti"))

    sezione("06  ·  RISPOSTA AZIENDALE")
    misura_stati <- c(YES="Sì",NONE="Nessuna misura dichiarata",
                     UNKNOWN="Informazione non disponibile")
    campo("Misure dichiarate",selezione(verifica,"misure",misura_stati))
    campo("Nota sulle misure",valore(verifica,"nota_misure"))
    azioni <- decodifica(verifica,"azioni")
    if(length(azioni)) for(i in seq_along(azioni)) {
      a <- azioni[[i]]
      if(!is.list(a)) next
      tipo <- if(!is.null(a$tipo) && a$tipo %in% names(tipi_misura))
        unname(tipi_misura[[a$tipo]]) else if(!is.null(a$tipo)) a$tipo else ""
      stato <- if(!is.null(a$stato) && a$stato %in% names(stati_misura))
        unname(stati_misura[[a$stato]]) else if(!is.null(a$stato)) a$stato else ""
      campo(paste("Misura",i),paste(c(tipo,stato,
        if(!is.null(a$descrizione)) as.character(a$descrizione) else ""),
        collapse=" · "))
    }
    campo("Comunicazioni",selezione(verifica,"comunicazioni",comunicazioni))
    campo("Note comunicazioni",valore(verifica,"nota_comunicazioni"))
    campo("Stato gestione",selezione(verifica,"stato_gestione",stati_gestione))
  }

  sezione("07  ·  DECISIONE SUL SEGUITO")
  campo("Indagine 5SAN richiesta",
        if(isTRUE(uno(verifica,"indagine_richiesta"))) "Sì" else "No",
        sempre=TRUE)
  campo("Nota",
    "La verifica riporta riscontri e dichiarazioni registrati dal compilatore. La richiesta di indagine non attesta la sua apertura né la risoluzione di eventuali criticità.",
    sempre=TRUE)

  invisible(file)
}
