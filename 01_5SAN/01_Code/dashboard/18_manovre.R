  # ---------------------------------------------------------------------
  # Dati per il grafico attivazioni.
  # La base e' ORARIA: per ogni giorno considero la macchina accesa dalla
  # prima ora con un segnale fino all'ora dell'ultimo segnale compresa
  # (equivalente a terminare un'ora dopo l'ultimo segnale).
  # Per ogni sensore vengono quindi create anche le ore senza attivazioni.
  # Le granularita' da Giorno ad Anno derivano da questa stessa base.
  # ---------------------------------------------------------------------
  dati_attivazioni_orarie_modal <- reactive({
    
    filtri <- filtri_attivazioni_modal()
    req(length(filtri$sensori) > 0)
    
    sensori_selezionati <- sensori_lookup |>
      filter(
        coupon == filtri$macchina,
        cds_name %in% filtri$sensori
      ) |>
      select(cds_name, sensor_description)
    
    finestre_periodo <- finestre_orarie_macchina |>
      filter(
        coupon == filtri$macchina,
        day >= filtri$date[1],
        day <= filtri$date[2]
      ) |>
      select(day, prima_ora, ultima_ora)
    
    validate(
      need(
        nrow(sensori_selezionati) > 0 &&
          (nrow(finestre_periodo) > 0 || any(
            dati_attivazioni_orarie_grafico$coupon == filtri$macchina &
            dati_attivazioni_orarie_grafico$cds_name %in% filtri$sensori &
            dati_attivazioni_orarie_grafico$day >= filtri$date[1] &
            dati_attivazioni_orarie_grafico$day <= filtri$date[2])),
        "Nessun dato disponibile per i filtri scelti"
      )
    )
    
    ore_macchina <- if (nrow(finestre_periodo) == 0) {
      tibble(day = as.Date(character()),
        hour = as.POSIXct(character(), tz = "Europe/Rome"))
    } else finestre_periodo |>
      rowwise() |>
      reframe(
        day = day,
        hour = seq(
          from = prima_ora,
          to = ultima_ora,
          by = "hour"
        )
      ) |>
      ungroup()
    
    conteggi_periodo <- dati_attivazioni_orarie_grafico |>
      filter(
        coupon == filtri$macchina,
        day >= filtri$date[1],
        day <= filtri$date[2],
        cds_name %in% filtri$sensori
      ) |>
      select(
        day,
        hour,
        cds_name,
        sensor_description,
        attivazioni_orarie,
        redistribuite,
        gateway_disconnect_affected
      )
    
    tidyr::crossing(
      ore_macchina,
      sensori_selezionati
    ) |>
      mutate(.ora_osservata = TRUE) |>
      full_join(
        conteggi_periodo,
        by = c("day", "hour", "cds_name", "sensor_description")
      ) |>
      mutate(
        attivazioni_orarie = coalesce(attivazioni_orarie, 0),
        redistribuite = coalesce(redistribuite, FALSE),
        gateway_disconnect_affected = coalesce(
          gateway_disconnect_affected,
          FALSE
        )
      ) |>
      left_join(
        dati_attivazioni_orarie_base |> filter(coupon == filtri$macchina) |>
          select(day, hour, cds_name, sensor_description, anomalia_oraria),
        by = c("day", "hour", "cds_name", "sensor_description")
      ) |>
      mutate(anomalia_oraria = coalesce(anomalia_oraria, FALSE)) |>
      arrange(hour, cds_name)
  }) |>
    bindCache(
      filtri_attivazioni_modal()$macchina,
      filtri_attivazioni_modal()$date,
      filtri_attivazioni_modal()$sensori
    )
  
  dati_grafico_modal <- reactive({
    
    filtri <- filtri_attivazioni_modal()
    orari <- dati_attivazioni_orarie_modal()
    
    validate(
      need(nrow(orari) > 0, "Nessun dato disponibile per i filtri scelti")
    )
    
    giornalieri <- orari |>
      group_by(day, cds_name, sensor_description) |>
      summarise(
        attivazioni_giornaliere = sum(attivazioni_orarie, na.rm = TRUE),
        ore_macchina = sum(.ora_osservata %in% TRUE),
        redistribuite = any(redistribuite),
        gateway_disconnect_affected = any(
          gateway_disconnect_affected,
          na.rm = TRUE
        ),
        .groups = "drop"
      )
    
    if (identical(filtri$granularita, "Ora")) {
      risultato <- orari |>
        left_join(
          giornalieri |>
            select(day, cds_name, sensor_description, ore_macchina),
          by = c("day", "cds_name", "sensor_description")
        ) |>
        transmute(
          periodo = hour,
          cds_name,
          sensor_description,
          attivazioni = attivazioni_orarie,
          ore_aperte = ore_macchina,
          anomalia_oraria,
          redistribuite,
          gateway_disconnect_affected,
          etichetta_ore_aperte = "Ore macchina del giorno"
        )
    } else {
      risultato <- giornalieri |>
        mutate(
          periodo = periodo_bucket(day, filtri$granularita)
        ) |>
        group_by(periodo, cds_name, sensor_description) |>
        summarise(
          attivazioni = mean(attivazioni_giornaliere, na.rm = TRUE),
          ore_aperte = mean(ore_macchina, na.rm = TRUE),
          redistribuite = any(redistribuite),
          gateway_disconnect_affected = any(
            gateway_disconnect_affected,
            na.rm = TRUE
          ),
          .groups = "drop"
        ) |>
        mutate(
          anomalia_oraria = FALSE,
          etichetta_ore_aperte = if (
            identical(filtri$granularita, "Giorno")
          ) {
            "Ore macchina"
          } else {
            "Ore macchina medie/giorno"
          }
        )
    }
    
    risultato |>
      mutate(
        etichetta = cds_name,
        etichetta_completa = paste(
          cds_name,
          sensor_description,
          sep = " - "
        ),
        periodo_label = formatta_periodo_label(
          periodo,
          filtri$granularita
        )
      ) |>
      ordina_naturale() |>
      mutate(
        etichetta = factor(etichetta, levels = unique(etichetta)),
        etichetta_completa = factor(
          etichetta_completa,
          levels = unique(etichetta_completa)
        ),
        periodo_label = factor(
          periodo_label,
          levels = unique(periodo_label[order(periodo)])
        )
      )
  }) |>
    bindCache(filtri_attivazioni_modal())
  
  # Base unica per entrambi i grafici: gli zeri restano disponibili per
  # la curva e per segnalare anche l'ora di origine della redistribuzione.
  # I conteggi derivano dalla sola copia grafica, senza cambiare l'ETL.
  dati_manovre_visualizzati <- reactive({
    dati_grafico_modal() |>
      filter(is.finite(attivazioni)) |>
      mutate(redistribuite = coalesce(redistribuite, FALSE))
  })

  periodi_manovre_redistribuiti <- reactive({
    dati_manovre_visualizzati() |>
      filter(redistribuite) |>
      distinct(periodo, periodo_label)
  })

  # CSS del tooltip, condiviso tra main e modal
  tooltip_css <- paste0(
    "background-color:#234A66;",
    "color:#FFFFFF;",
    "border-left:3px solid #EBBD55;",
    "padding:8px 12px;",
    "border-radius:6px;",
    "font-size:13px;",
    "line-height:1.6;",
    "box-shadow:0 2px 8px rgba(0,0,0,0.3);"
  )
  
  # Costruisce solo il ggplot (senza girafe), usato sia dal
  # grafico principale sia dal modal
  # Asse X unico, senza facet: le coordinate delle barre, delle etichette
  # e delle fasce di periodo sono calcolate insieme, una sola volta.
  layout_barre_manovre <- reactive({
    base <- dati_manovre_visualizzati()
    barre <- base |>
      filter(attivazioni != 0) |>
      arrange(periodo, etichetta_completa)

    periodi <- base |>
      distinct(periodo, periodo_label) |>
      arrange(periodo) |>
      left_join(barre |> count(periodo, name = "n_barre"), by = "periodo") |>
      left_join(
        periodi_manovre_redistribuiti() |>
          distinct(periodo) |>
          mutate(giallo = TRUE),
        by = "periodo"
      ) |>
      mutate(
        n_barre = coalesce(n_barre, 0L),
        giallo = coalesce(giallo, FALSE),
        n_slot = pmax(n_barre, 2L),
        xmin = cumsum(n_slot + 1L) - n_slot - 0.5,
        xmax = xmin + n_slot,
        centro = (xmin + xmax) / 2
      )

    barre <- barre |>
      left_join(
        periodi |> select(periodo, xmin, xmax, n_slot, n_barre),
        by = "periodo"
      ) |>
      group_by(periodo) |>
      mutate(x = xmin + (n_slot - n_barre) / 2 + row_number() - 0.5) |>
      ungroup() |>
      arrange(x)

    list(barre = barre, periodi = periodi)
  })

  larghezza_barre_manovre <- function(w_px) {
    periodi <- layout_barre_manovre()$periodi
    max(w_px, 180 + 22 * sum(periodi$n_slot + 1L))
  }

  # Sfondo comune: estremi finiti, colore gia' compositato su bianco.
  # Nessuna scala alpha o guida puo' alterare il rettangolo nello SVG.
  sfondo_manovre_layer <- function(fasce, valori) {
    estremi <- range(c(0, valori[is.finite(valori)]))
    ampiezza <- diff(estremi)
    fasce <- fasce |>
      mutate(
        ymin = estremi[1],
        ymax = if (ampiezza > 0) estremi[2] + ampiezza * 0.06 else 1
      )
    geom_rect(
      data = fasce,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = "#F8ECCD",
      colour = NA,
      show.legend = FALSE
    )
  }

  render_activation_bar_gg <- function() {
    layout <- layout_barre_manovre()
    grafico <- layout$barre
    periodi <- layout$periodi
    periodi_gialli <- periodi |> filter(giallo)

    validate(
      need(nrow(grafico) > 0, "Nessuna manovra diversa da zero nel periodo selezionato")
    )

    componenti <- levels(droplevels(grafico$etichetta_completa))
    palette_sensori <- stats::setNames(palette_sensori_brand(length(componenti)), componenti)
    grafico <- grafico |>
      mutate(
        tooltip_barra = paste0(
          "<b>", etichetta_completa, "</b><br/>",
          "Periodo: ", periodo_label, "<br/>",
          if (identical(filtri_attivazioni_modal()$granularita, "Ora"))
            "Manovre nell'ora: " else "Manovre giornaliere: ",
          scales::label_number(accuracy = 0.1, big.mark = ".")(attivazioni),
          "<br/>", etichetta_ore_aperte, ": ",
          scales::label_number(accuracy = 0.1, decimal.mark = ",")(ore_aperte),
          " h",
          ifelse(redistribuite, nota_redistribuzione, "")
        )
      )

    ggplot(grafico, aes(x = x, y = attivazioni, fill = etichetta_completa)) +
      sfondo_manovre_layer(periodi_gialli, grafico$attivazioni) +
      geom_vline(
        data = periodi[-1L, , drop = FALSE],
        aes(xintercept = xmin - 0.5),
        inherit.aes = FALSE,
        colour = "#D4D9DD",
        linewidth = 0.45
      ) +
      geom_col_interactive(
        aes(
          tooltip = tooltip_barra,
          data_id = paste(etichetta_completa, as.numeric(periodo), sep = "__")
        ),
        width = 0.74,
        position = "identity",
        show.legend = c(fill = TRUE)
      ) +
      scale_x_continuous(
        limits = c(min(periodi$xmin), max(periodi$xmax)),
        breaks = grafico$x,
        labels = as.character(grafico$cds_name),
        expand = expansion(add = 0.35),
        sec.axis = dup_axis(
          breaks = periodi$centro,
          labels = as.character(periodi$periodo_label),
          name = NULL
        )
      ) +
      scala_y_manovre_visualizzate(grafico$attivazioni) +
      scale_fill_manual(values = palette_sensori, name = "Componente") +
      labs(
        title = NULL, x = NULL, y = "Manovre",
        caption = if (nrow(periodi_gialli) > 0)
          "Sfondo giallo: manovre orarie redistribuite per interruzione della connessione." else NULL
      ) +
      tema_san(base_size = 13) +
      theme(
        panel.grid.major.x = element_blank(),
        axis.text.x.bottom = element_text(size = 11, angle = 90, vjust = 0.5, hjust = 1),
        axis.text.x.top = element_text(size = 10, colour = SAN_BLUE, face = "bold",
          angle = 0, hjust = 0.5),
        axis.ticks.x.top = element_blank(),
        axis.text.y = element_text(size = 13),
        plot.title = element_blank(),
        legend.position = "bottom",
        legend.title = element_text(size = 13),
        legend.text = element_text(size = 13)
      )
  }

  # Serie temporale dei conteggi effettivamente mostrati (redistribuiti).
  # I punti reali restano interattivi con tooltip.
  render_activation_trend_gg <- function() {
    
    grafico <- dati_manovre_visualizzati() |>
      group_by(cds_name, sensor_description) |>
      filter(any(attivazioni != 0)) |>
      ungroup()
    granularita <- filtri_attivazioni_modal()$granularita
    
    validate(
      need(nrow(grafico) > 0, "Nessun dato disponibile per i filtri scelti")
    )
    
    componenti <- levels(droplevels(grafico$etichetta_completa))
    palette_sensori <- stats::setNames(palette_sensori_alternata(length(componenti)), componenti)
    
    tooltip_punti <- paste0(
      "<b>", grafico$etichetta_completa, "</b><br/>",
      "Periodo: ", grafico$periodo_label, "<br/>",
      if (identical(granularita, "Ora")) "Manovre nell'ora: " else "Manovre giornaliere: ",
      scales::label_number(
        accuracy = 1,
        big.mark = "."
      )(grafico$attivazioni),
      "<br/>", grafico$etichetta_ore_aperte, ": ",
      scales::label_number(accuracy = 0.1, decimal.mark = ",")(grafico$ore_aperte),
      " h",
      ifelse(grafico$redistribuite, nota_redistribuzione, "")
    )
    
    # Stessi periodi gialli del grafico a barre, con coordinate temporali
    # numeriche (secondi per Ora, giorni per tutte le altre granularita').
    # Si evita la conversione implicita Date/Inf durante il rendering SVG.
    grafico <- grafico |> mutate(x_temporale = as.numeric(periodo))
    sfondo <- periodi_manovre_redistribuiti() |>
      mutate(
        xmin = as.numeric(periodo) -
          if (identical(granularita, "Ora")) 1800 else 0.5,
        xmax = if (identical(granularita, "Ora")) as.numeric(periodo) + 1800 else
          if (identical(granularita, "Settimana")) as.numeric(periodo) + 6.5 else
          if (identical(granularita, "Mese")) as.numeric(periodo %m+% months(1)) - 0.5 else
          if (identical(granularita, "Trimestre")) as.numeric(periodo %m+% months(3)) - 0.5 else
          if (identical(granularita, "Anno")) as.numeric(periodo %m+% years(1)) - 0.5 else
          as.numeric(periodo) + 0.5
      )
    sfondo_layer <- sfondo_manovre_layer(sfondo, grafico$attivazioni)

    if (identical(granularita, "Ora")) {
      return(
        ggplot(
          grafico |>
            mutate(
              giorno_linea = as.Date(
                periodo,
                tz = "Europe/Rome"
              )
            ),
          aes(
            x = x_temporale,
            y = attivazioni,
            color = etichetta_completa,
            group = interaction(
              etichetta_completa,
              giorno_linea
            )
          )
        ) +
          sfondo_layer +
          geom_line(linewidth = 0.8) +
          geom_point_interactive(
            aes(
              tooltip = tooltip_punti,
              data_id = paste(
                etichetta_completa,
                periodo_label,
                sep = "__"
              )
            ),
            size = 1.8
          ) +
          scale_x_continuous(
            breaks = sort(unique(grafico$x_temporale)),
            labels = function(x) format(
              as.POSIXct(x, origin = "1970-01-01", tz = "Europe/Rome"),
              "%d-%m %H:00", tz = "Europe/Rome"
            ),
            minor_breaks = NULL
          ) +
          scala_y_manovre_visualizzate(grafico$attivazioni) +
          scale_color_manual(
            values = palette_sensori,
            name = "Componente"
          ) +
          labs(x = NULL, y = "Manovre", caption = if (nrow(sfondo) > 0)
            "Sfondo giallo: manovre orarie redistribuite per interruzione della connessione." else NULL) +
          tema_san(base_size = 13) +
          theme(
            panel.grid.minor = element_blank(),
            panel.grid.major.x = element_line(
              color = "#B8C4CC",
              linewidth = 0.5
            ),
            axis.text.x = element_text(
              size = 10,
              angle = 90,
              face = "bold",
              hjust = 1,
              vjust = 0.5
            ),
            axis.text.y = element_text(size = 11),
            plot.title = element_blank(),
            legend.position = "bottom",
            legend.title = element_text(size = 13),
            legend.text = element_text(size = 13)
          )
      )
    }
    
    breaks_periodo <- calcola_breaks_periodo(grafico$periodo)
    
    ggplot() +
      sfondo_layer +
      # Linea sui valori redistribuiti REALI; la spline interpolata poteva
      # introdurre picchi o alterare visivamente il profilo temporale.
      geom_line(
        data = grafico,
        aes(
          x = x_temporale,
          y = attivazioni,
          color = etichetta_completa,
          group = etichetta_completa
        ),
        linewidth = 1,
        na.rm = FALSE
      ) +
      geom_point_interactive(
        data = grafico,
        aes(
          x = x_temporale,
          y = attivazioni,
          color = etichetta_completa,
          tooltip = tooltip_punti,
          data_id = paste(
            etichetta_completa,
            periodo_label,
            sep = "__"
          )
        ),
        size = 1.8
      ) +
      scale_x_continuous(
        breaks = as.numeric(breaks_periodo),
        labels = formatta_periodo_label(breaks_periodo, granularita)
      ) +
      scala_y_manovre_visualizzate(grafico$attivazioni) +
      scale_color_manual(values = palette_sensori, name = "Componente") +
      labs(x = NULL, y = "Manovre", caption = if (nrow(sfondo) > 0)
        "Sfondo giallo: manovre orarie redistribuite per interruzione della connessione." else NULL) +
      tema_san(base_size = 13) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(
          color = "#B8C4CC",
          linewidth = 0.5
        ),
        axis.text.x = element_text(
          size = 12,
          angle = 90,
          face = "bold",
          hjust = 1,
          vjust = 0.5
        ),
        axis.ticks.x = element_line(
          color = "#6B7380",
          linewidth = 0.5
        ),
        axis.text.y = element_text(size = 11),
        plot.title = element_blank(),
        legend.position = "bottom",
        legend.title = element_text(size = 13),
        legend.text = element_text(size = 13)
      )
  }
  
  # Modal (size = "xl", ~95vw): larghezza misurata dal JS dopo l'apertura.
  # In modalita' oraria il contenitore interno ha una larghezza reale in pixel:
  # il grafico mantiene quindi la propria scala e lo scorrimento avviene nel
  # contenitore esterno, senza comprimere l'SVG per farlo stare a schermo.
  output$modal_activationPlot_container <- renderUI({
    w_px <- if (!is.null(input$modal_px_width) && input$modal_px_width > 0)
      input$modal_px_width else 1100
    
    plot_px <- larghezza_barre_manovre(w_px)

    div(
      class = "activation-scroll-inner",
      style = paste0(
        "width:", round(plot_px), "px;",
        "min-width:", round(plot_px), "px;"
      ),
      girafeOutput(
        "modal_activationPlot",
        width = "100%",
        height = "380px"
      )
    )
  })
  
  output$modal_activationTrendPlot_container <- renderUI({
    w_px <- if (!is.null(input$modal_px_width) && input$modal_px_width > 0)
      input$modal_px_width else 1100
    
    grafico <- dati_grafico_modal()
    n_periodi <- dplyr::n_distinct(grafico$periodo)
    
    plot_px <- if (
      identical(filtri_attivazioni_modal()$granularita, "Ora")
    ) {
      max(w_px, n_periodi * 55)
    } else {
      w_px
    }
    
    div(
      class = "activation-scroll-inner",
      style = paste0(
        "width:", round(plot_px), "px;",
        "min-width:", round(plot_px), "px;"
      ),
      girafeOutput(
        "modal_activationTrendPlot",
        width = "100%",
        height = "380px"
      )
    )
  })
  
  output$modal_activationPlot <- renderGirafe({
    w_px <- if (!is.null(input$modal_px_width) && input$modal_px_width > 0)
      input$modal_px_width else 1100
    
    plot_px <- larghezza_barre_manovre(w_px)

    girafe(
      ggobj      = render_activation_bar_gg(),
      width_svg  = plot_px / 72,
      height_svg = 380 / 72,
      options    = list(
        opts_tooltip(css = tooltip_css, use_fill = FALSE),
        opts_hover(css = "opacity:0.8;cursor:pointer;"),
        opts_toolbar(
          hidden = c("selection", "zoom", "misc")
        )
      )
    )
  })
  
  output$modal_activationTrendPlot <- renderGirafe({
    w_px <- if (!is.null(input$modal_px_width) && input$modal_px_width > 0)
      input$modal_px_width else 1100
    
    grafico <- dati_grafico_modal()
    n_periodi <- dplyr::n_distinct(grafico$periodo)
    
    plot_px <- if (
      identical(filtri_attivazioni_modal()$granularita, "Ora")
    ) {
      max(w_px, n_periodi * 55)
    } else {
      w_px
    }
    
    girafe(
      ggobj      = render_activation_trend_gg(),
      width_svg  = plot_px / 72,
      height_svg = 380 / 72,
      options    = list(
        opts_tooltip(css = tooltip_css, use_fill = FALSE),
        opts_hover(css = "opacity:0.8;cursor:pointer;"),
        opts_toolbar(
          hidden = c("selection", "zoom", "misc")
        )
      )
    )
  })
  
