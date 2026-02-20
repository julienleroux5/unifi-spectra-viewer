server <- function(input, output, session) {
  options(shiny.maxRequestSize = 2000 * 1024^2)

  # ---- Reactive values ----
  rv <- reactiveValues(
    con_params    = NULL,
    folders       = NULL,
    analyses      = NULL,
    samples_list  = NULL,
    components    = NULL,
    chrom_infos   = NULL,
    spectra_result = NULL
  )

  # ==========================
  # CONNECTION
  # ==========================

  observeEvent(input$btn_connect, {
    tryCatch({
      rv$con_params <- arcMS::create_connection_params(
        identityurl = input$identity_url,
        username    = input$username,
        password    = input$password,
        apihosturl  = input$api_host_url,
        install     = FALSE,
        verbose     = FALSE
      )
      output$connection_status <- renderUI({
        tags$span(
          icon("check"), "Connected",
          style = "color: green; font-weight: bold; margin-left: 10px;"
        )
      })
    }, error = function(e) {
      output$connection_status <- renderUI({
        tags$span(
          icon("exclamation-triangle"), paste("Error:", e$message),
          style = "color: red; margin-left: 10px;"
        )
      })
    })
  })

  # ==========================
  # FOLDER BROWSING
  # ==========================

  observeEvent(input$btn_load_folders, {
    req(rv$con_params)
    tryCatch({
      rv$folders <- arcMS::folders_search(rv$con_params)
    }, error = function(e) {
      showNotification(paste("Error loading folders:", e$message), type = "error")
    })
  })

  output$folders_table <- renderDT({
    req(rv$folders)
    cols <- intersect(c("id", "name", "path", "folderType"), names(rv$folders))
    rv$folders[, cols, drop = FALSE]
  }, selection = "single", options = list(scrollX = TRUE))

  # When a folder is selected, load its analyses
  observeEvent(input$folders_table_rows_selected, {
    req(rv$folders)
    s <- input$folders_table_rows_selected
    if (length(s) == 0) return()
    folder_id <- rv$folders$id[s]
    tryCatch({
      rv$analyses <- arcMS::analysis_search(folder_id, rv$con_params)
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "warning")
      rv$analyses <- NULL
    })
  })

  output$analyses_table <- renderDT({
    req(rv$analyses)
    cols <- intersect(c("id", "name", "description", "createdAt"), names(rv$analyses))
    rv$analyses[, cols, drop = FALSE]
  }, selection = "single", options = list(scrollX = TRUE))

  # When an analysis is selected, load its samples
  observeEvent(input$analyses_table_rows_selected, {
    req(rv$analyses)
    s <- input$analyses_table_rows_selected
    if (length(s) == 0) return()
    analysis_id <- rv$analyses$id[s]
    tryCatch({
      rv$samples_list <- arcMS::get_samples_list(analysis_id, rv$con_params)
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
    })
  })

  output$samples_table <- renderDT({
    req(rv$samples_list)
    cols <- intersect(
      c("sampleName", "id", "name", "sample.sampleType",
        "sample.wellPosition", "sample.replicateNumber"),
      names(rv$samples_list)
    )
    rv$samples_list[, ..cols]
  }, selection = "single", options = list(scrollX = TRUE))

  # Update sample selectors when samples_list changes
  observe({
    req(rv$samples_list)
    sample_names <- as.character(rv$samples_list$sampleName)
    updateSelectInput(session, "chrom_sample", choices = sample_names)
    updateSelectInput(session, "ms_sample", choices = sample_names)
  })

  # Helper to get selected sample ID from a selectInput
  get_sample_id <- function(sample_name_input) {
    req(rv$samples_list, sample_name_input)
    if (sample_name_input == "") return(NULL)
    # defining data.table variable locally to avoid NSE notes
    sampleName <- NULL
    id_val <- rv$samples_list[sampleName == sample_name_input, id]
    if (length(id_val) == 0) return(NULL)
    as.character(id_val[1])
  }

  # ==========================
  # CHROMATOGRAMS
  # ==========================

  observeEvent(input$chrom_sample, {
    sid <- get_sample_id(input$chrom_sample)
    req(sid)
    tryCatch({
      rv$chrom_infos <- arcMS::get_chromatogram_infos(sid, rv$con_params)
      if (nrow(rv$chrom_infos) > 0) {
        chrom_names <- rv$chrom_infos$name
        updateSelectInput(session, "chrom_id", choices = chrom_names)
      }
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "warning")
    })
  })

  output$chrom_plot <- renderPlotly({
    req(rv$chrom_infos, input$chrom_id)
    sid <- get_sample_id(input$chrom_sample)
    req(sid)

    # defining data.table variable locally
    name <- NULL
    chrom_row <- rv$chrom_infos[name == input$chrom_id]
    req(nrow(chrom_row) > 0)
    chrom_id <- as.character(chrom_row$id[1])

    tryCatch({
      chrom_data <- arcMS::get_chromatogram_data(sid, chrom_id, rv$con_params)
      plot_ly(
        data = chrom_data,
        x = ~retentionTimes, y = ~intensities,
        type = "scatter", mode = "lines",
        line = list(width = 1)
      ) |>
        layout(
          xaxis = list(title = "Retention Time (min)"),
          yaxis = list(title = "Intensity")
        )
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
      plotly_empty()
    })
  })

  # ==========================
  # COMPONENTS & MS SPECTRA
  # ==========================

  observeEvent(input$ms_sample, {
    sid <- get_sample_id(input$ms_sample)
    req(sid)
    tryCatch({
      rv$components <- arcMS::get_components(sid, rv$con_params)
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "warning")
      rv$components <- NULL
    })
  })

  components_display <- reactive({
    req(rv$components)
    cols <- intersect(
      c("id", "name", "comment", "label", "componentStatus",
        "chromatographic.retentionTime", "ms.massToChargeRatio",
        "ms.detectorCounts", "ms.msResponse",
        "ims.driftTime", "ims.collisionCrossSection"),
      names(rv$components)
    )
    rv$components[, ..cols]
  })

  # Sort components: TargetIdentified > CandidateIdentified > CandidateUnidentified > others
  components_sorted <- reactive({
    dt <- components_display()
    req(nrow(dt) > 0)
    status_order <- c("TargetIdentified", "CandidateIdentified",
                      "CandidateUnidentified", "TargetMissing")
    # defining data.table variable locally
    componentStatus <- NULL
    dt[, componentStatus := factor(componentStatus, levels = status_order)]
    dt[order(componentStatus)]
  })

  output$components_table <- renderDT({
    components_sorted()
  }, selection = "single", options = list(scrollX = TRUE, pageLength = 15),
     filter = "top")

  # Selected component
  sel_component <- reactive({
    req(input$components_table_rows_selected)
    s <- input$components_table_rows_selected
    components_sorted()[s, ]
  })

  output$sel_rt <- renderText({
    req(sel_component())
    sel <- sel_component()
    if ("chromatographic.retentionTime" %in% names(sel))
      as.character(sel$chromatographic.retentionTime)
    else "N/A"
  })

  output$sel_dt <- renderText({
    req(sel_component())
    sel <- sel_component()
    if ("ims.driftTime" %in% names(sel))
      as.character(sel$ims.driftTime)
    else "N/A"
  })

  output$sel_mz <- renderText({
    req(sel_component())
    sel <- sel_component()
    if ("ms.massToChargeRatio" %in% names(sel))
      as.character(sel$ms.massToChargeRatio)
    else "N/A"
  })

  output$sel_rt_range <- renderText({
    sprintf("(\u00b1 %.3f min)", input$rt_tolerance)
  })

  output$sel_dt_range <- renderText({
    req(rv$spectra_result)
    bb <- rv$spectra_result$best_bin
    tol <- as.integer(input$dt_tolerance)
    if (input$use_ims && !is.na(bb)) {
      bin_min <- max(1L, bb - tol)
      bin_max <- min(200L, bb + tol)
      bdt <- rv$spectra_result$best_dt
      # Compute DT range in ms from the bin_dt_table aligned DTs
      bdt_tbl <- rv$spectra_result$bin_dt_table
      dt_min_ms <- if (!is.null(bdt_tbl) && nrow(bdt_tbl) > 0) {
        v <- bdt_tbl[bdt_tbl$bin == bin_min, "aligned_dt"]
        if (length(v) > 0 && !is.na(v[[1]])) v[[1]] else NA_real_
      } else NA_real_
      dt_max_ms <- if (!is.null(bdt_tbl) && nrow(bdt_tbl) > 0) {
        v <- bdt_tbl[bdt_tbl$bin == bin_max, "aligned_dt"]
        if (length(v) > 0 && !is.na(v[[1]])) v[[1]] else NA_real_
      } else NA_real_
      bdt_str <- if (!is.null(bdt) && !is.na(bdt)) sprintf(" / %.4f ms", bdt) else ""
      range_str <- if (!is.na(dt_min_ms) && !is.na(dt_max_ms)) {
        sprintf(" [%.4f\u2013%.4f ms]", dt_min_ms, dt_max_ms)
      } else ""
      sprintf("(\u00b1%d bins%s%s)", tol, range_str, bdt_str)
    } else {
      "(no IMS)"
    }
  })

  # Trigger spectra retrieval when component is selected or params change
  observeEvent(
    list(sel_component(), input$rt_tolerance, input$dt_tolerance,
         input$use_ims, input$combine_scans, input$combine_bins,
         input$centroid, input$mz_window),
    {
      sel <- sel_component()
      req(sel)
      sid <- get_sample_id(input$ms_sample)
      req(sid)

      # Get marker parameters
      rt_val <- as.numeric(sel$chromatographic.retentionTime)
      mz_val <- as.numeric(sel$ms.massToChargeRatio)

      # DT may be absent if no IMS
      dt_val <- if ("ims.driftTime" %in% names(sel)) {
        as.numeric(sel$ims.driftTime)
      } else {
        0
      }

      req(!is.na(rt_val), !is.na(mz_val))

      tryCatch({
        withProgress(message = "Retrieving spectra...", value = 0.5, {
          rv$spectra_result <- arcMS::get_marker_spectra(
            sample_id       = sid,
            rt               = rt_val,
            dt               = dt_val,
            mz               = mz_val,
            rt_tolerance     = input$rt_tolerance,
            dt_tolerance     = as.integer(input$dt_tolerance),
            combine_scans    = input$combine_scans,
            combine_bins     = input$combine_bins,
            use_ims          = input$use_ims,
            centroid         = input$centroid,
            mz_window        = input$mz_window,
            connection_params = rv$con_params
          )
        })
      }, error = function(e) {
        showNotification(paste("Error retrieving spectra:", e$message), type = "error")
        rv$spectra_result <- NULL
      })
    },
    ignoreInit = TRUE
  )

  output$scan_count <- renderText({
    req(rv$spectra_result)
    as.character(rv$spectra_result$scan_count)
  })

  output$best_bin_text <- renderText({
    req(rv$spectra_result)
    bb <- rv$spectra_result$best_bin
    if (is.na(bb)) "N/A" else as.character(bb)
  })

  output$raw_bin_text <- renderText({
    req(rv$spectra_result)
    rb <- rv$spectra_result$raw_bin
    if (is.null(rb) || is.na(rb)) "N/A" else as.character(rb)
  })

  output$best_dt_text <- renderText({
    req(rv$spectra_result)
    bdt <- rv$spectra_result$best_dt
    if (is.null(bdt) || is.na(bdt)) "N/A" else sprintf("%.4f ms", bdt)
  })

  # ---- MS Plot Low ----
  output$ms_plot_low <- renderPlotly({
    req(rv$spectra_result)
    dt <- rv$spectra_result$low
    req(nrow(dt) > 0)

    plot_ly(data = dt, x = ~masses, y = ~intensities, type = "bar") |>
      layout(
        barmode = "group", bargap = 0.8,
        xaxis = list(title = "m/z"),
        yaxis = list(title = "Intensity")
      )
  })

  # ---- MS Plot High ----
  output$ms_plot_high <- renderPlotly({
    req(rv$spectra_result)
    dt <- rv$spectra_result$high
    req(nrow(dt) > 0)

    plot_ly(data = dt, x = ~masses, y = ~intensities, type = "bar") |>
      layout(
        barmode = "group", bargap = 0.8,
        xaxis = list(title = "m/z"),
        yaxis = list(title = "Intensity")
      )
  })

  # ---- Peak Tables ----
  output$peak_table_low <- renderDT({
    req(rv$spectra_result)
    dt <- rv$spectra_result$low
    req(nrow(dt) > 0)
    dt[order(-intensities)]
  }, options = list(pageLength = 20, scrollX = TRUE))

  output$peak_table_high <- renderDT({
    req(rv$spectra_result)
    dt <- rv$spectra_result$high
    req(nrow(dt) > 0)
    dt[order(-intensities)]
  }, options = list(pageLength = 20, scrollX = TRUE))
}
