# =================================================================================
# index.R (Versión 13.0 - Almacenamiento Completo de Métricas)
# - MODIFICADO: La función `save_calculations_to_db` ahora calcula y guarda los
#   porcentajes de TODAS las métricas y sub-métricas (A.1, A.2, B.1, B.2, etc.)
#   en sus respectivas columnas en la tabla `evaluaciones` para garantizar la
#   trazabilidad y la consistencia de datos con otros módulos como el dashboard.
# =================================================================================
library(shiny)
library(DT)
library(plotly)
library(dplyr)
library(shinyWidgets)
library(DBI)
library(scales)

indexUI <- function(id) {
  ns <- NS(id)
  tagList(
    wellPanel(class = "module-title-panel", 
              h3(strong("Results Index"))
    ),
    fluidRow(
      column(3, uiOutput(ns("j4_selector_idx"))),
      column(3, uiOutput(ns("year_selector_ui"))),
      column(2, selectInput(ns("semester_input_idx"), "Select Semester:", choices = c("S1", "S2"))), 
      column(2, actionButton(ns("btn_save_calc"), "Save Calculation", class = "btn-primary", style="margin-top: 25px; width: 100%;")),
      column(2, uiOutput(ns("save_all_button_ui")))
    ),
    hr(),
    
    fluidRow(
      column(12, wellPanel(
        h4("Overall Score & Achievement"),
        DTOutput(ns("tbl_score_top"))
      ))
    ),
    
    fluidRow(
      column(12, wellPanel( uiOutput(ns("index_title_ui")) ))
    ),
    fluidRow( 
      column(12, 
             wellPanel( 
               h4("Section Detail"), 
               DTOutput(ns("tbl_section_detail")) 
             )
      )
    ),
    fluidRow( 
      column(12, 
             wellPanel( 
               h4("Question Detail"), 
               DTOutput(ns("tbl_detail")) 
             )
      )
    ),
    fluidRow( 
      column(12, 
             wellPanel( 
               h4("Metrics Summary (Radar Data)"), 
               DTOutput(ns("tbl_metrics")) 
             )
      )
    ),
    fluidRow( 
      column(12, 
             wellPanel( 
               h4("Radar Chart"), 
               plotlyOutput(ns("radar_plotly"), height = "550px") 
             )
      )
    )
  )
}

indexServer <- function(id, con, current_user_id, current_user_role, preguntas, opciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a) && nzchar(trimws(as.character(a)))) a else b
    
    dt_standard_options <- list(
      dom = 'Bfrtip', 
      buttons = list(list(extend = 'copy', text = 'Copy'), list(extend = 'csv', text = 'CSV', filename = paste0("HyR_IndexData_", Sys.Date())), list(extend = 'excel', text = 'Excel', filename = paste0("HyR_IndexData_", Sys.Date()))),
      pageLength = 10, 
      lengthMenu = list(c(10, 25, 50, -1), c('10', '25', '50', 'All')), 
      scrollX = TRUE, 
      autoWidth = FALSE 
    )
    
    available_years <- reactive({
      tryCatch({
        dbGetQuery(con, "SELECT DISTINCT year FROM respuestas ORDER BY year DESC")$year
      }, error = function(e) {
        showNotification(paste("DB Error fetching years:", e$message), type="error")
        return(as.character(format(Sys.Date(), "%Y")))
      })
    })
    
    output$year_selector_ui <- renderUI({
      selectInput(ns("year_idx"), "Select Year:", choices = available_years(), selected = available_years()[1])
    })
    
    output$save_all_button_ui <- renderUI({
      if (current_user_role() != "J4") {
        actionButton(ns("btn_save_all"), "Save All for Period", class = "btn-warning", style="margin-top: 25px; width: 100%;")
      } else {
        NULL
      }
    })
    
    generate_bar_html <- function(value) {
      value_num <- round(as.numeric(gsub("%", "", value)), 0)
      if (is.na(value_num)) return("")
      value_num <- max(0, min(100, value_num))
      
      color <- if (value_num >= 70) "#28a745" else if (value_num >= 30) "#ffc107" else "#dc3545"
      text_color <- if (value_num > 40 && value_num < 95) "white" else "black"
      
      sprintf(
        "<div style='position: relative; background-color: #e9ecef; border-radius: 3px; height: 22px; width: 100%%; text-align: center; line-height: 22px;'>
          <div style='position: absolute; left: 0; top: 0; height: 100%%; width: %.0f%%; background-color: %s; border-radius: 3px;'></div>
          <div style='position: absolute; left: 0; top: 0; width: 100%%; height: 100%%; color: %s; font-weight: bold; font-size: 12px;'>%.0f%%</div>
        </div>",
        value_num, color, text_color, value_num
      )
    }
    
    j4_df_idx <- reactive({
      tryCatch({
        dbGetQuery(con, "SELECT u.id_us, u.usuario, jd.supplier FROM usuarios u LEFT JOIN j4_details jd ON u.id_us = jd.id_us WHERE u.rol = 'J4' ORDER BY u.usuario")
      }, error = function(e) {
        showNotification(paste("Error loading J4 users:", e$message), type="error")
        return(data.frame(id_us=integer(0), usuario=character(0), supplier=character(0)))
      })
    })
    
    output$j4_selector_idx <- renderUI({
      current_user_r <- current_user_role() 
      if (current_user_r %in% c("J1", "Admin", "J2", "J3")) { 
        df_j4s <- j4_df_idx()
        choices_j4s <- setNames(df_j4s$id_us, paste(df_j4s$usuario, ifelse(is.na(df_j4s$supplier) | df_j4s$supplier == "", "", paste("-", df_j4s$supplier))))
        if (length(choices_j4s) == 0) return(tags$p("No J4 users available."))
        selectInput(ns("target_j4_idx"), "Select Supplier:", choices = choices_j4s)
      } else { NULL }
    })
    
    output$index_title_ui <- renderUI({
      req(input$year_idx, input$semester_input_idx)
      year_s <- input$year_idx; sem_s <- input$semester_input_idx ; j4_display_name <- ""
      current_user_r <- current_user_role(); current_j4_id_val <- current_user_id()
      if (current_user_r %in% c("J1", "Admin", "J2", "J3")) {
        req(input$target_j4_idx); selected_j4_id <- as.integer(input$target_j4_idx); df_j4 <- j4_df_idx()
        if (!is.null(df_j4) && nrow(df_j4) > 0) { j4_info <- df_j4 %>% filter(id_us == selected_j4_id); if(nrow(j4_info) > 0) j4_display_name <- paste("for", j4_info$usuario[1], ifelse(is.na(j4_info$supplier[1]) | j4_info$supplier[1] == "", "", paste("-", j4_info$supplier[1]))) }
      } else if (current_user_r == "J4") {
        req(current_j4_id_val); j4_info <- dbGetQuery(con, sprintf("SELECT usuario, supplier FROM usuarios u LEFT JOIN j4_details jd ON u.id_us = jd.id_us WHERE u.id_us = %d", current_j4_id_val))
        if(nrow(j4_info) > 0) j4_display_name <- paste("for", j4_info$usuario[1], ifelse(is.na(j4_info$supplier[1]) | j4_info$supplier[1] == "", "", paste("-", j4_info$supplier[1]))) 
      }
      h3(paste("SURVEY RESULTS –", year_s, sem_s, j4_display_name)) 
    })
    
    sections_map_eval <- list(
      A = list(name = "A. Policy Commitments", col_seccion = "pct_seccion_a_compromisos_politicos", items = list(
        list(idx = c(1),       label = "A.1 Guiding Principles (1)",                            col = "pct_a1_declaracion_ddhh",           weight = 0.50),
        list(idx = c(2:6),     label = "A.2 ILO Fundamental Conventions (2, 3, 4, 5, 6)",       col = "pct_a2_convenios_oit",              weight = 0.50)
      )),
      B = list(name = "B. Human Rights Due Diligence", col_seccion = "pct_seccion_b_debida_diligencia", items = list(
        list(idx = c(12),      label = "B.1 Identification",    col = "pct_b1_identificacion_impactos",    weight = 0.25),
        list(idx = c(13),      label = "B.2 Assessment",        col = "pct_b2_evaluacion_impactos",        weight = 0.25),
        list(idx = c(14, 15),  label = "B.3 Integration",       col = "pct_b3_integracion_plan_accion",    weight = 0.20),
        list(idx = c(16),      label = "B.4 Monitoring",        col = "pct_b4_seguimiento_ddhh",           weight = 0.20),
        list(idx = c(18),      label = "B.5 Communication",     col = "pct_b5_comunicacion_ddhh",          weight = 0.10)
      )),
      C = list(name = "C. Grievance Mechanisms", col_seccion = "pct_seccion_c_mecanismos_queja", items = list(
        list(idx = c(19),      label = "C. Grievance Mechanisms", col = "pct_c1_mecanismos_eficientes",      weight = 1.00)
      )),
      D = list(name = "D. Management's capacity", col_seccion = "pct_seccion_d_capacidad_gestion", items = list(
        list(idx = c(9, 10, 22), label = "D.1 Implementation and supervision team",  col = "pct_d1_equipo_implementacion",      weight = 0.25),
        list(idx = c(11, 23),    label = "D.2 Independent budget for implementation", col = "pct_d2_presupuesto_implementacion",   weight = 0.25),
        list(idx = c(17),        label = "D.3 Application and control mechanisms",    col = "pct_d3_mecanismos_aplicacion_control", weight = 0.25),
        list(idx = c(20, 21),    label = "D.4 Training on HH.RR. and due diligence",  col = "pct_d4_formacion_ddhh",             weight = 0.25)
      ))
    )
    
    fetch_and_calculate_data <- function(j4_id, year, semester) {
      query_resp <- "SELECT * FROM respuestas WHERE id_us = $1 AND year = $2 AND semester = $3 ORDER BY fecha_evaluacion DESC LIMIT 1"
      resp_db_data <- tryCatch(dbGetQuery(con, query_resp, params = list(j4_id, year, semester)), error = function(e){ NULL })
      
      if (is.null(resp_db_data) || nrow(resp_db_data) == 0) return(NULL)
      
      pts_calc <- sapply(1:length(preguntas), function(i) {
        resp_label <- resp_db_data[[paste0("p", i)]]
        incentivo <- resp_db_data[[paste0("p", i, "_incentivo")]] %in% c(TRUE, "t", 1)
        base_points <- if (!is.null(resp_label) && nzchar(resp_label)) {
          opciones[[i]]$valor[opciones[[i]]$etiqueta == paste0(resp_label, ".")]
        } else { 0 }
        pts_incentivo <- if (nrow(opciones[[i]]) <= 4) 16 else 12
        min(100, (if(length(base_points) > 0) base_points[1] else 0) + (if(incentivo) pts_incentivo else 0))
      })
      
      max_pts_calc <- sapply(opciones, function(opt) max(opt$valor, na.rm = TRUE))
      
      data.frame(num_pregunta = 1:length(preguntas), pregunta_texto = preguntas, points = pts_calc, max_points = max_pts_calc)
    }
    
    # =============================== INICIO DE LA MODIFICACIÓN ===============================
    save_calculations_to_db <- function(processed_df, j4_id, year, semester, show_notifs = TRUE) {
      if(is.null(processed_df)) return()
      
      data_for_eval_tbl <- list(id_us = j4_id, year = year, semester = semester)
      section_scores <- list()
      
      # Itera sobre cada sección para calcular puntajes
      for (sec_key in names(sections_map_eval)) {
        s_conf <- sections_map_eval[[sec_key]]
        weighted_score <- 0
        
        # Itera sobre cada sub-item
        for (item in s_conf$items) {
          i_data <- processed_df %>% filter(num_pregunta %in% item$idx)
          pts_i <- sum(i_data$points, na.rm = TRUE)
          max_i <- sum(i_data$max_points, na.rm = TRUE)
          
          # Calcula el porcentaje del sub-item (sin redondear)
          pct_i <- if (max_i > 0) (100 * pts_i / max_i) else 0
          pct_i <- min(100, pct_i)
          
          # Suma ponderada para el total de la sección
          weighted_score <- weighted_score + (pct_i * item$weight)
          
          # === CAMBIO CLAVE: Almacenar el porcentaje del sub-item para guardarlo en la DB ===
          # La columna de destino se toma del objeto `sections_map_eval`
          if (!is.null(item$col)) {
            data_for_eval_tbl[[item$col]] <- pct_i
          }
          # =================================================================================
        }
        section_scores[[sec_key]] <- weighted_score
      }
      
      # Almacena los puntajes ponderados de las secciones principales
      data_for_eval_tbl[[sections_map_eval$A$col_seccion]] <- section_scores$A
      data_for_eval_tbl[[sections_map_eval$B$col_seccion]] <- section_scores$B
      data_for_eval_tbl[[sections_map_eval$C$col_seccion]] <- section_scores$C
      data_for_eval_tbl[[sections_map_eval$D$col_seccion]] <- section_scores$D
      
      # Calcula el puntaje total y el score
      data_for_eval_tbl$achieved_total_pct <- sum(unlist(section_scores) * c(0.10, 0.35, 0.25, 0.30))
      data_for_eval_tbl$score <- if (data_for_eval_tbl$achieved_total_pct >= 70) 3 else if (data_for_eval_tbl$achieved_total_pct >= 30) 2 else 1
      
      # Construcción del Query de Inserción/Actualización (dinámico, no necesita cambios)
      cols_ins <- names(data_for_eval_tbl)
      placeholders <- paste0("$", seq_along(cols_ins), collapse = ", ")
      update_cols <- setdiff(cols_ins, c("id_us","year","semester"))
      update_set <- paste(sprintf("%s=EXCLUDED.%s", update_cols, update_cols), collapse = ", ")
      sql_upsert <- sprintf("INSERT INTO evaluaciones (%s) VALUES (%s) ON CONFLICT (id_us,year,semester) DO UPDATE SET %s", paste(cols_ins, collapse = ", "), placeholders, update_set)
      
      tryCatch(dbExecute(con, sql_upsert, params = unname(data_for_eval_tbl)),
               error = function(e) { if(show_notifs) showNotification(paste("DB Error:", e$message), type="error") })
    }
    # ================================ FIN DE LA MODIFICACIÓN =================================
    
    auto_loaded_data <- reactive({
      req(input$year_idx, input$semester_input_idx)
      
      current_user_r <- current_user_role()
      id_us_for_index <- if (current_user_r == "J4") {
        current_user_id()
      } else {
        req(input$target_j4_idx, message = "Please select a Supplier.")
        as.integer(input$target_j4_idx)
      }
      
      fetch_and_calculate_data(id_us_for_index, input$year_idx, input$semester_input_idx)
    })
    
    df_res_display <- reactive({
      req(auto_loaded_data(), "No evaluation data found for this supplier/period. Please complete an evaluation first.")
      df <- auto_loaded_data()
      df$achieved_pct <- ifelse(df$max_points > 0, (100 * df$points / df$max_points), 0)
      df$achieved_pct <- pmin(df$achieved_pct, 100)
      df
    })
    
    observeEvent(input$btn_save_calc, {
      req(auto_loaded_data())
      id_us <- if (current_user_role() == "J4") current_user_id() else as.integer(input$target_j4_idx)
      save_calculations_to_db(auto_loaded_data(), id_us, input$year_idx, input$semester_input_idx)
      showNotification("Current calculation saved to database!", type="message")
      saved_scores_trigger(saved_scores_trigger() + 1)
    })
    
    observeEvent(input$btn_save_all, {
      showModal(modalDialog(
        title = "Confirm Batch Processing",
        "Are you sure you want to calculate and save the results for ALL suppliers with data in the selected period?",
        footer = tagList(modalButton("Cancel"), actionButton(ns("confirm_save_all"), "Yes, Proceed", class = "btn-success")),
        easyClose = TRUE
      ))
    })
    
    observeEvent(input$confirm_save_all, {
      removeModal()
      year_sel <- input$year_idx
      semester_val <- input$semester_input_idx
      
      j4s_to_process <- tryCatch({
        dbGetQuery(con, "SELECT DISTINCT id_us FROM respuestas WHERE year = $1 AND semester = $2", params = list(year_sel, semester_val))$id_us
      }, error = function(e){ showNotification(paste("DB Error:", e$message), type="error"); integer(0) })
      
      if (length(j4s_to_process) == 0) {
        showNotification("No suppliers with responses found for the selected period.", type="warning"); return()
      }
      
      withProgress(message = 'Saving evaluations...', value = 0, {
        for (i in seq_along(j4s_to_process)) {
          j4_id <- j4s_to_process[i]
          incProgress(1/length(j4s_to_process), detail = paste("Processing supplier", i, "of", length(j4s_to_process)))
          calculated_data <- fetch_and_calculate_data(j4_id, year_sel, semester_val)
          if(!is.null(calculated_data)) {
            save_calculations_to_db(calculated_data, j4_id, year_sel, semester_val, show_notifs = FALSE)
          }
        }
      })
      showNotification(paste("Batch save complete. Processed", length(j4s_to_process), "evaluations."), type="message", duration = 10)
      saved_scores_trigger(saved_scores_trigger() + 1)
    })
    
    output$tbl_section_detail <- renderDT({
      dat_display <- df_res_display()
      rows_list <- lapply(names(sections_map_eval), function(sec_key_map) {
        sec_map <- sections_map_eval[[sec_key_map]]
        sub_item_calcs <- lapply(sec_map$items, function(it_map) {
          data_sub_it <- dat_display %>% filter(num_pregunta %in% it_map$idx)
          pts_sub_it <- sum(data_sub_it$points); max_sub_it <- sum(data_sub_it$max_points)
          ach_sub_it <- if(max_sub_it > 0) (100 * pts_sub_it / max_sub_it) else 0
          list(label = it_map$label, points = pts_sub_it, max = max_sub_it, achieved = min(ach_sub_it, 100), weight = it_map$weight)
        })
        ach_s_weighted <- sum(sapply(sub_item_calcs, function(x) x$achieved * x$weight))
        all_idx_s <- unlist(lapply(sec_map$items, "[[", "idx")); data_s <- dat_display %>% filter(num_pregunta %in% all_idx_s)
        main_r <- data.frame(Item = paste0("<b>", sec_map$name, "</b>"), Points = sum(data_s$points), Maximum = sum(data_s$max_points), Achieved = generate_bar_html(ach_s_weighted))
        sub_r_list <- lapply(sub_item_calcs, function(calc) {
          clean_label <- gsub(" \\(.*\\)", "", calc$label) 
          data.frame(Item = paste0("     ", clean_label), Points = calc$points, Maximum = calc$max, Achieved = generate_bar_html(calc$achieved))
        })
        do.call(rbind, c(list(main_r), sub_r_list))
      })
      df_sec_detail_display <- do.call(rbind, rows_list)
      datatable(df_sec_detail_display, rownames = FALSE, escape = FALSE, extensions = 'Buttons',
                options = list(dom = 'Bfrt', paging = FALSE, buttons = c('copy', 'csv', 'excel'), scrollX = TRUE,
                               rowCallback = JS("function(row, data, index) { if (data[0].includes('<b>')) { $(row).css('font-weight', 'bold'); $(row).css('background-color', '#f2f2f2'); } }")))
    })
    
    output$tbl_detail <- renderDT({
      dat_q_detail <- df_res_display() %>% select(`#` = num_pregunta, Question = pregunta_texto, Points = points, `Achieved (%)` = achieved_pct) %>% mutate(`Achieved (%)` = paste0(sprintf("%.0f", `Achieved (%)`), "%")) 
      datatable(dat_q_detail, rownames = FALSE, filter = 'top', extensions = 'Buttons', options = c(dt_standard_options, list(pageLength = length(preguntas)))) 
    })
    
    metrics_for_radar_calc <- reactive({
      req(df_res_display())
      dat <- df_res_display()
      
      all_items <- list()
      
      # Para la sección A, se calcula un solo porcentaje ponderado como en la tabla de detalle.
      sec_A_conf <- sections_map_eval[['A']]
      weighted_score_A <- sum(sapply(sec_A_conf$items, function(item) {
        item_data <- dat %>% filter(num_pregunta %in% item$idx)
        points_item <- sum(item_data$points, na.rm = TRUE)
        max_points_item <- sum(item_data$max_points, na.rm = TRUE)
        pct_item <- if (max_points_item > 0) (100 * points_item / max_points_item) else 0
        return(min(100, pct_item) * item$weight)
      }))
      all_items <- append(all_items, list(list(label = "A. Policy Commitments", value = weighted_score_A)))
      
      # Para la sección B, se desglosa cada sub-ítem.
      for (item in sections_map_eval[['B']]$items) {
        all_items <- append(all_items, list(list(label = item$label, idx = item$idx)))
      }
      
      # Para la sección C, se usa su único sub-ítem.
      all_items <- append(all_items, list(list(label = sections_map_eval[['C']]$items[[1]]$label, idx = sections_map_eval[['C']]$items[[1]]$idx)))
      
      # Para la sección D, se calcula un solo porcentaje ponderado.
      sec_D_conf <- sections_map_eval[['D']]
      weighted_score_D <- sum(sapply(sec_D_conf$items, function(item) {
        item_data <- dat %>% filter(num_pregunta %in% item$idx)
        points_item <- sum(item_data$points, na.rm = TRUE)
        max_points_item <- sum(item_data$max_points, na.rm = TRUE)
        pct_item <- if (max_points_item > 0) (100 * points_item / max_points_item) else 0
        return(min(100, pct_item) * item$weight)
      }))
      all_items <- append(all_items, list(list(label = "D. Management's capacity", value = weighted_score_D)))
      
      radar_values <- sapply(all_items, function(item) {
        if (!is.null(item$value)) {
          return(item$value)
        }
        item_data <- dat %>% filter(num_pregunta %in% item$idx)
        total_points <- sum(item_data$points, na.rm = TRUE)
        total_max <- sum(item_data$max_points, na.rm = TRUE)
        
        pct <- if (total_max > 0) (100 * total_points / total_max) else 0
        return(min(100, pct))
      })
      
      names(radar_values) <- sapply(all_items, function(item) {
        gsub(" \\(.*\\)", "", item$label) # Elimina texto entre paréntesis
      })
      
      return(radar_values)
    })
    
    output$tbl_metrics <- renderDT({
      metrics_values_numeric <- metrics_for_radar_calc()
      achieved_html <- sapply(metrics_values_numeric, generate_bar_html)
      df_m_summary <- data.frame(Metric = names(metrics_values_numeric), Achieved = achieved_html, stringsAsFactors = FALSE)
      datatable(df_m_summary, rownames = FALSE, filter = 'top', extensions = 'Buttons', escape = FALSE, options = dt_standard_options) 
    })
    
    saved_scores_trigger <- reactiveVal(0)
    
    score_data_reactive <- eventReactive(list(auto_loaded_data(), saved_scores_trigger()), {
      id_us_score <- if (current_user_role() %in% c("J1","Admin","J2","J3")) as.integer(input$target_j4_idx) else current_user_id()
      req(id_us_score, input$year_idx, input$semester_input_idx)
      query_score <- "SELECT score, achieved_total_pct FROM evaluaciones WHERE id_us = $1 AND year = $2 AND semester = $3 LIMIT 1"
      dbGetQuery(con, query_score, params = list(id_us_score, input$year_idx, input$semester_input_idx))
    })
    
    render_score_table <- function() {
      score_data_db <- score_data_reactive()
      achieved_display <- "N/A"; score_value_raw <- NA
      if(nrow(score_data_db) > 0){
        achieved_display <- generate_bar_html(score_data_db$achieved_total_pct[1])
        score_value_raw  <- score_data_db$score[1]
      }
      score_display_html <- if (!is.na(score_value_raw)) {
        color <- if (score_value_raw == 3) "#28a745" else if (score_value_raw == 2) "#ffc107" else "#dc3545"
        sprintf("<div style='background-color:%s; color:white; padding: 10px; border-radius: 5px; text-align:center; font-size: 1.5em; font-weight: bold;'>%s</div>", color, score_value_raw)
      } else { "<div style='background-color:grey; color:white; padding: 10px; border-radius: 5px; text-align:center;'>N/A</div>" }
      df_overall_score <- data.frame(`ACHIEVED (Overall Average)` = achieved_display, SCORE = score_display_html, check.names = FALSE)
      datatable(df_overall_score, rownames = FALSE, filter = 'none', escape = FALSE, options = list(dom = 't', autoWidth = TRUE, columnDefs = list(list(className = 'dt-center', targets = '_all'))))
    }
    
    output$tbl_score_top <- renderDT({ render_score_table() })
    output$tbl_score <- NULL 
    
    output$radar_plotly <- renderPlotly({
      radar_values <- metrics_for_radar_calc()
      categories <- names(radar_values)
      plot_ly(type = 'scatterpolar', r = c(radar_values, radar_values[1]), theta = c(categories, categories[1]), fill = 'toself', mode = 'lines+markers', name = 'Current Evaluation', line = list(color = '#0073C2FF'), marker = list(color = '#0073C2FF', size=8) ) %>%
        layout(polar = list(radialaxis = list(visible = TRUE, range = c(0, 100), angle = 90, tickangle = 90), angularaxis = list(direction = "clockwise", tickfont = list(size = 10))),
               showlegend = TRUE, legend = list(orientation = "h", x = 0.4, y = -0.1), font = list(family = "Arial, sans-serif"), paper_bgcolor='rgba(0,0,0,0)', plot_bgcolor='rgba(0,0,0,0)')
    })
  }) 
}