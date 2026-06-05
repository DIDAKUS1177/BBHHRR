# 1.formulario.R (Versión 7.2 - Carga automática para J1 y corrección showNotification)
# -------------------------
library(shiny)
library(DT)
library(digest)
library(httr)
library(DBI)
library(shinyjs)

formularioUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    # Título del Módulo Estilizado
    wellPanel(class = "module-title-panel",  
              h3(strong("Human Rights Assessment Form")) 
    ),
    uiOutput(ns("main_selector_ui")), 
    hr(),
    fluidRow(
      column(8, uiOutput(ns("pregunta_ui"))),
      column(4, wellPanel(
        h4(uiOutput(ns("right_panel_title_ui"))), 
        uiOutput(ns("right_panel_content_ui"))
      ))
    )
  )
}

formularioServer <- function(id,
                             preguntas, 
                             opciones,  
                             total_preguntas,
                             cloudinary_upload_url,
                             api_key,
                             api_secret,
                             upload_preset = NULL,
                             user_role, # Reactive: user_role()
                             user_id,   # Reactive: user_id()
                             con) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # --- Reactives para Datos ---
    j4_users_list_df <- reactive(dbGetQuery(con, "SELECT id_us, usuario FROM usuarios WHERE rol = 'J4' ORDER BY usuario"))
    
    current_q_idx <- reactiveVal(1) # Índice de la pregunta actual
    current_mode <- reactiveVal("initial") # Modos: j1_evaluar, j4_subir_evidencia, j4_ver_evaluacion
    
    # Para J1 cuando está evaluando (datos que J1 ingresa)
    j1_respuestas_eval <- reactiveValues() 
    j1_incentivos_eval <- reactiveValues() 
    j1_recomendaciones_eval <- reactiveValues() 
    
    # Para J4 cuando sube su evidencia (datos que J4 ingresa)
    j4_comentarios_evid <- reactiveValues() 
    j4_urls_evid <- reactiveValues() 
    
    # Para visualización (datos cargados de la BD)
    db_loaded_j1_respuestas <- reactiveValues()
    db_loaded_j1_incentivos <- reactiveValues()
    db_loaded_j1_recomendaciones <- reactiveValues()
    db_loaded_j4_comentarios <- reactiveValues()
    db_loaded_j4_urls <- reactiveValues()
    
    # Para la DT que muestra la evidencia de J4 a J1
    j4_evidence_for_j1_dt_data <- reactiveVal(data.frame())
    # Para J4 ver la recomendación de J1 del periodo anterior
    j1_recommendation_from_prev_period_for_j4 <- reactiveVal(NULL)
    
    # --- Funciones Auxiliares ---
    `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a) && nzchar(a)) a else b
    
    reset_all_reactive_data <- function() {
      # J1 eval data
      for(i in 1:total_preguntas) {
        j1_respuestas_eval[[paste0("resp_", i)]] <- NULL
        j1_incentivos_eval[[paste0("incent_", i)]] <- FALSE 
        j1_recomendaciones_eval[[paste0("reco_", i)]] <- ""
      }
      # J4 evid data
      for(i in 1:total_preguntas) {
        j4_comentarios_evid[[paste0("coment_j4_", i)]] <- ""
        j4_urls_evid[[paste0("url_j4_", i)]] <- NULL
      }
      # DB loaded data
      for(i in 1:total_preguntas) {
        db_loaded_j1_respuestas[[paste0("resp_", i)]] <- NULL
        db_loaded_j1_incentivos[[paste0("incent_", i)]] <- FALSE
        db_loaded_j1_recomendaciones[[paste0("reco_", i)]] <- ""
        db_loaded_j4_comentarios[[paste0("coment_j4_", i)]] <- ""
        db_loaded_j4_urls[[paste0("url_j4_", i)]] <- NULL
      }
      j4_evidence_for_j1_dt_data(data.frame())
      j1_recommendation_from_prev_period_for_j4(NULL)
      current_q_idx(1)
    }
    
    # --- UI: Selectores Principales ---
    output$main_selector_ui <- renderUI({
      rol <- user_role()
      year_choices <- as.character(2020:2030)
      current_year <- format(Sys.Date(), "%Y")
      semester_choices <- c("S1", "S2")
      
      if (rol == "J1") {
        tagList(
          h4("J1 - Evaluator Mode"), 
          fluidRow(
            column(4, selectInput(ns("j1_target_j4_eval"), "Select J4 (Supplier) to Evaluate:", 
                                  choices = setNames(j4_users_list_df()$id_us, j4_users_list_df()$usuario))),
            column(4, selectInput(ns("j1_year_eval"), "Year of Evaluation:", 
                                  choices = year_choices, selected = current_year)),
            column(4, selectInput(ns("j1_semester_eval"), "Semester of Evaluation:", 
                                  choices = semester_choices))
          )
          # Botón de carga explícita eliminado para J1
        )
      } else if (rol == "J4") {
        tagList(
          h4(paste("J4 - Supplier Form:", dbGetQuery(con, sprintf("SELECT usuario FROM usuarios WHERE id_us = %d", user_id()))$usuario)), 
          fluidRow(
            column(4, selectInput(ns("j4_mode_selection"), "Select Action:",
                                  choices = c("Submit/Update My Evidence" = "j4_subir_evidencia", 
                                              "View My Evaluation by J1" = "j4_ver_evaluacion"))),
            column(4, selectInput(ns("j4_year_selection"), "Target Year:", 
                                  choices = year_choices, selected = current_year)),
            column(4, selectInput(ns("j4_semester_selection"), "Target Semester:", 
                                  choices = semester_choices))
          ),
          actionButton(ns("j4_load_relevant_data"), "Load Data / Start", class = "btn-primary", style="margin-top: 10px;")
        )
      }
    })
    
    # --- Observadores para Cargar Datos según Modo y Selección ---
    # J1: Cargar datos automáticamente al cambiar selección
    observe({
      req(user_role() == "J1",
          input$j1_target_j4_eval, input$j1_year_eval, input$j1_semester_eval,
          nzchar(input$j1_target_j4_eval), nzchar(input$j1_year_eval), nzchar(input$j1_semester_eval)
      )
      
      target_j4_char <- input$j1_target_j4_eval
      j4_id <- tryCatch(as.integer(target_j4_char), warning = function(w) NA_integer_, error = function(e) NA_integer_)
      
      if (is.na(j4_id) || length(j4_id) != 1) {
        showNotification("J4 (Supplier) ID is not a valid integer. Please check selection.", type="error", duration = 7)
        return()
      }
      
      eval_year <- input$j1_year_eval
      eval_semester <- input$j1_semester_eval
      
      # Este observe se activa cuando cambian los inputs de J1.
      # Se establece el modo y se cargan los datos.
      current_mode("j1_evaluar") # Establecer modo para J1
      reset_all_reactive_data()
      
      # 1. Cargar evidencia subida por J4 para este periodo
      query_evid_j4 <- sprintf("SELECT pregunta_num, comentario, url_evidencia, fecha_carga 
                                FROM evidencias 
                                WHERE id_us = %d AND year = '%s' AND semester = '%s'",
                               j4_id, eval_year, eval_semester)
      evid_data_j4 <- dbGetQuery(con, query_evid_j4)
      
      if (nrow(evid_data_j4) > 0) {
        for(r in 1:nrow(evid_data_j4)) {
          pn <- evid_data_j4$pregunta_num[r]
          db_loaded_j4_comentarios[[paste0("coment_j4_", pn)]] <- evid_data_j4$comentario[r]
          db_loaded_j4_urls[[paste0("url_j4_", pn)]] <- evid_data_j4$url_evidencia[r]
        }
        j4_evidence_for_j1_dt_data(evid_data_j4[, c("pregunta_num", "comentario", "url_evidencia", "fecha_carga")])
      } else {
        j4_evidence_for_j1_dt_data(data.frame(pregunta_num=integer(), comentario=character(), url_evidencia=character(), fecha_carga=as.POSIXct(character()), stringsAsFactors=FALSE)) 
        showNotification(paste("No evidence found from J4 (ID:", j4_id, ") for", eval_year, eval_semester, ". J1 can proceed with evaluation based on other information."), type="message", duration=7)
      }
      
      # 2. Cargar evaluación previa de J1 para este J4/periodo (si J1 va a editar)
      p_cols <- paste0("p", 1:total_preguntas, collapse=", ")
      p_incent_cols <- paste0("p", 1:total_preguntas, "_incentivo", collapse=", ")
      p_reco_cols <- paste0("p", 1:total_preguntas, "_recomendacion", collapse=", ")
      
      query_resp_j1_actual <- sprintf(
        "SELECT %s, %s, %s 
         FROM respuestas 
         WHERE id_us = %d AND year = '%s' AND semester = '%s' AND id_j1_evaluador = %d LIMIT 1",
        p_cols, p_incent_cols, p_reco_cols,
        j4_id, eval_year, eval_semester, user_id() 
      )
      
      resp_data_j1 <- tryCatch(dbGetQuery(con, query_resp_j1_actual), error = function(e) {
        showNotification(paste("Error fetching J1 evaluation data:", e$message), type="error", duration=7)
        NULL
      })
      
      if (!is.null(resp_data_j1) && nrow(resp_data_j1) > 0) {
        for(i in 1:total_preguntas) {
          j1_respuestas_eval[[paste0("resp_", i)]] <- resp_data_j1[[paste0("p", i)]][1]
          incent_col_name <- paste0("p", i, "_incentivo")
          if (incent_col_name %in% names(resp_data_j1)) {
            j1_incentivos_eval[[paste0("incent_", i)]] <- resp_data_j1[[incent_col_name]][1] %||% FALSE
          } else {
            j1_incentivos_eval[[paste0("incent_", i)]] <- FALSE 
          }
          
          reco_col_name <- paste0("p", i, "_recomendacion")
          if (reco_col_name %in% names(resp_data_j1)) {
            j1_recomendaciones_eval[[paste0("reco_", i)]] <- resp_data_j1[[reco_col_name]][1] %||% ""
          } else {
            j1_recomendaciones_eval[[paste0("reco_", i)]] <- "" 
          }
        }
        showNotification("Loaded existing evaluation by you for this J4/period. You can now edit it.", type="message")
      } else {
        showNotification("Starting a new evaluation for this J4/period.", type="message")
      }
      current_q_idx(1) # Reset to first question after loading
    })
    
    
    # J4: Cargar datos con botón
    observeEvent(input$j4_load_relevant_data, {
      req(user_role() == "J4", input$j4_mode_selection, input$j4_year_selection, input$j4_semester_selection)
      
      current_mode(input$j4_mode_selection)
      reset_all_reactive_data()
      
      j4_id <- user_id() 
      target_year <- input$j4_year_selection
      target_semester <- input$j4_semester_selection
      
      if (input$j4_mode_selection == "j4_subir_evidencia") {
        query_my_evid <- sprintf("SELECT pregunta_num, comentario, url_evidencia 
                                  FROM evidencias 
                                  WHERE id_us = %d AND year = '%s' AND semester = '%s'",
                                 j4_id, target_year, target_semester)
        my_evid_data <- dbGetQuery(con, query_my_evid)
        if (nrow(my_evid_data) > 0) {
          for(r in 1:nrow(my_evid_data)) {
            pn <- my_evid_data$pregunta_num[r]
            j4_comentarios_evid[[paste0("coment_j4_", pn)]] <- my_evid_data$comentario[r]
            j4_urls_evid[[paste0("url_j4_", pn)]] <- my_evid_data$url_evidencia[r]
          }
        }
        
        prev_year <- target_year
        prev_semester <- target_semester
        if (target_semester == "S1") {
          prev_year <- as.character(as.integer(target_year) - 1)
          prev_semester <- "S2"
        } else { 
          prev_semester <- "S1"
        }
        
        p_reco_cols_prev <- paste0("p", 1:total_preguntas, "_recomendacion", collapse=", ")
        query_j1_prev_eval <- sprintf(
          "SELECT %s FROM respuestas WHERE id_us = %d AND year = '%s' AND semester = '%s' ORDER BY fecha_evaluacion DESC LIMIT 1", 
          p_reco_cols_prev, 
          j4_id, prev_year, prev_semester
        )
        j1_prev_eval_data <- tryCatch(dbGetQuery(con, query_j1_prev_eval), error = function(e) NULL)
        if (!is.null(j1_prev_eval_data) && nrow(j1_prev_eval_data) > 0) {
          for(i in 1:total_preguntas) {
            reco_col_name_prev <- paste0("p",i,"_recomendacion")
            if (reco_col_name_prev %in% names(j1_prev_eval_data)) {
              db_loaded_j1_recomendaciones[[paste0("reco_prev_", i)]] <- j1_prev_eval_data[[reco_col_name_prev]][1] %||% ""
            } else {
              db_loaded_j1_recomendaciones[[paste0("reco_prev_", i)]] <- ""
            }
          }
          j1_recommendation_from_prev_period_for_j4("Loaded") 
        } else {
          j1_recommendation_from_prev_period_for_j4(NULL)
        }
        showNotification(paste("Ready to submit/update evidence for", target_year, target_semester, ". Previous J1 recommendations (if any) are shown."), type="message")
        
      } else if (input$j4_mode_selection == "j4_ver_evaluacion") {
        p_cols <- paste0("p", 1:total_preguntas, collapse=", ")
        p_incent_cols <- paste0("p", 1:total_preguntas, "_incentivo", collapse=", ")
        p_reco_cols <- paste0("p", 1:total_preguntas, "_recomendacion", collapse=", ")
        
        query_resp_j1_view <- sprintf(
          "SELECT %s, %s, %s 
           FROM respuestas 
           WHERE id_us = %d AND year = '%s' AND semester = '%s' ORDER BY fecha_evaluacion DESC LIMIT 1", 
          p_cols, p_incent_cols, p_reco_cols,
          j4_id, target_year, target_semester
        )
        resp_data_j1_view <- tryCatch(dbGetQuery(con, query_resp_j1_view), error=function(e)NULL)
        if (!is.null(resp_data_j1_view) && nrow(resp_data_j1_view) > 0) {
          for(i in 1:total_preguntas) {
            db_loaded_j1_respuestas[[paste0("resp_", i)]] <- resp_data_j1_view[[paste0("p", i)]][1]
            incent_col_name_view <- paste0("p", i, "_incentivo")
            if(incent_col_name_view %in% names(resp_data_j1_view)) {
              db_loaded_j1_incentivos[[paste0("incent_", i)]] <- resp_data_j1_view[[incent_col_name_view]][1] %||% FALSE
            } else {
              db_loaded_j1_incentivos[[paste0("incent_", i)]] <- FALSE
            }
            reco_col_name_view <- paste0("p", i, "_recomendacion")
            if(reco_col_name_view %in% names(resp_data_j1_view)) {
              db_loaded_j1_recomendaciones[[paste0("reco_", i)]] <- resp_data_j1_view[[reco_col_name_view]][1] %||% ""
            } else {
              db_loaded_j1_recomendaciones[[paste0("reco_", i)]] <- ""
            }
          }
        } else {
          showNotification(paste("No J1 evaluation found for you for", target_year, target_semester), type="warning")
        }
        
        query_evid_j4_view <- sprintf("SELECT pregunta_num, comentario, url_evidencia 
                                  FROM evidencias 
                                  WHERE id_us = %d AND year = '%s' AND semester = '%s'",
                                      j4_id, target_year, target_semester)
        evid_data_j4_view <- dbGetQuery(con, query_evid_j4_view)
        if (nrow(evid_data_j4_view) > 0) {
          for(r in 1:nrow(evid_data_j4_view)) {
            pn <- evid_data_j4_view$pregunta_num[r]
            db_loaded_j4_comentarios[[paste0("coment_j4_", pn)]] <- evid_data_j4_view$comentario[r]
            db_loaded_j4_urls[[paste0("url_j4_", pn)]] <- evid_data_j4_view$url_evidencia[r]
          }
        }
        showNotification(paste("Displaying J1 evaluation and your submitted evidence for", target_year, target_semester, "(Read-Only)."), type="message")
      }
      current_q_idx(1)
    })
    
    # --- UI: Panel Derecho (Título e Instrucciones/Contenido) ---
    output$right_panel_title_ui <- renderUI({
      mode <- current_mode()
      if (mode == "j1_evaluar") {
        "J4's Evidence for Current Question"
      } else if (mode == "j4_subir_evidencia") {
        "Instructions & Your Current Evidence"
      } else if (mode == "j4_ver_evaluacion") {
        "Your Submitted Evidence Details"
      } else {
        "Instructions"
      }
    })
    
    output$right_panel_content_ui <- renderUI({
      mode <- current_mode()
      q_idx <- current_q_idx()
      
      if (mode == "j1_evaluar") {
        tagList(
          p(tags$small(paste0("Showing evidence from J4 (ID: ", input$j1_target_j4_eval %||% "N/A", ") for ", input$j1_year_eval %||% "N/A", " ", input$j1_semester_eval %||% "N/A", "."))),
          DTOutput(ns("j4_evidence_dt_for_j1_q")), 
          hr(),
          h5("General Instructions (J1)"),
          tags$ul(
            tags$li("Review J4's comment and evidence for the current question."),
            tags$li("Select the option that best reflects J4's compliance."),
            tags$li("Optionally, apply an incentive (+10 pts)."),
            tags$li("Provide a specific recommendation for J4 regarding this question."),
            tags$li("Navigate using Previous/Next. Click 'Finalize Evaluation' when all questions are done.")
          )
        )
      } else if (mode == "j4_subir_evidencia") {
        url_evid_j4 <- j4_urls_evid[[paste0("url_j4_", q_idx)]]
        tagList(
          h5("Instructions (J4 - Submit Evidence)"),
          tags$ul(
            tags$li("Review J1's recommendation from the previous period (if available) below the question."),
            tags$li("Enter your comment detailing progress or current status for this question."),
            tags$li("Upload a single evidence file (.pdf, .jpg, .png, .doc, .xls)."),
            tags$li("Click 'Save/Upload My Evidence for This Question' to save your comment and upload the file."),
            tags$li("Navigate using Previous/Next.")
          ),
          hr(),
          h5("Your Current Evidence for This Question:"),
          if (!is.null(url_evid_j4) && nzchar(url_evid_j4)) {
            tags$a(href=url_evid_j4, target="_blank", paste("View Uploaded File for Q", q_idx))
          } else {
            tags$p(paste("No evidence uploaded by you for Q", q_idx, "for the selected period yet."))
          }
        )
      } else if (mode == "j4_ver_evaluacion") {
        url_evid_j4_view <- db_loaded_j4_urls[[paste0("url_j4_", q_idx)]]
        coment_j4_view <- db_loaded_j4_comentarios[[paste0("coment_j4_", q_idx)]] %||% "N/A"
        tagList(
          h5("Instructions (J4 - View Evaluation)"),
          tags$ul(
            tags$li("This page displays the evaluation J1 performed for you for the selected period."),
            tags$li("All fields are read-only."),
            tags$li("Your submitted comment and evidence for this question are shown below.")
          ),
          hr(),
          h5("Your Submitted Evidence for This Question:"),
          p(tags$strong("Your Comment:"), br(), coment_j4_view),
          if (!is.null(url_evid_j4_view) && nzchar(url_evid_j4_view)) {
            tags$a(href=url_evid_j4_view, target="_blank", paste("View Your Uploaded File for Q", q_idx))
          } else {
            tags$p("No evidence file was uploaded by you for Q", q_idx, "for this period.")
          }
        )
      } else { 
        tags$p("Please select an action and load data to begin.")
      }
    })
    
    output$j4_evidence_dt_for_j1_q <- renderDT({
      req(current_mode() == "j1_evaluar")
      q_idx <- current_q_idx()
      
      df_full <- j4_evidence_for_j1_dt_data()
      req(is.data.frame(df_full), "pregunta_num" %in% names(df_full))
      
      df_q <- df_full[df_full$pregunta_num == q_idx, c("comentario", "url_evidencia", "fecha_carga"), drop = FALSE]
      
      if (nrow(df_q) > 0) {
        if("url_evidencia" %in% names(df_q) && !is.na(df_q$url_evidencia[1]) && nzchar(df_q$url_evidencia[1])){
          df_q$LinkEvidencia <- paste0("<a href='", df_q$url_evidencia[1], "' target='_blank'>View File</a>")
        } else {
          df_q$LinkEvidencia <- "No file"
        }
        cols_to_show <- c("comentario", "LinkEvidencia")
        if ("fecha_carga" %in% names(df_q)) {
          # Ensure fecha_carga is POSIXct before formatting
          if (inherits(df_q$fecha_carga, "POSIXct")) {
            df_q$fecha_carga_display <- format(df_q$fecha_carga, "%Y-%m-%d %H:%M")
          } else {
            df_q$fecha_carga_display <- as.character(df_q$fecha_carga) # Fallback
          }
          cols_to_show <- c(cols_to_show, "fecha_carga_display")
          colnames_display <- c("J4 Comment", "J4 Evidence", "Upload Date")
        } else {
          colnames_display <- c("J4 Comment", "J4 Evidence")
        }
        
        datatable(df_q[, cols_to_show, drop = FALSE],
                  options = list(dom = 't', searching = FALSE, paging = FALSE),
                  rownames = FALSE,
                  escape = FALSE, 
                  colnames = colnames_display
        )
      } else {
        datatable(data.frame(Message="No evidence submitted by J4 for this question/period.", stringsAsFactors = FALSE),
                  options = list(dom = 't', searching = FALSE, paging = FALSE), rownames = FALSE)
      }
    }, server = FALSE)
    
    
    output$pregunta_ui <- renderUI({
      q_idx <- current_q_idx()
      mode <- current_mode()
      rol <- user_role()
      
      if (mode == "initial") return(wellPanel(p("Please select your role, action, and relevant period then click 'Load Data / Start'.")))
      
      is_j1_eval_mode <- (rol == "J1" && mode == "j1_evaluar")
      is_j4_subir_mode <- (rol == "J4" && mode == "j4_subir_evidencia")
      is_readonly_mode <- (rol == "J4" && mode == "j4_ver_evaluacion")
      
      current_resp_j1 <- if(is_j1_eval_mode) j1_respuestas_eval[[paste0("resp_", q_idx)]] else db_loaded_j1_respuestas[[paste0("resp_", q_idx)]]
      current_incent_j1 <- if(is_j1_eval_mode) j1_incentivos_eval[[paste0("incent_", q_idx)]] else db_loaded_j1_incentivos[[paste0("incent_", q_idx)]]
      current_reco_j1 <- if(is_j1_eval_mode) j1_recomendaciones_eval[[paste0("reco_", q_idx)]] else db_loaded_j1_recomendaciones[[paste0("reco_", q_idx)]]
      current_coment_j4 <- if(is_j4_subir_mode) j4_comentarios_evid[[paste0("coment_j4_", q_idx)]] else db_loaded_j4_comentarios[[paste0("coment_j4_", q_idx)]]
      j1_reco_prev_for_j4_ui <- if(is_j4_subir_mode) db_loaded_j1_recomendaciones[[paste0("reco_prev_", q_idx)]] else NULL
      
      opciones_display_choices <- setNames(opciones[[q_idx]]$etiqueta, 
                                           paste0(opciones[[q_idx]]$etiqueta, " ", opciones[[q_idx]]$texto, " (", opciones[[q_idx]]$valor, "%)"))
      
      tagList(
        wellPanel(
          h4(sprintf("Question %d/%d: %s", q_idx, total_preguntas, preguntas[q_idx])),
          
          if (is_j4_subir_mode && !is.null(j1_reco_prev_for_j4_ui) && nzchar(j1_reco_prev_for_j4_ui)) {
            wellPanel(style="background-color: #e9ecef; border-left: 5px solid #17a2b8;",
                      h5("J1's Recommendation (Previous Period):"),
                      p(j1_reco_prev_for_j4_ui)
            )
          },
          hr(),
          
          h5("Select Option:"),
          radioButtons(ns(paste0("resp_q_", q_idx)), label = NULL,
                       choices = opciones_display_choices,
                       selected = current_resp_j1 %||% character(0)
          ),
          if(!is_j1_eval_mode) { shinyjs::disable(paste0("resp_q_", q_idx)) },
          
          if(is_j1_eval_mode || (is_readonly_mode && (current_incent_j1 %||% FALSE))) {
            checkboxInput(ns(paste0("incent_q_", q_idx)), "Apply Incentive (+10 pts)", 
                          value = current_incent_j1 %||% FALSE)
          },
          if(!is_j1_eval_mode) { shinyjs::disable(paste0("incent_q_", q_idx)) },
          
          if(is_j1_eval_mode || (is_readonly_mode && nzchar(current_reco_j1 %||% ""))) {
            hr()
            h5("J1's Recommendation for J4 (Current Period):")
            textAreaInput(ns(paste0("reco_q_", q_idx)), label = NULL, 
                          value = current_reco_j1 %||% "", rows = 3)
          },
          if(!is_j1_eval_mode) { shinyjs::disable(paste0("reco_q_", q_idx)) },
          
          if(is_j4_subir_mode || (is_readonly_mode && (!is.null(current_coment_j4) && nzchar(current_coment_j4)) ) ) { 
            hr()
            h5("J4's Comment (Your comment for this period):")
            textAreaInput(ns(paste0("coment_j4_q_", q_idx)), label = NULL, 
                          value = current_coment_j4 %||% "", rows = 3)
            if(!is_j4_subir_mode) { shinyjs::disable(paste0("coment_j4_q_", q_idx)) }
            
            if(is_j4_subir_mode){ 
              h5("J4's Evidence File (Your evidence file for this period):")
              fileInput(ns(paste0("file_j4_q_", q_idx)), label = NULL)
            }
          },
          
          hr(),
          fluidRow(
            column(3, actionButton(ns("btn_prev_q"), "Previous", class = "btn-secondary", style = if (q_idx == 1) "visibility:hidden;" else NULL)),
            column(3, 
                   if(is_j4_subir_mode) {
                     actionButton(ns("btn_save_j4_evidence_current_q"), "Save/Upload My Evidence for This Q", class = "btn-success")
                   }
            ),
            column(3, 
                   if (is_j1_eval_mode && q_idx == total_preguntas) {
                     actionButton(ns("btn_finish_j1_evaluation"), "Finalize J1 Evaluation", class = "btn-danger")
                   }
            ),
            column(3, if (q_idx < total_preguntas) {
              actionButton(ns("btn_next_q"), "Next", class = "btn-info")
            }
            )
          )
        ) 
      ) 
    }) 
    
    observe({ 
      req(current_mode() == "j1_evaluar")
      q_idx <- current_q_idx()
      j1_respuestas_eval[[paste0("resp_", q_idx)]] <- input[[paste0("resp_q_", q_idx)]]
      j1_incentivos_eval[[paste0("incent_", q_idx)]] <- input[[paste0("incent_q_", q_idx)]] %||% FALSE
      j1_recomendaciones_eval[[paste0("reco_", q_idx)]] <- input[[paste0("reco_q_", q_idx)]] %||% ""
    })
    observe({ 
      req(current_mode() == "j4_subir_evidencia")
      q_idx <- current_q_idx()
      j4_comentarios_evid[[paste0("coment_j4_", q_idx)]] <- input[[paste0("coment_j4_q_", q_idx)]] %||% ""
    })
    
    observeEvent(input$btn_prev_q, { if (current_q_idx() > 1) current_q_idx(current_q_idx() - 1) })
    observeEvent(input$btn_next_q, { if (current_q_idx() < total_preguntas) current_q_idx(current_q_idx() + 1) })
    
    observeEvent(input$btn_save_j4_evidence_current_q, {
      req(current_mode() == "j4_subir_evidencia", user_id(), input$j4_year_selection, input$j4_semester_selection)
      q_idx <- current_q_idx()
      
      j4_id_save <- user_id()
      year_save <- input$j4_year_selection
      semester_save <- input$j4_semester_selection
      comentario_j4_save <- j4_comentarios_evid[[paste0("coment_j4_", q_idx)]] %||% ""
      
      file_data_j4 <- input[[paste0("file_j4_q_", q_idx)]]
      url_evidencia_j4_save <- j4_urls_evid[[paste0("url_j4_", q_idx)]] 
      
      if (!is.null(file_data_j4)) { 
        ts <- as.integer(Sys.time())
        sig <- digest(paste0("timestamp=", ts, api_secret), algo = "sha1", serialize = FALSE)
        body_list <- list(file = upload_file(file_data_j4$datapath), api_key = api_key, timestamp = ts, signature = sig)
        if (!is.null(upload_preset)) body_list$upload_preset <- upload_preset
        
        res <- POST(cloudinary_upload_url, body = body_list, encode = "multipart")
        if (!status_code(res) %in% c(200, 201)) {
          showNotification("Error uploading file to Cloudinary for J4.", type = "error"); return()
        }
        url_evidencia_j4_save <- content(res)$secure_url
        j4_urls_evid[[paste0("url_j4_", q_idx)]] <- url_evidencia_j4_save 
      }
      
      sql_upsert_evid_j4 <- sprintf(
        "INSERT INTO evidencias (id_us, year, semester, pregunta_num, comentario, url_evidencia, fecha_carga)
         VALUES (%d, '%s', '%s', %d, $1, $2, CURRENT_TIMESTAMP)
         ON CONFLICT (id_us, year, semester, pregunta_num)
         DO UPDATE SET comentario = EXCLUDED.comentario, url_evidencia = EXCLUDED.url_evidencia, fecha_carga = CURRENT_TIMESTAMP;",
        j4_id_save, year_save, semester_save, q_idx
      )
      tryCatch({
        dbExecute(con, sql_upsert_evid_j4, params = list(comentario_j4_save, url_evidencia_j4_save %||% NA_character_))
        showNotification(paste("J4 Evidence for Q", q_idx, "saved for", year_save, semester_save), type = "message", duration=3)
      }, error = function(e) {
        showNotification(paste("Error saving J4 evidence for Q", q_idx, ":", e$message), type = "error")
      })
    })
    
    observeEvent(input$btn_finish_j1_evaluation, {
      req(current_mode() == "j1_evaluar", user_role() == "J1")
      req(input$j1_target_j4_eval, input$j1_year_eval, input$j1_semester_eval,
          message = "Please select J4, Year, and Semester for the evaluation.")
      
      missing_resp_qs <- c()
      for(i in 1:total_preguntas){
        if(is.null(j1_respuestas_eval[[paste0("resp_", i)]]) || !nzchar(j1_respuestas_eval[[paste0("resp_", i)]])) { 
          missing_resp_qs <- c(missing_resp_qs, i)
        }
      }
      if (length(missing_resp_qs) > 0) {
        showNotification(sprintf("J1 Evaluation responses missing for questions: %s", paste(missing_resp_qs, collapse = ", ")), type = "error"); return()
      }
      
      j4_id_finish <- as.integer(input$j1_target_j4_eval)
      year_finish <- input$j1_year_eval
      semester_finish <- input$j1_semester_eval
      j1_evaluator_id_finish <- user_id() 
      
      dbBegin(con)
      tryCatch({
        cols_p_names <- paste0("p", 1:total_preguntas)
        cols_incent_names <- paste0("p", 1:total_preguntas, "_incentivo")
        cols_reco_names <- paste0("p", 1:total_preguntas, "_recomendacion")
        
        all_db_cols <- c("id_us", "year", "semester", "id_j1_evaluador", "fecha_evaluacion", 
                         cols_p_names, cols_incent_names, cols_reco_names)
        
        vals_p_finish <- sapply(1:total_preguntas, function(i) j1_respuestas_eval[[paste0("resp_", i)]])
        vals_incent_finish <- sapply(1:total_preguntas, function(i) j1_incentivos_eval[[paste0("incent_", i)]] %||% FALSE)
        vals_reco_finish <- sapply(1:total_preguntas, function(i) j1_recomendaciones_eval[[paste0("reco_", i)]] %||% "")
        
        params_for_resp_upsert <- c(
          list(j4_id_finish, year_finish, semester_finish, j1_evaluator_id_finish, Sys.time()), 
          as.list(vals_p_finish),
          as.list(vals_incent_finish),
          as.list(vals_reco_finish)
        )
        
        set_clause_parts <- c(
          "id_j1_evaluador = EXCLUDED.id_j1_evaluador", 
          "fecha_evaluacion = EXCLUDED.fecha_evaluacion",
          sapply(cols_p_names, function(col) paste0(col, " = EXCLUDED.", col)),
          sapply(cols_incent_names, function(col) paste0(col, " = EXCLUDED.", col)),
          sapply(cols_reco_names, function(col) paste0(col, " = EXCLUDED.", col))
        )
        set_clause <- paste(set_clause_parts, collapse = ", ")
        
        placeholders_sql <- paste0("$", 1:length(all_db_cols), collapse = ", ")
        
        sql_resp_upsert <- sprintf(
          "INSERT INTO respuestas (%s) VALUES (%s)
           ON CONFLICT (id_us, year, semester, id_j1_evaluador) DO UPDATE SET %s;", 
          paste(all_db_cols, collapse=", "),
          placeholders_sql, 
          set_clause
        )
        
        dbExecute(con, sql_resp_upsert, params = params_for_resp_upsert)
        
        dbCommit(con)
        showNotification("J1 Evaluation saved successfully!", type = "message")
        reset_all_reactive_data() 
        current_mode("initial") 
      }, error = function(e) {
        dbRollback(con)
        showNotification(paste("Error saving J1 evaluation:", e$message), type = "error")
      })
    })
    
  }) 
}
