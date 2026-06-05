# =================================================================================
# 2.formulario_J4.R (Versión 1.3 - UI Corregida y Mejorada)
#
# - Se corrige un error que mostraba la evidencia duplicada en el panel del evaluador.
# - Se mejora la visualización de resultados: ahora se muestran todas las opciones
#   posibles y se resalta la que fue seleccionada por el evaluador.
# =================================================================================
library(shiny)
library(DBI)
library(shinyjs)
library(dplyr)
# library(googleCloudStorageR)

# =================================================================================
# Interfaz de Usuario (UI) para el Proveedor (J4) - SIN CAMBIOS
# =================================================================================
formulario_J4_UI <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    wellPanel(class = "module-title-panel", h3(strong("Human Rights Due Diligence Matry Assesment - Supplier"))),
    wellPanel(
      h4("Welcome to Your Supplier Portal"),
      p("This portal allows you to view your evaluation results and submit supporting evidence."),
      tags$ol(
        tags$li("Use the 'Evaluation Period' section to select the year and semester you wish to review."),
        tags$li("Click 'Load Period' to see the assessment results provided by our evaluation team."),
        tags$li("For each question, you can upload your evidence (comments and files) in the 'Your Evidence' section."),
        tags$li("You can check the 'Compare with a past period' box to analyze your historical performance.")
      )
    ),
    wellPanel(
      h4("1. Evaluation Period"),
      fluidRow(
        column(4, uiOutput(ns("selector_anio_ui"))),
        column(4, uiOutput(ns("selector_semestre_ui"))),
        column(4, actionButton(ns("btn_cargar_periodo"), "Load Period", class="btn-primary", icon=icon("download"), style="margin-top:25px;"))
      )
    ),
    hr(),
    h4("2. Evaluation Details"),
    checkboxInput(ns("chk_comparar"), "Compare with a past period", value = FALSE),
    uiOutput(ns("main_content_area"))
  )
}

# =================================================================================
# Lógica del Servidor (Server) para el Proveedor (J4) - MODIFICADA
# =================================================================================
formulario_J4_Server <- function(id, preguntas, opciones, total_preguntas, user_id, con, gcs_bucket_name) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a) && nzchar(trimws(as.character(a)))) a else b
    
    estado <- reactiveValues(
      data_is_loaded = FALSE,
      evaluacion_cargada = NULL,
      evidencia_cargada = NULL,
      evaluacion_pasada = NULL,
      evidencia_pasada = NULL
    )
    
    observe({
      req(user_id())
      query_anios <- "SELECT DISTINCT year FROM respuestas WHERE id_us = $1 ORDER BY year DESC"
      anios_db <- dbGetQuery(con, query_anios, params = list(user_id()))$year
      anio_actual <- format(Sys.Date(), "%Y")
      todos_anios <- sort(unique(c(anio_actual, anios_db)), decreasing = TRUE)
      
      output$selector_anio_ui <- renderUI({
        selectInput(ns("selector_anio"), "Year:", choices = todos_anios, selected = anio_actual)
      })
      output$selector_semestre_ui <- renderUI({
        selectInput(ns("selector_semestre"), "Semester:", choices = c("S1", "S2"))
      })
    })
    
    observeEvent(input$btn_cargar_periodo, {
      req(user_id(), input$selector_anio, input$selector_semestre)
      id_prov <- user_id()
      anio_eval <- input$selector_anio
      sem_eval <- input$selector_semestre
      
      query_eval <- "SELECT * FROM respuestas WHERE id_us = $1 AND year = $2 AND semester = $3 LIMIT 1"
      estado$evaluacion_cargada <- dbGetQuery(con, query_eval, params = list(id_prov, anio_eval, sem_eval))
      
      query_evid <- "SELECT * FROM evidencias WHERE id_us = $1 AND year = $2 AND semester = $3"
      estado$evidencia_cargada <- dbGetQuery(con, query_evid, params = list(id_prov, anio_eval, sem_eval))
      
      estado$data_is_loaded <- TRUE
      estado$evaluacion_pasada <- NULL
      estado$evidencia_pasada <- NULL
      
      showNotification("Evaluation period loaded.", type="message")
    })
    
    observeEvent(input$btn_cargar_pasado, {
      req(user_id(), input$selector_periodo_pasado)
      periodo <- strsplit(input$selector_periodo_pasado, " ")[[1]]
      anio_pasado <- periodo[1]
      sem_pasado <- periodo[2]
      
      query_eval <- "SELECT * FROM respuestas WHERE id_us = $1 AND year = $2 AND semester = $3 LIMIT 1"
      estado$evaluacion_pasada <- dbGetQuery(con, query_eval, params = list(user_id(), anio_pasado, sem_pasado))
      
      query_evid <- "SELECT * FROM evidencias WHERE id_us = $1 AND year = $2 AND semester = $3"
      estado$evidencia_pasada <- dbGetQuery(con, query_evid, params = list(user_id(), anio_pasado, sem_pasado))
      
      showNotification("Past evaluation data loaded for comparison.", type="message")
    })
    
    output$main_content_area <- renderUI({
      if (!estado$data_is_loaded) {
        return(wellPanel(p(class="text-center", "Please select a period and click 'Load Period' to begin.")))
      }
      
      if (input$chk_comparar) {
        periodos_pasados <- dbGetQuery(con,
                                       "SELECT DISTINCT year, semester FROM respuestas WHERE id_us = $1 ORDER BY year DESC, semester DESC",
                                       params = list(user_id()))
        choices_periodos <- if(nrow(periodos_pasados) > 0) {
          apply(periodos_pasados, 1, paste, collapse = " ")
        } else { character(0) }
        
        controles_comparacion_ui <- wellPanel(
          h5(strong("Comparison Inspector")),
          if (length(choices_periodos) > 0) {
            tagList(
              selectInput(ns("selector_periodo_pasado"), "Select Past Period to Compare:", choices = choices_periodos),
              actionButton(ns("btn_cargar_pasado"), "Load Past Data", class = "btn-info")
            )
          } else { p("No past evaluations found to compare with.") }
        )
        
        if (is.null(estado$evaluacion_pasada)) {
          return(controles_comparacion_ui)
        }
        
        lista_preguntas_alineadas_ui <- lapply(1:total_preguntas, function(i) {
          ui_pasada <- ui_builder_readonly(i, estado$evaluacion_pasada, "(Comparison Period)")
          ui_actual_readonly <- ui_builder_readonly(i, estado$evaluacion_cargada, "(Selected Period)")
          ui_actual_active <- ui_builder_active(i, estado$evidencia_cargada)
          
          fluidRow(
            column(6, wellPanel(
              h5(strong(sprintf("Question %d: %s", i, preguntas[i]))), hr(), ui_pasada
            )),
            column(6, wellPanel(
              h5(strong(sprintf("Question %d: %s", i, preguntas[i]))), hr(),
              # Panel derecho ahora tiene 2 secciones: resultados y carga
              ui_actual_readonly,
              hr(),
              ui_actual_active
            ))
          )
        })
        
        tagList(controles_comparacion_ui, hr(), lista_preguntas_alineadas_ui)
        
      } else {
        lapply(1:total_preguntas, function(i) {
          wellPanel(
            h5(strong(sprintf("Question %d: %s", i, preguntas[i]))),
            hr(),
            fluidRow(
              column(6, ui_builder_readonly(i, estado$evaluacion_cargada, "")),
              column(6, ui_builder_active(i, estado$evidencia_cargada))
            )
          )
        })
      }
    })
    
    # --- UI Builders para no repetir código ---
    
    ### INICIO DE LA MODIFICACIÓN ###
    # Builder para la vista de solo lectura (Evaluador)
    ui_builder_readonly <- function(pregunta_num, eval_data, period_label) {
      tagList(
        h6(strong(paste("Evaluator's Assessment", period_label))),
        hr(style="margin-top: 5px; margin-bottom: 10px;"),
        
        # --- MEJORA: Mostrar todas las opciones y resaltar la seleccionada ---
        p(strong("Result:")),
        div(style="margin-left: 15px;",
            if (!is.null(eval_data) && paste0("p", pregunta_num) %in% names(eval_data)) {
              opcion_marcada <- eval_data[[paste0("p", pregunta_num)]][1] %||% ""
              df_opciones <- opciones[[pregunta_num]]
              
              lapply(1:nrow(df_opciones), function(j) {
                valor_opcion <- gsub("\\.", "", df_opciones$etiqueta[j])
                texto_completo <- paste(df_opciones$etiqueta[j], df_opciones$texto[j])
                
                if (valor_opcion == opcion_marcada) {
                  p(strong(paste("✅", texto_completo)), style = "background-color: #d4edda; color: #155724; padding: 5px; border-radius: 5px;")
                } else {
                  p(texto_completo, style="color: #6c757d;")
                }
              })
            } else {
              p(em("Not yet evaluated."))
            }
        ),
        
        p(strong("Recommendation:")),
        p(em(eval_data[[paste0("p", pregunta_num, "_recomendacion")]][1] %||% "N/A"))
        
        # --- CORRECCIÓN: Se eliminó la sección de evidencia duplicada de aquí ---
      )
    }
    ### FIN DE LA MODIFICACIÓN ###
    
    # Builder para la sección activa (Subir Evidencia)
    ui_builder_active <- function(pregunta_num, evid_data) {
      tagList(
        h6(strong("Your Evidence")),
        p(em("Use this section to provide documents for this topic.")),
        hr(style="margin-top: 5px; margin-bottom: 10px;"),
        h6(strong("Submitted Evidence:")),
        {
          evid_filtrada <- if (!is.null(evid_data)) evid_data %>% filter(pregunta_num == !!pregunta_num) else data.frame()
          if (nrow(evid_filtrada) > 0) {
            lapply(1:nrow(evid_filtrada), function(j) {
              tags$div(style="border-left: 3px solid #17a2b8; padding-left: 10px; margin-bottom: 10px;",
                       p(strong("Comment: "), evid_filtrada$comentario[j]),
                       p(strong("File: "), if (!is.na(evid_filtrada$url_evidencia[j])) a(href=evid_filtrada$url_evidencia[j], basename(evid_filtrada$url_evidencia[j]), target="_blank") else "No file.")
              )
            })
          } else { p(em("No evidence submitted yet.")) }
        },
        hr(),
        h6(strong("Upload New Evidence:")),
        textAreaInput(ns(paste0("comment_q_", pregunta_num)), "Comment:", rows = 2),
        fileInput(ns(paste0("file_q_", pregunta_num)), "Upload File (Optional):"),
        actionButton(ns(paste0("btn_upload_q_", pregunta_num)), "Submit Evidence", icon = icon("upload"), class = "btn-success btn-sm")
      )
    }
    
    # Lógica de subida (sin cambios)
    lapply(1:total_preguntas, function(i) {
      observeEvent(input[[paste0("btn_upload_q_", i)]], {
        req(input$selector_anio, input$selector_semestre, gcs_bucket_name)
        comment_val <- input[[paste0("comment_q_", i)]]
        file_info <- input[[paste0("file_q_", i)]]
        if (is.null(file_info) && nchar(trimws(comment_val)) == 0) {
          showNotification("Please provide a comment or upload a file.", type = "warning")
          return()
        }
        file_url <- NA
        if (!is.null(file_info)) {
          id_notif <- showNotification("Uploading file...", duration = NULL, type = "message")
          tryCatch({
            timestamp <- format(Sys.time(), "%Y%m%d%H%M%S")
            file_ext <- tools::file_ext(file_info$name)
            gcs_object_name <- sprintf("evidence/%s/q%d_%s.%s", user_id(), i, timestamp, file_ext)
            meta <- googleCloudStorageR::gcs_upload(file_info$datapath, bucket = gcs_bucket_name, name = gcs_object_name)
            file_url <- meta$mediaLink
            removeNotification(id_notif)
          }, error = function(e) {
            removeNotification(id_notif)
            showNotification(paste("File upload failed:", e$message), type = "error", duration = 10)
            return()
          })
        }
        query_insert <- "INSERT INTO evidencias (id_us, year, semester, pregunta_num, comentario, url_evidencia, fecha_carga) VALUES ($1, $2, $3, $4, $5, $6, $7)"
        tryCatch({
          dbExecute(con, query_insert, params = list(user_id(), input$selector_anio, input$selector_semestre, i, comment_val, file_url, Sys.time()))
          showNotification(paste("Evidence for Question", i, "submitted successfully!"), type = "message")
          query_evid <- "SELECT * FROM evidencias WHERE id_us = $1 AND year = $2 AND semester = $3"
          estado$evidencia_cargada <- dbGetQuery(con, query_evid, params = list(user_id(), input$selector_anio, input$selector_semestre))
          updateTextAreaInput(session, paste0("comment_q_", i), value = "")
        }, error = function(e) {
          showNotification(paste("Database error:", e$message), type = "error", duration = 10)
        })
      })
    })
  }) # Fin moduleServer
}