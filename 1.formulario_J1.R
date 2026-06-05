# =================================================================================
# 1.formulario_J1.R (Versión 9.0 - Alineación Comparativa)
# - Se modifica la UI para alinear las preguntas lado a lado en el modo de comparación.
# - En lugar de dos columnas independientes, se genera una fila por cada pregunta.
#   - Columna Izquierda: Datos de la evaluación pasada para la pregunta N.
#   - Columna Derecha: Controles de la evaluación actual para la pregunta N.
# - Esto proporciona una comparación directa y visualmente alineada.
# =================================================================================
library(shiny)
library(DT)
library(DBI)
library(shinyjs)
library(dplyr)

# =================================================================================
# Interfaz de Usuario (UI) - Nombres en inglés para el usuario final
# =================================================================================
formulario_J1_UI <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(),
    wellPanel(class = "module-title-panel", h3(strong("Human Rights Due Diligence Matry Assesment"))),
    
    # --- Panel de Selección ---
    wellPanel(
      h4("1. Evaluation Setup"),
      fluidRow(
        column(4, selectInput(ns("selector_proveedor"), "Select Supplier to Evaluate:", choices = NULL)),
        column(3, uiOutput(ns("selector_anio_ui"))),
        column(3, selectInput(ns("selector_semestre"), "Semester of Evaluation:", choices = c("S1", "S2"))),
        column(2, actionButton(ns("btn_cargar_evaluacion"), "Load Evaluation", class="btn-primary", icon=icon("download"), style="margin-top:25px;"))
      )
    ),
    hr(),
    
    # --- Contenedor Principal (con lógica de comparación) ---
    h4("2. Evaluation Form"),
    
    # Checkbox para activar/desactivar la vista comparativa
    checkboxInput(ns("chk_comparar"), "Compare with previous evaluation", value = FALSE),
    
    # --- INICIO MODIFICACIÓN: Área de Contenido Unificada ---
    # Esta única salida de UI manejará tanto la vista normal como la comparativa.
    # Esto reemplaza las dos columnas separadas anteriores.
    uiOutput(ns("main_content_area"))
    # --- FIN MODIFICACIÓN ---
  )
}

# =================================================================================
# Lógica del Servidor (Server)
# =================================================================================
formulario_J1_Server <- function(id, preguntas, opciones, total_preguntas, user_id, con) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a) && nzchar(trimws(as.character(a)))) a else b
    
    # --- 1. ESTADO REACTIVO DEL MÓDULO ---
    estado <- reactiveValues(
      data_is_loaded = FALSE,
      evaluacion_cargada = NULL,
      evidencia_cargada = NULL,
      # Estados para la comparación
      evaluacion_pasada = NULL,
      evidencia_pasada = NULL
    )
    
    # --- 2. CARGA DE DATOS INICIALES Y FILTROS DINÁMICOS ---
    observe({
      proveedores_df <- dbGetQuery(con, "SELECT id_us, usuario FROM usuarios WHERE rol = 'J4' ORDER BY usuario")
      updateSelectInput(session, "selector_proveedor", choices = setNames(proveedores_df$id_us, proveedores_df$usuario))
    })
    
    output$selector_anio_ui <- renderUI({
      query_anios <- "SELECT DISTINCT year FROM respuestas ORDER BY year DESC"
      anios_db <- dbGetQuery(con, query_anios)$year
      anio_actual <- format(Sys.Date(), "%Y")
      todos_anios <- sort(unique(c(anio_actual, anios_db)), decreasing = TRUE)
      selectInput(ns("selector_anio"), "Year of Evaluation:", choices = todos_anios, selected = anio_actual)
    })
    
    # --- 3. LÓGICA DE CARGA DE EVALUACIÓN (ACTUAL) ---
    observeEvent(input$btn_cargar_evaluacion, {
      req(input$selector_proveedor, input$selector_anio)
      
      id_prov <- as.integer(input$selector_proveedor)
      anio_eval <- input$selector_anio
      sem_eval <- input$selector_semestre
      
      query_eval <- "SELECT * FROM respuestas WHERE id_us = $1 AND year = $2 AND semester = $3 LIMIT 1"
      resp_eval <- dbGetQuery(con, query_eval, params = list(id_prov, anio_eval, sem_eval))
      
      query_evid <- "SELECT * FROM evidencias WHERE id_us = $1 AND year = $2 AND semester = $3"
      resp_evid <- dbGetQuery(con, query_evid, params = list(id_prov, anio_eval, sem_eval))
      
      estado$evaluacion_cargada <- if(nrow(resp_eval) > 0) resp_eval else NULL
      estado$evidencia_cargada <- if(nrow(resp_evid) > 0) resp_evid else NULL
      estado$data_is_loaded <- TRUE
      
      # Limpiar datos pasados si se carga una nueva evaluación
      estado$evaluacion_pasada <- NULL
      estado$evidencia_pasada <- NULL
      
      if(!is.null(estado$evaluacion_cargada)) {
        showNotification("Existing evaluation loaded. You can now edit it.", type="message")
      } else {
        showNotification("Starting a new evaluation for this supplier/period.", type="message")
      }
    })
    
    # --- 4. LÓGICA DE CARGA DE DATOS DE COMPARACIÓN ---
    # Carga los datos de la evaluación pasada al hacer clic en el botón
    observeEvent(input$btn_cargar_pasado, {
      req(input$selector_proveedor, input$selector_periodo_pasado)
      
      periodo <- strsplit(input$selector_periodo_pasado, " ")[[1]]
      anio_pasado <- periodo[1]
      sem_pasado <- periodo[2]
      id_prov <- as.integer(input$selector_proveedor)
      
      query_eval <- "SELECT * FROM respuestas WHERE id_us = $1 AND year = $2 AND semester = $3 LIMIT 1"
      estado$evaluacion_pasada <- dbGetQuery(con, query_eval, params = list(id_prov, anio_pasado, sem_pasado))
      
      query_evid <- "SELECT * FROM evidencias WHERE id_us = $1 AND year = $2 AND semester = $3"
      estado$evidencia_pasada <- dbGetQuery(con, query_evid, params = list(id_prov, anio_pasado, sem_pasado))
      
      showNotification("Past evaluation data loaded for comparison.", type="message")
    })
    
    # --- 5. RENDERIZADO DINÁMICO DEL ÁREA PRINCIPAL ---
    # --- INICIO MODIFICACIÓN: Renderizado unificado ---
    output$main_content_area <- renderUI({
      if (!estado$data_is_loaded) {
        return(wellPanel(p(class="text-center", "Please select a supplier and period, then click 'Load Evaluation'.")))
      }
      
      # ---- VISTA DE COMPARACIÓN (LADO A LADO) ----
      if (input$chk_comparar) {
        
        # --- Controles para seleccionar la evaluación pasada ---
        periodos_pasados <- dbGetQuery(con,
                                       "SELECT DISTINCT year, semester FROM respuestas WHERE id_us = $1 ORDER BY year DESC, semester DESC",
                                       params = list(as.integer(input$selector_proveedor))
        )
        
        choices_periodos <- if(nrow(periodos_pasados) > 0) {
          apply(periodos_pasados, 1, paste, collapse = " ")
        } else {
          character(0)
        }
        
        controles_comparacion_ui <- wellPanel(
          h5(strong("Previous Evaluation Inspector")),
          if (length(choices_periodos) > 0) {
            tagList(
              selectInput(ns("selector_periodo_pasado"), "Select Past Period to Compare:", choices = choices_periodos),
              actionButton(ns("btn_cargar_pasado"), "Load Past Data", class = "btn-info")
            )
          } else {
            p("No past evaluations found for this supplier.")
          }
        )
        
        # --- Generación de las filas alineadas ---
        if (is.null(estado$evaluacion_pasada)) {
          return(tagList(
            controles_comparacion_ui,
            wellPanel(p(class="text-center", "Load past data to see the comparison."))
          ))
        }
        
        lista_preguntas_alineadas_ui <- lapply(1:total_preguntas, function(i) {
          
          # Datos y UI para la evaluación pasada (columna izquierda)
          resp_pasada <- estado$evaluacion_pasada[[paste0("p", i)]][1] %||% "N/A"
          reco_pasada <- estado$evaluacion_pasada[[paste0("p", i, "_recomendacion")]][1] %||% "None"
          evid_pasada <- estado$evidencia_pasada %>% filter(pregunta_num == i)
          
          ui_pasada <- wellPanel(
            strong(sprintf("Q%d: %s (Past)", i, preguntas[i])),
            p(strong("Selected: "), resp_pasada),
            p(strong("Recommendation: "), reco_pasada),
            hr(style="margin-top: 5px; margin-bottom: 5px;"),
            p(strong("Supplier Evidence:")),
            if(nrow(evid_pasada) > 0) {
              lapply(1:nrow(evid_pasada), function(j) {
                tags$div(style="border-left: 3px solid #ccc; padding-left: 10px; margin-bottom: 10px;",
                         p(strong(sprintf("Evidence %d:", j))),
                         p(strong("Comment: "), evid_pasada$comentario[j]),
                         p(strong("File: "), a(href=evid_pasada$url_evidencia[j], basename(evid_pasada$url_evidencia[j]), target="_blank"))
                )
              })
            } else { p(em("None")) }
          )
          
          # UI para la evaluación actual (columna derecha)
          ui_actual <- wellPanel(
            h5(strong(sprintf("Question %d: %s (Current)", i, preguntas[i]))),
            hr(),
            uiOutput(ns(paste0("evaluator_assessment_ui_", i))),
            hr(),
            uiOutput(ns(paste0("supplier_evidence_ui_", i)))
          )
          
          # Combinar en una sola fila
          fluidRow(
            column(6, ui_pasada),
            column(6, ui_actual)
          )
        })
        
        # Unir todos los componentes de la UI
        tagList(
          controles_comparacion_ui,
          hr(),
          lista_preguntas_alineadas_ui,
          hr(),
          div(style="text-align:center;",
              actionButton(ns("btn_finish"), "Finalize and Save Evaluation", class="btn-danger btn-lg", icon=icon("flag-checkered"))
          )
        )
        
        # ---- VISTA NORMAL (UNA SOLA COLUMNA) ----
      } else {
        
        lista_preguntas_ui <- lapply(1:total_preguntas, function(i) {
          wellPanel(
            h5(strong(sprintf("Question %d: %s", i, preguntas[i]))),
            hr(),
            # En la vista normal, usamos un diseño de dos columnas internas para evaluación y evidencia
            fluidRow(
              column(6, uiOutput(ns(paste0("evaluator_assessment_ui_", i)))),
              column(6, uiOutput(ns(paste0("supplier_evidence_ui_", i))))
            )
          )
        })
        
        tagList(
          lista_preguntas_ui,
          hr(),
          div(style="text-align:center;",
              actionButton(ns("btn_finish"), "Finalize and Save Evaluation", class="btn-danger btn-lg", icon=icon("flag-checkered"))
          )
        )
      }
    })
    
    # Renderizar los UIs internos para cada pregunta (esta parte no cambia)
    observe({
      if(!estado$data_is_loaded) return()
      
      lapply(1:total_preguntas, function(i) {
        eval_actual <- estado$evaluacion_cargada
        evidencia_actual <- estado$evidencia_cargada
        
        resp_guardada <- if (!is.null(eval_actual)) eval_actual[[paste0("p", i)]][1] %||% "" else ""
        incentivo_guardado <- if (!is.null(eval_actual)) eval_actual[[paste0("p", i, "_incentivo")]][1] %in% c(TRUE, "t", 1) else FALSE
        reco_guardada <- if (!is.null(eval_actual)) eval_actual[[paste0("p", i, "_recomendacion")]][1] %||% "" else ""
        evidencia_pregunta <- if (!is.null(evidencia_actual)) evidencia_actual %>% filter(pregunta_num == i) else data.frame()
        
        pts_incentivo <- if (nrow(opciones[[i]]) <= 4) 16 else 12
        # La línea siguiente ya genera los valores como 'a', 'b', etc., sin el punto.
        opciones_valores <- gsub("\\.", "", opciones[[i]]$etiqueta)
        opciones_etiquetas <- paste(opciones[[i]]$etiqueta, opciones[[i]]$texto)
        
        output[[paste0("evaluator_assessment_ui_", i)]] <- renderUI({
          tagList(
            h6(strong("Evaluator's Assessment")),
            radioButtons(ns(paste0("resp_q_", i)), "Select Option:", choices = setNames(opciones_valores, opciones_etiquetas), selected = resp_guardada),
            checkboxInput(ns(paste0("incent_q_", i)), paste0("Apply Incentive (+", pts_incentivo, " pts)"), value = incentivo_guardado),
            textAreaInput(ns(paste0("reco_q_", i)), "Evaluator's Recommendation:", value = reco_guardada, rows = 3)
          )
        })
        
        output[[paste0("supplier_evidence_ui_", i)]] <- renderUI({
          wellPanel(style = "background-color: #f0f8ff;",
                    h6(strong("Supplier's Evidence")),
                    if (nrow(evidencia_pregunta) > 0) {
                      lapply(1:nrow(evidencia_pregunta), function(j){
                        tags$div(style="border-left: 3px solid #17a2b8; padding-left: 10px; margin-bottom: 10px;",
                                 p(strong(sprintf("Evidence %d:", j))),
                                 p(strong("Comment: "), evidencia_pregunta$comentario[j]),
                                 p(strong("File: "), if (!is.na(evidencia_pregunta$url_evidencia[j])) a(href=evidencia_pregunta$url_evidencia[j], basename(evidencia_pregunta$url_evidencia[j]), target="_blank") else "No file.")
                        )
                      })
                    } else {
                      p("No evidence submitted for this question.")
                    }
          )
        })
      })
    })
    # --- FIN MODIFICACIÓN ---
    
    # --- 6. FINALIZACIÓN Y GUARDADO EN BASE DE DATOS ---
    observeEvent(input$btn_finish, {
      missing_qs <- c()
      for(i in 1:total_preguntas) {
        if (is.null(input[[paste0("resp_q_", i)]])) missing_qs <- c(missing_qs, i)
      }
      
      if (length(missing_qs) > 0) {
        showNotification(paste("Responses are missing for questions:", paste(missing_qs, collapse=", ")), type="error")
        return()
      }
      
      final_data <- list(
        id_us = as.integer(isolate(input$selector_proveedor)),
        year = isolate(input$selector_anio),
        semester = isolate(input$selector_semestre),
        id_j1_evaluador = isolate(user_id()),
        fecha_evaluacion = Sys.time()
      )
      
      for(i in 1:total_preguntas) {
        final_data[[paste0("p", i)]] <- isolate(input[[paste0("resp_q_", i)]])
        final_data[[paste0("p", i, "_incentivo")]] <- isolate(input[[paste0("incent_q_", i)]])
        final_data[[paste0("p", i, "_recomendacion")]] <- isolate(input[[paste0("reco_q_", i)]])
      }
      
      all_cols <- names(final_data)
      conflict_cols <- "id_us, year, semester"
      update_cols <- setdiff(all_cols, strsplit(conflict_cols, ", ")[[1]])
      update_set_string <- paste(sprintf("%s = EXCLUDED.%s", update_cols, update_cols), collapse = ", ")
      
      sql_upsert <- sprintf(
        "INSERT INTO respuestas (%s) VALUES (%s) ON CONFLICT (%s) DO UPDATE SET %s",
        paste(all_cols, collapse = ", "),
        paste(sprintf("$%d", 1:length(all_cols)), collapse = ", "),
        conflict_cols,
        update_set_string
      )
      
      tryCatch({
        dbExecute(con, sql_upsert, params = unname(final_data))
        showNotification("Evaluation saved successfully to the database!", type="message", duration=8)
        estado$data_is_loaded <- FALSE
        # Reiniciar estados de comparación
        estado$evaluacion_pasada <- NULL
        estado$evidencia_pasada <- NULL
        updateCheckboxInput(session, "chk_comparar", value = FALSE)
      }, error = function(e) {
        showNotification(paste("Database save error:", e$message), type="error", duration=10)
      })
    })
    
  }) # Fin moduleServer
}