# 1.formulario.R
# -------------------------
# Módulo para mostrar el formulario de preguntas
# con navegación y subida a Cloudinary

library(shiny)
library(digest)
library(httr)

# UI del módulo
formularioUI <- function(id) {
  ns <- NS(id)
  uiOutput(ns("pregunta_ui"))
}

# Server del módulo
# ——————————————————————————————————————————————
# Ahora recibe también user_role(), y al final devuelve el reactiveValues() respuestas
formularioServer <- function(id,
                             preguntas,
                             opciones,
                             total_preguntas,
                             cloudinary_upload_url,
                             api_key,
                             api_secret,
                             upload_preset = NULL,
                             user_role) {
  respuestas <- NULL
  
  resultado <- moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Estado interno
    current    <- reactiveVal(1)
    respuestas <<- reactiveValues()  # assign to outer variable
    
    # Render UI de cada pregunta
    output$pregunta_ui <- renderUI({
      i   <- current()
      rol <- user_role()
      
      fluidRow(
        column(12,
               wellPanel(
                 h4(sprintf("Pregunta %d/%d:", i, total_preguntas)),
                 p(preguntas[i]),
                 
                 # RadioButtons con texto + porcentaje y control de rol
                 if (rol == "J1") {
                   radioButtons(
                     inputId  = ns(paste0("resp_", i)),
                     label    = "Seleccione una opción:",
                     choices  = setNames(
                       opciones[[i]]$valor,
                       paste0(opciones[[i]]$texto, " (", opciones[[i]]$valor, "%)")
                     ),
                     selected = isolate(respuestas[[paste0("resp_", i)]])
                   )
                 } else {
                   tags$fieldset(
                     disabled = NA,
                     radioButtons(
                       inputId  = ns(paste0("resp_", i)),
                       label    = "Seleccione una opción:",
                       choices  = setNames(
                         opciones[[i]]$valor,
                         paste0(opciones[[i]]$texto, " (", opciones[[i]]$valor, "%)")
                       ),
                       selected = isolate(respuestas[[paste0("resp_", i)]])
                     )
                   )
                 },
                 
                 # Comentario
                 textAreaInput(
                   inputId = ns(paste0("coment_", i)),
                   label   = "Comentario:",
                   value   = isolate(respuestas[[paste0("coment_", i)]]),
                   rows    = 3
                 ),
                 
                 # FileInput
                 fileInput(
                   inputId  = ns(paste0("file_", i)),
                   label    = "Seleccionar archivo:",
                   multiple = FALSE
                 ),
                 
                 # Botones: Anterior, Subir, Siguiente
                 fluidRow(
                   column(4,
                          actionButton(ns("btn_prev"), "Anterior",
                                       class = "btn-secondary",
                                       style = if (i == 1) "visibility: hidden;" else NULL
                          )
                   ),
                   column(4,
                          actionButton(ns("btn_upload"), "Subir Archivo",
                                       class = "btn-primary"
                          )
                   ),
                   column(4,
                          actionButton(ns("btn_next"), "Siguiente",
                                       class = "btn-info",
                                       style = if (i == total_preguntas) "visibility: hidden;" else NULL
                          )
                   )
                 )
               )
        )
      )
    })
    
    # Lógica de navegación
    observeEvent(input$btn_prev, {
      isolate({
        i <- current()
        respuestas[[paste0("resp_", i)]]   <- input[[paste0("resp_", i)]]
        respuestas[[paste0("coment_", i)]] <- input[[paste0("coment_", i)]]
        if (i > 1) current(i - 1)
      })
    })
    observeEvent(input$btn_next, {
      isolate({
        i <- current()
        respuestas[[paste0("resp_", i)]]   <- input[[paste0("resp_", i)]]
        respuestas[[paste0("coment_", i)]] <- input[[paste0("coment_", i)]]
        if (i < total_preguntas) current(i + 1)
      })
    })
    
    # Subida a Cloudinary
    observeEvent(input$btn_upload, {
      i  <- current()
      fd <- input[[paste0("file_", i)]]
      if (is.null(fd)) {
        showNotification("Seleccione un archivo antes de subir.", type = "warning")
        return()
      }
      respuestas[[paste0("resp_", i)]]   <- input[[paste0("resp_", i)]]
      respuestas[[paste0("coment_", i)]] <- input[[paste0("coment_", i)]]
      
      ts  <- as.integer(Sys.time())
      sig <- digest(paste0("timestamp=", ts, api_secret),
                    algo = "sha1", serialize = FALSE)
      body <- list(
        file      = upload_file(fd$datapath),
        api_key   = api_key,
        timestamp = ts,
        signature = sig
      )
      if (!is.null(upload_preset)) body$upload_preset <- upload_preset
      
      res <- POST(cloudinary_upload_url, body = body, encode = "multipart")
      if (!status_code(res) %in% c(200, 201)) {
        showNotification(sprintf("Error subiendo '%s': %s",
                                 fd$name, content(res, "text")),
                         type = "error")
        return()
      }
      showNotification(sprintf("Pregunta %d subida OK.", i), type = "message")
    })
    
    # Al final devolvemos el reactiveValues con todas las respuestas
    return(respuestas)
  })
  
  # móduloServer devuelve el objeto `respuestas`
  resultado
}
