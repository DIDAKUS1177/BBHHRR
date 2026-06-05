# 4.join.R (Versión 2 - Con Login Integrado y Debugging)
# ---------------------------------------------
library(shiny)
library(DT)
library(dplyr)
library(DBI)
library(shinyjs) # Para mostrar/ocultar elementos
library(sodium)  # Si usas sodium para verificar contraseñas

joinUI <- function(id) {
  ns <- NS(id)
  tagList(
    useShinyjs(), # Habilitar shinyjs en este módulo
    
    # --- UI de Login (se muestra si no está autenticado) ---
    # Usamos las mismas clases CSS que definimos para el login dedicado
    # Inicialmente se mostrará; app.R lo ocultará si ya hay un estado de login.
    # O, si este es el único punto de login, se maneja internamente.
    div(id = ns("login_section_join"), class = "login-container",
        div(class = "login-box",
            tags$div(class = "login-logo", tags$img(src = "logo-BHR.jpg", alt = "Logo HyR")),
            h4("Acceso a Datos Combinados"), # O un título más genérico como "Iniciar Sesión"
            div(class="form-group",
                tags$label(`for` = ns("login_user_join"), icon("user"), " Usuario"),
                textInput(ns("login_user_join"), NULL, placeholder = "Ingrese su usuario")
            ),
            div(class="form-group",
                tags$label(`for` = ns("login_pass_join"), icon("lock"), " Contraseña"),
                passwordInput(ns("login_pass_join"), NULL, placeholder = "Ingrese su contraseña")
            ),
            actionButton(ns("btn_login_join"), "Entrar", icon = icon("sign-in-alt"), class = "btn-primary btn-lg btn-block"),
            div(class = "login-message-ui", uiOutput(ns("login_msg_join_ui")))
        )
    ), # Cierre de div login_section_join
    
    # --- UI de Datos Combinados (se muestra DESPUÉS de autenticarse) ---
    hidden( # Inicialmente oculto
      div(id = ns("data_section_join"),
          h3("Vista de Datos Combinados (Join)"),
          p("Datos combinados de evaluaciones, detalles de J4 y usuarios."),
          hr(),
          fluidRow(
            column(3, selectInput(ns("filter_join_year"), "Filtrar por Año:", choices = NULL, multiple = TRUE, selected = NULL)),
            column(3, selectInput(ns("filter_join_semester"), "Filtrar por Semestre:", choices = NULL, multiple = TRUE, selected = NULL)),
            column(4, selectInput(ns("filter_join_supplier"), "Filtrar por Proveedor (J4):", choices = NULL, multiple = TRUE, selected = NULL)),
            column(2, actionButton(ns("btn_apply_join_filters"), "Aplicar Filtros", class="btn-primary", style="margin-top:25px;"))
          ),
          hr(),
          DTOutput(ns("tbl_joined_data"))
      ) # Cierre de div data_section_join
    ) # Cierre de hidden data_section_join
  ) # Cierre de tagList
}

joinServer <- function(id, con, app_credentials_reactive) { 
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    auth_status_join <- reactiveValues(
      is_logged_in = FALSE, 
      user_id = NULL, 
      user_name = NULL, 
      user_role = NULL, 
      error_message = NULL
    )
    
    # --- Lógica de Login ---
    output$login_msg_join_ui <- renderUI({
      if (!is.null(auth_status_join$error_message)) {
        tags$div(auth_status_join$error_message, class = "login-error-message") 
      } else { NULL }
    })
    
    observeEvent(input$btn_login_join, {
      req(input$login_user_join, input$login_pass_join)
      auth_status_join$error_message <- NULL 
      
      username_attempt <- input$login_user_join
      password_attempt <- input$login_pass_join
      
      message("Intento de login para usuario: ", username_attempt) # DEBUG
      
      current_credentials <- app_credentials_reactive() 
      req(current_credentials) 
      
      user_creds <- current_credentials[current_credentials$user == username_attempt, ]
      
      message("Credenciales encontradas para el usuario en dataframe: ", nrow(user_creds)) # DEBUG
      if (nrow(user_creds) == 1) {
        message("Hash/Contraseña almacenada: ", user_creds$password) # DEBUG (¡Cuidado si es texto plano!)
        
        # OPCIÓN 1: Si las contraseñas en la BD (y en app_credentials_df) están en TEXTO PLANO (NO SEGURO)
        # password_match <- (user_creds$password == password_attempt)
        
        # OPCIÓN 2: Si las contraseñas en la BD (y en app_credentials_df) están HASHEADAS con sodium::password_store()
        password_match <- tryCatch({
          sodium::password_verify(user_creds$password, password_attempt)
        }, error = function(e) { 
          message("Error en sodium::password_verify: ", e$message) # DEBUG
          FALSE 
        })
        message("Resultado de password_match: ", password_match) # DEBUG
        
        if (password_match) {
          user_db_info <- dbGetQuery(con, 
                                     sprintf("SELECT id_us FROM usuarios WHERE usuario = '%s' LIMIT 1", username_attempt)
          )
          auth_status_join$is_logged_in <- TRUE
          auth_status_join$user_id <- if(nrow(user_db_info) == 1) user_db_info$id_us[1] else NA
          auth_status_join$user_name <- user_creds$user
          auth_status_join$user_role <- user_creds$role
          auth_status_join$error_message <- NULL
          message(paste("Login exitoso en la lógica para:", auth_status_join$user_name, "con rol:", auth_status_join$user_role)) # DEBUG
        } else {
          auth_status_join$error_message <- "Usuario o contraseña incorrectos."
          message("Fallo de login: Contraseña no coincide.") # DEBUG
        }
      } else {
        auth_status_join$error_message <- "Usuario o contraseña incorrectos."
        message("Fallo de login: Usuario no encontrado en credenciales del dataframe.") # DEBUG
      }
    })
    
    # --- Control de Visibilidad Login vs Datos ---
    observe({
      if (auth_status_join$is_logged_in) {
        hide("login_section_join")
        show("data_section_join")
      } else {
        show("login_section_join")
        hide("data_section_join")
      }
    })
    
    # --- Lógica para Datos Combinados (solo si está logueado) ---
    observe({
      req(auth_status_join$is_logged_in) 
      
      years_avail_join <- dbGetQuery(con, "SELECT DISTINCT year FROM evaluaciones ORDER BY year DESC")$year
      semesters_avail_join <- dbGetQuery(con, "SELECT DISTINCT semester FROM evaluaciones ORDER BY semester")$semester
      j4_details_join <- dbGetQuery(con, "SELECT u.id_us, u.usuario, jd.supplier 
                                           FROM j4_details jd 
                                           JOIN usuarios u ON jd.id_us = u.id_us 
                                           ORDER BY jd.supplier, u.usuario")
      
      updateSelectInput(session, "filter_join_year", choices = years_avail_join, selected = input$filter_join_year)
      updateSelectInput(session, "filter_join_semester", choices = semesters_avail_join, selected = input$filter_join_semester)
      
      choices_supplier_join <- setNames(j4_details_join$id_us, paste(j4_details_join$supplier %||% "N/A", "-", j4_details_join$usuario))
      updateSelectInput(session, "filter_join_supplier", choices = choices_supplier_join, selected = input$filter_join_supplier)
    })
    
    joined_data_reactive <- eventReactive(input$btn_apply_join_filters, {
      req(auth_status_join$is_logged_in) 
      
      base_query_join <- "SELECT 
                            jd.supplier AS \"Proveedor\", jd.cluster AS \"Cluster\", 
                            jd.country AS \"País\", jd.region AS \"Región\",
                            u.usuario AS \"Usuario J4\",
                            e.year AS \"Año\", e.semester AS \"Semestre\", 
                            e.score AS \"Score General\", e.achieved_total_pct AS \"Logrado Total (%)\",
                            e.pct_seccion_a_compromisos_politicos AS \"A. Comp. Políticos (%)\",
                            e.pct_seccion_b_debida_diligencia AS \"B. Debida Diligencia (%)\",
                            e.pct_seccion_c_mecanismos_queja AS \"C. Mec. Queja (%)\",
                            e.pct_seccion_d_capacidad_gestion AS \"D. Cap. Gestión (%)\",
                            e.fecha_evaluacion AS \"Fecha Evaluación\"
                        FROM evaluaciones e
                        JOIN usuarios u ON e.id_us = u.id_us
                        LEFT JOIN j4_details jd ON e.id_us = jd.id_us"
      conditions_join <- c()
      
      add_condition_join <- function(field, values, is_numeric = FALSE) {
        if (!is.null(values) && length(values) > 0) {
          if (is_numeric) {
            safe_values <- paste0(as.integer(values), collapse = ",")
            return(paste0(field, " IN (", safe_values, ")"))
          } else {
            safe_values <- paste0("'", gsub("'", "''", values), "'", collapse = ",")
            return(paste0(field, " IN (", safe_values, ")"))
          }
        }
        return(NULL)
      }
      
      year_cond_join <- add_condition_join("e.year", input$filter_join_year)
      if (!is.null(year_cond_join)) conditions_join <- c(conditions_join, year_cond_join)
      semester_cond_join <- add_condition_join("e.semester", input$filter_join_semester)
      if (!is.null(semester_cond_join)) conditions_join <- c(conditions_join, semester_cond_join)
      supplier_cond_join <- add_condition_join("e.id_us", input$filter_join_supplier, is_numeric = TRUE)
      if (!is.null(supplier_cond_join)) conditions_join <- c(conditions_join, supplier_cond_join)
      
      if (length(conditions_join) > 0) {
        final_query_join <- paste(base_query_join, "WHERE", paste(conditions_join, collapse = " AND "))
      } else { 
        final_query_join <- base_query_join 
      }
      final_query_join <- paste(final_query_join, "ORDER BY jd.supplier, e.year DESC, e.semester")
      
      tryCatch({ 
        dbGetQuery(con, final_query_join) 
      }, error = function(e) {
        showNotification(paste("Error al cargar datos combinados:", e$message), type = "error")
        return(data.frame()) 
      })
    }, ignoreNULL = FALSE) 
    
    output$tbl_joined_data <- renderDT({
      req(auth_status_join$is_logged_in) 
      data_to_show_join <- joined_data_reactive()
      if (is.null(data_to_show_join) || nrow(data_to_show_join) == 0) {
        # Mostrar un mensaje o una tabla vacía con un mensaje
        return(datatable(data.frame(Mensaje = "No hay datos para mostrar con los filtros seleccionados o aún no ha aplicado filtros."), rownames = FALSE))
      }
      
      datatable(data_to_show_join,
                rownames = FALSE, filter = 'top', 
                extensions = c('Buttons', 'ColReorder', 'FixedHeader'),
                options = list(dom = 'Bfrtip', buttons = list('copy', 'csv', 'excel', 'pdf', 'print'),
                               colReorder = TRUE, fixedHeader = TRUE, pageLength = 10,
                               lengthMenu = c(10, 25, 50, 100), scrollX = TRUE, autoWidth = FALSE
                ))
    })
    
    `%||%` <- function(a, b) if (!is.null(a)) a else b
    
    return(auth_status_join) 
  })
}
