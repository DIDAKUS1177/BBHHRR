# ================================================================================= #
#                                                                                   #
#                                     app.R                                         #
#                                                                                   #
# ================================================================================= #

# -
# 1. CARGA DE LIBRERÍAS
# -----------------------------------------------------------------
options(shiny.maxRequestSize=30*1024^2)

library(shiny)
library(shinymanager)
library(DBI)
library(RPostgres)
library(shinyjs)
library(googleCloudStorageR)

options(googleAuthR.httr_options = list(timeout = 600))


# 2. CONEXIÓN A LA BASE DE DATOS EN GOOGLE CLOUD
# -----------------------------------------------------------------
con <- tryCatch({
  dbConnect(RPostgres::Postgres(),
            dbname="HyR",
            host="34.171.102.90",
            port=5432,
            user="postgres",
            password="1177",
            sslmode="prefer")
}, error=function(e){
  stop("Error de conexión a la base de datos: ", e$message)
})

onStop(function(){
  if(dbIsValid(con)) dbDisconnect(con)
})


# 3. CONFIGURACIÓN DE GOOGLE CLOUD STORAGE (GCS)
# -----------------------------------------------------------------
tryCatch({
  gcs_auth(json_file = "businneshuman-f5a5ed8332c6.json")
}, error = function(e) {
  stop("Error CRÍTICO de autenticación con Google Cloud Storage: ", e$message)
})

gcs_bucket_name <- "bhr-evidencias-j4-tu-identificador"


# 4. CARGA DE MÓDULOS Y DATOS GLOBALES
# -----------------------------------------------------------------
source("global.R", local=TRUE)
source("1.formulario_J1.R", local=TRUE)
source("2.formulario_J4.R", local=TRUE)
source("index.R", local=TRUE)
source("2.fulldata.R", local=TRUE)
source("3.dashboard.R", local=TRUE)


# 5. CONFIGURACIÓN DE AUTENTICACIÓN (shinymanager)
# -----------------------------------------------------------------
users_df <- tryCatch({
  dbGetQuery(con, "SELECT usuario, contrasena, rol FROM usuarios")
}, error = function(e) {
  stop("Error al obtener usuarios de la base de datos para autenticación: ", e$message)
  data.frame(usuario=character(), contrasena=character(), rol=character())
})

if (nrow(users_df) == 0) {
  warning("No se encontraron usuarios en la base de datos para la autenticación.")
}

credentials <- data.frame(
  user = users_df$usuario,
  password = users_df$contrasena,
  role = users_df$rol,
  stringsAsFactors = FALSE
)

custom_footer <- div(class = "custom-footer",
                     div(class = "footer-content",
                         div(class = "footer-link",
                             a(href = "https://www.bizandhumanrights.com/publicaciones", "Visita Business & Human Rights", target = "_blank")
                         ),
                         div(class = "footer-credits",
                             p("by: Diego Alejandro Hernandez Blanco © 2025")
                         )
                     )
)


# 6. INTERFAZ DE USUARIO (UI)
# -----------------------------------------------------------------
ui <- secure_app(
  head_auth = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "custom_style.css"),
    tags$style(HTML("
      body.auth-page {
        background-color: #e0f7fa; 
      }
    "))
  ),
  ### INICIO MODIFICACIÓN: Logos del login en paralelo y del mismo tamaño ###
  tags_top = tags$div(
    style = "display: flex; justify-content: center; align-items: center; gap: 20px; margin-bottom: 20px;",
    tags$img(src = "logo.png", alt = "Logo de la Empresa", style="max-height: 80px; width: auto;")
    # tags$img(src = "", alt = "Logo Secundario", style="max-height: 80px; width: auto;")
  ),
  ### FIN MODIFICACIÓN ###
  
  fluidPage(
    useShinyjs(),
    
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom_style.css"),
      tags$style(HTML("
        .header-panel {
          display: flex;
          justify-content: space-between;
          align-items: center;
        }
        .header-left, .header-right {
          flex: 1;
        }
        .header-center {
          flex: 2;
          text-align: center;
        }
        .header-right {
          text-align: right;
        }
        .logo-main {
          max-height: 70px;
          width: auto;
        }
        .logo-circular {
          height: 60px;
          width: 60px;
          object-fit: cover;
          border-radius: 50%;
          border: 2px solid #ddd;
        }
        .header-title {
            font-size: 24px;
            font-weight: 600;
            color: #008CBA;
            margin: 0;
        }
      "))
    ),
    
    div(class = "main-content",
        
        wellPanel(
          div(class = "header-panel",
              div(class = "header-left",
                  tags$img(src = "logo.png", class = "logo-main", alt = "Logo Principal")
              ),
              
              div(class = "header-center",
                  uiOutput("current_tab_title_ui")
              ),
              
              # div(class = "header-right",
              #     tags$img(src = "", class = "logo-circular", alt = "Logo Secundario")
              # )
          )
        ),
        
        navbarPage(
          id = "tabs",
          title = "",
          tabPanel("Evaluation", uiOutput("formulario_tab_content_ui")),
          tabPanel("Result", indexUI("idx1")),
          tabPanel("Full Data", fullDataUI("fd1")),
          tabPanel("Dash-Board", dashboardUI("db1")),
          tabPanel("Environmental evaluation")
        )
    ),
    custom_footer
  )
)


# 7. LÓGICA DEL SERVIDOR (SERVER)
# -----------------------------------------------------------------
server <- function(input, output, session) {
  auth_output <- secure_server(
    check_credentials = check_credentials(credentials)
  )
  
  current_user_role <- reactive({ req(auth_output$role); auth_output$role })
  current_user_name <- reactive({ req(auth_output$user); auth_output$user })
  
  current_user_id <- reactive({
    req(auth_output$user)
    user_data <- dbGetQuery(con, "SELECT id_us FROM usuarios WHERE usuario = $1 LIMIT 1",
                            params = list(auth_output$user))
    if (nrow(user_data) == 1) {
      return(user_data$id_us[1])
    }
    showNotification("Error: No se pudo obtener el ID del usuario logueado.", type="error", duration=10)
    return(NULL)
  })
  
  output$current_tab_title_ui <- renderUI({
    req(input$tabs)
    tags$h3(class = "header-title", input$tabs)
  })
  
  observe({
    req(current_user_role())
    all_tabs <- c("Evaluation", "Result", "Full Data", "Dash-Board", "Environmental evaluation")
    lapply(all_tabs, function(t) hideTab(inputId = "tabs", target = t, session = session))
    
    if (current_user_role() == "J1") {
      lapply(c("Evaluation", "Result", "Full Data", "Dash-Board", "Environmental evaluation"), function(t) showTab(inputId = "tabs", target = t, session = session))
    } else if (current_user_role() == "J4") {
      showTab(inputId = "tabs", target = "Evaluation", session = session)
      showTab(inputId = "tabs", target = "Result", session = session)
    } else if (current_user_role() %in% c("J2", "J3")) {
      lapply(c("Result", "Full Data", "Dash-Board"), function(t) showTab(inputId = "tabs", target = t, session = session))
    } else {
      showTab(inputId = "tabs", target = "Result", session = session)
    }
  })
  
  output$formulario_tab_content_ui <- renderUI({
    req(current_user_role())
    if (current_user_role() == "J1") {
      formulario_J1_UI("form_j1")
    } else if (current_user_role() == "J4") {
      formulario_J4_UI("form_j4")
    } else {
      p("Acceso al formulario no definido para su rol.")
    }
  })
  
  observe({
    req(current_user_role(), current_user_id())
    if (current_user_role() == "J1") {
      formulario_J1_Server(id = "form_j1",
                           preguntas = preguntas, opciones = opciones, total_preguntas = total_preguntas,
                           user_id = current_user_id, con = con)
    } else if (current_user_role() == "J4") {
      
      formulario_J4_Server(id = "form_j4",
                           preguntas = preguntas, opciones = opciones, total_preguntas = total_preguntas,
                           user_id = current_user_id, con = con,
                           gcs_bucket_name = gcs_bucket_name)
    }
  })
  
  indexServer(
    id = "idx1", con = con, current_user_id = current_user_id,
    current_user_role = current_user_role, preguntas = preguntas, opciones = opciones
  )
  
  fullDataServer(id = "fd1", con = con)
  
  dashboardServer(
    id = "db1",
    con = con,
    current_user_id = current_user_id,
    current_user_role = current_user_role,
    current_user_name = current_user_name
  )
}


# 8. LANZAR APLICACIÓN
# -----------------------------------------------------------------
shinyApp(ui, server)
