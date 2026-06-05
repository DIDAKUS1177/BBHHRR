# =================================================================================
# 3.dashboard.R (Versión 11.0 - Traducción dinámica del gráfico de radar)
# - NUEVO: Se añade un botón en la pestaña de radar para cambiar el idioma de las 
#   etiquetas del gráfico entre inglés y español.
# - NUEVO: Se implementa lógica reactiva con reactiveVal y observeEvent para
#   gestionar el cambio de idioma de forma dinámica.
# - MANTENIDO: La paleta de colores unificada a azul para todos los gráficos.
# =================================================================================

library(shiny)
library(DT)
library(dplyr)
library(plotly)
library(DBI)
library(tidyr)     # Para pivot_longer
library(shinyjs)   # Para mostrar/ocultar elementos dinámicamente

# Define los nombres internos y sus traducciones fuera del servidor para que sean globales
label_translations <- list(
  "A. Policy Commitments" = list(es = "A. Compromisos de Política", en = "A. Policy Commitments"),
  "B.1 Identification" = list(es = "B.1 Identificación", en = "B.1 Identification"),
  "B.2 Assessment" = list(es = "B.2 Evaluación", en = "B.2 Assessment"),
  "B.3 Integration" = list(es = "B.3 Integración", en = "B.3 Integration"),
  "B.4 Monitoring" = list(es = "B.4 Monitoreo", en = "B.4 Monitoring"),
  "B.5 Communication" = list(es = "B.5 Comunicación", en = "B.5 Communication"),
  "C. Grievance Mechanisms" = list(es = "C. Mecanismos de Queja", en = "C. Grievance Mechanisms"),
  "D. Management's capacity" = list(es = "D. Capacidad de Gestión", en = "D. Management's capacity")
)

# Mantén el orden original de tus métricas usando los nombres internos como referencia
radar_metrics_ordered_keys <- names(label_translations)

# Definición de las columnas internas correspondientes a cada métrica
radar_metrics_ordered_cols <- c(
  "pct_seccion_a_compromisos_politicos",
  "pct_b1_identificacion_impactos",
  "pct_b2_evaluacion_impactos",
  "pct_b3_integracion_plan_accion",
  "pct_b4_seguimiento_ddhh",
  "pct_b5_comunicacion_ddhh",
  "pct_seccion_c_mecanismos_queja",
  "pct_seccion_d_capacidad_gestion"
)


dashboardUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    useShinyjs(), # Activa shinyjs
    wellPanel(class = "module-title-panel",
              h3(strong("Supplier Performance Dashboard"))
    ),
    
    tabsetPanel(
      id = ns("dashboard_tabs"),
      
      # --- PESTAÑA 1: RESUMEN GENERAL ---
      tabPanel("Overall Summary",
               wellPanel(
                 h4("Filters & Details"),
                 fluidRow(
                   column(3,
                          radioButtons(ns("summary_view_type"), "Select View Type:",
                                       choices = c("By Supplier" = "supplier",
                                                   "By Country" = "country",
                                                   "By Region" = "region"),
                                       selected = "supplier", inline = TRUE)
                   ),
                   column(3, uiOutput(ns("summary_main_selector_ui"))),
                   column(3, uiOutput(ns("summary_period_selector_ui"))),
                   column(3,
                          div(id=ns("summary_supplier_details_panel"),
                              strong("Supplier:"), textOutput(ns("j4_detail_supplier_summary"), inline = TRUE), br(),
                              strong("Cluster:"), textOutput(ns("j4_detail_cluster_summary"), inline = TRUE), br(),
                              strong("Country:"), textOutput(ns("j4_detail_country_summary"), inline = TRUE), br(),
                              strong("Region:"), textOutput(ns("j4_detail_region_summary"), inline = TRUE)
                          )
                   )
                 )
               ),
               hr(),
               h4("Performance Table by Period"),
               DTOutput(ns("main_summary_table_dashboard")),
               hr(),
               fluidRow(
                 column(6,
                        wellPanel(
                          h6("'ACHIEVED' (%) Trend - Line Chart"),
                          plotlyOutput(ns("achieved_timeline_plot_dashboard"))
                        ),
                        hr(),
                        wellPanel(
                          h6("'ACHIEVED' (%) by Period - Bar Chart"),
                          plotlyOutput(ns("achieved_barchart_dashboard"))
                        )
                 ),
                 column(6,
                        wellPanel(
                          h6("Sections A, B, C, D (%) Trend - Line Chart"),
                          plotlyOutput(ns("sections_timeline_plot_dashboard"))
                        ),
                        hr(),
                        wellPanel(
                          h6("Sections A, B, C, D (%) by Period - Bar Chart"),
                          plotlyOutput(ns("sections_barchart_dashboard"))
                        )
                 )
               )
      ),
      
      # --- PESTAÑA 2: DETALLE DE RADAR (CON BOTÓN DE IDIOMA) ---
      tabPanel("Radar Detail",
               wellPanel(
                 h4("Filters & Details"),
                 fluidRow(
                   column(3,
                          radioButtons(ns("radar_view_type"), "Select View Type:",
                                       choices = c("By Supplier" = "supplier",
                                                   "By Country" = "country",
                                                   "By Region" = "region"),
                                       selected = "supplier", inline = TRUE)
                   ),
                   column(3, uiOutput(ns("radar_main_selector_ui"))),
                   column(3, uiOutput(ns("radar_period_selector_ui"))),
                   column(3,
                          div(id=ns("radar_supplier_details_panel"),
                              strong("Supplier:"), textOutput(ns("j4_detail_radar_supplier"), inline = TRUE), br(),
                              strong("Cluster:"), textOutput(ns("j4_detail_radar_cluster"), inline = TRUE), br(),
                              strong("Country:"), textOutput(ns("j4_detail_radar_country"), inline = TRUE), br(),
                              strong("Region:"), textOutput(ns("j4_detail_radar_region"), inline = TRUE)
                          )
                   )
                 )
               ),
               hr(),
               h4("Radar Metrics Summary by Period"),
               uiOutput(ns("radar_summary_tables_dashboard_ui")),
               hr(),
               wellPanel(
                 fluidRow(
                   column(9, h6("Comparative Radar Chart")),
                   column(3, align = "right",
                          # ===== NUEVO BOTÓN PARA CAMBIAR IDIOMA =====
                          actionButton(ns("change_lang_btn"), "EN / ES", class="btn-info btn-sm")
                   )
                 ),
                 plotlyOutput(ns("combined_radar_plot_dashboard"), height = "600px")
               )
      ),
      
      # --- PESTAÑA 3: COMPARATIVAS ---
      tabPanel("Comparative Supplier Performance",
               h4("Compare Supplier Performance"),
               wellPanel(
                 fluidRow(
                   column(2, uiOutput(ns("filter_year_comp_ui"))),
                   column(2, uiOutput(ns("filter_semester_comp_ui"))),
                   column(2, uiOutput(ns("filter_region_comp_ui"))),
                   column(2, uiOutput(ns("filter_country_comp_ui"))),
                   column(3, uiOutput(ns("filter_supplier_comp_ui"))),
                   column(1, actionButton(ns("btn_apply_comp_filters"), "Apply", class="btn-primary", style="margin-top:25px;"))
                 )
               ),
               hr(),
               wellPanel(
                 h5("Comparative Visualizations"),
                 fluidRow(
                   column(6, 
                          selectInput(ns("comp_metric_selector_plot"), "Select Metric to Visualize:",
                                      choices = c("Overall Achieved (%)" = "achieved_total_pct",
                                                  "Section A - Policy Commitments (%)" = "pct_seccion_a_compromisos_politicos",
                                                  "Section B - Due Diligence (%)" = "pct_seccion_b_debida_diligencia",
                                                  "Section C - Grievance Mechanism (%)" = "pct_seccion_c_mecanismos_queja",
                                                  "Section D - Management Capacity (%)" = "pct_seccion_d_capacidad_gestion"))
                   ),
                   column(3, 
                          radioButtons(ns("comp_plot_group_by"), "Group By:",
                                       choices = c("Supplier", "Country", "Region"),
                                       selected = "Supplier", inline = TRUE)
                   ),
                   column(3, 
                          radioButtons(ns("comp_sort_order"), "Sort Order:",
                                       choices = c("Highest to Lowest" = "desc", "Alphabetical" = "alpha"),
                                       selected = "desc", inline = TRUE)
                   )
                 ),
                 fluidRow(
                   column(12,
                          wellPanel(
                            h6("Comparative Performance by Group and Period"),
                            plotlyOutput(ns("comp_plot_grouped_bar_chart"), height="500px")
                          )
                   )
                 ),
                 fluidRow(
                   column(6,
                          wellPanel(
                            h6("Metric Trend per Group over Time"),
                            plotlyOutput(ns("comp_plot_metric_trend_per_j4"))
                          )
                   ),
                   column(6,
                          wellPanel(
                            h6("Distribution of Selected Metric"),
                            plotlyOutput(ns("comp_plot_metric_boxplot"))
                          )
                   )
                 )
               ),
               hr(),
               h5("Detailed Comparison Tables:"),
               wellPanel(
                 h6(strong("SCORE A. Policy Commitments")),
                 DTOutput(ns("comp_table_section_a"))
               ),
               wellPanel(
                 h6(strong("SCORE B. Human Rights Due Diligence")),
                 DTOutput(ns("comp_table_section_b"))
               ),
               wellPanel(
                 h6(strong("SCORE C. Grievance Mechanisms")),
                 DTOutput(ns("comp_table_section_c"))
               ),
               wellPanel(
                 h6(strong("SCORE D. Management's capacity")),
                 DTOutput(ns("comp_table_section_d"))
               )
      ),
      
      # --- PESTAÑA 4: MAPA GLOBAL ---
      tabPanel("Global Performance Map",
               wellPanel(
                 h4("Global Performance Map Filters"),
                 fluidRow(
                   column(3,
                          radioButtons(ns("map_view_type"), "Select Map View:",
                                       choices = c("View by Country" = "country",
                                                   "View by Supplier Location" = "supplier"),
                                       selected = "country", inline = TRUE)
                   ),
                   column(2, uiOutput(ns("map_filter_year_ui"))),
                   column(2, uiOutput(ns("map_filter_semester_ui"))),
                   column(5,
                          selectInput(ns("map_metric_selector"), "Select Metric to Display:",
                                      choices = c("Overall Average ACHIEVED (%)" = "achieved_total_pct",
                                                  "SCORE A. Policy Commitments" = "pct_seccion_a_compromisos_politicos",
                                                  "SCORE B. Human Rights Due Diligence" = "pct_seccion_b_debida_diligencia",
                                                  "SCORE C. Grievance Mechanisms" = "pct_seccion_c_mecanismos_queja",
                                                  "SCORE D. Management's capacity" = "pct_seccion_d_capacidad_gestion"))
                   )
                 ),
                 hr(),
                 plotlyOutput(ns("performance_world_map"), height = "600px")
               )
      )
    )
  )
}

dashboardServer <- function(id, con, current_user_id, current_user_role, current_user_name) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ===== INICIO: LÓGICA PARA CAMBIO DE IDIOMA =====
    current_lang <- reactiveVal("en") # Empezamos en inglés por defecto
    
    observeEvent(input$change_lang_btn, {
      if (current_lang() == "en") {
        current_lang("es")
      } else {
        current_lang("en")
      }
    })
    # ===== FIN: LÓGICA PARA CAMBIO DE IDIOMA =====
    
    j4_list_df_dashboard <- reactive({
      dbGetQuery(con, "SELECT u.id_us, u.usuario AS j4_nombre, jd.supplier, jd.country, jd.region
                           FROM usuarios u
                           LEFT JOIN j4_details jd ON u.id_us = jd.id_us
                           WHERE u.rol = 'J4' ORDER BY jd.supplier, u.usuario")
    })
    
    observe({
      shinyjs::toggle(id = "summary_supplier_details_panel", condition = input$summary_view_type == "supplier")
      shinyjs::toggle(id = "radar_supplier_details_panel", condition = input$radar_view_type == "supplier")
    })
    
    output$summary_main_selector_ui <- renderUI({
      view <- input$summary_view_type
      if (view == "supplier") {
        j4s <- j4_list_df_dashboard(); req(nrow(j4s) > 0)
        choices <- setNames(j4s$id_us, paste(j4s$supplier, "-", j4s$j4_nombre))
        selectInput(ns("selected_summary_item"), "Select Supplier:", choices = choices)
      } else {
        query <- sprintf("SELECT DISTINCT %s FROM j4_details WHERE %s IS NOT NULL AND %s <> '' ORDER BY %s", view, view, view, view)
        items <- dbGetQuery(con, query)[[view]]
        selectInput(ns("selected_summary_item"), paste("Select", Hmisc::capitalize(view), ":"), choices = items)
      }
    })
    
    output$summary_period_selector_ui <- renderUI({
      req(input$selected_summary_item)
      query <- if (input$summary_view_type == "supplier") {
        sprintf("SELECT DISTINCT year, semester FROM evaluaciones WHERE id_us = %d", as.integer(input$selected_summary_item))
      } else {
        field <- input$summary_view_type
        value <- input$selected_summary_item
        sprintf("SELECT DISTINCT e.year, e.semester FROM evaluaciones e JOIN j4_details jd ON e.id_us = jd.id_us WHERE jd.%s = '%s'", field, value)
      }
      data <- dbGetQuery(con, paste(query, "ORDER BY year DESC, semester DESC"))
      choices <- apply(data, 1, paste, collapse = " ")
      if (length(choices) > 0) selectInput(ns("selected_periods_summary"), "Select Period(s):", choices = choices, multiple = TRUE, selected = choices[1]) else p("No evaluation data.")
    })
    
    output$radar_main_selector_ui <- renderUI({
      view <- input$radar_view_type
      if (view == "supplier") {
        j4s <- j4_list_df_dashboard(); req(nrow(j4s) > 0)
        choices <- setNames(j4s$id_us, paste(j4s$supplier, "-", j4s$j4_nombre))
        selectInput(ns("selected_radar_item"), "Select Supplier:", choices = choices)
      } else {
        query <- sprintf("SELECT DISTINCT %s FROM j4_details WHERE %s IS NOT NULL AND %s <> '' ORDER BY %s", view, view, view, view)
        items <- dbGetQuery(con, query)[[view]]
        selectInput(ns("selected_radar_item"), paste("Select", Hmisc::capitalize(view), ":"), choices = items)
      }
    })
    output$radar_period_selector_ui <- renderUI({
      req(input$selected_radar_item)
      query <- if (input$radar_view_type == "supplier") {
        sprintf("SELECT DISTINCT year, semester FROM evaluaciones WHERE id_us = %d", as.integer(input$selected_radar_item))
      } else {
        field <- input$radar_view_type
        value <- input$selected_radar_item
        sprintf("SELECT DISTINCT e.year, e.semester FROM evaluaciones e JOIN j4_details jd ON e.id_us = jd.id_us WHERE jd.%s = '%s'", field, value)
      }
      data <- dbGetQuery(con, paste(query, "ORDER BY year DESC, semester DESC"))
      choices <- apply(data, 1, paste, collapse = " ")
      if (length(choices) > 0) selectInput(ns("selected_periods_radar"), "Select Period(s):", choices = choices, multiple = TRUE, selected = choices[1]) else p("No evaluation data.")
    })
    
    dashboard_data_filtered <- reactive({
      req(input$dashboard_tabs)
      tab <- input$dashboard_tabs
      
      view_type <- if (tab == "Overall Summary") input$summary_view_type else if (tab == "Radar Detail") input$radar_view_type else return(NULL)
      selected_item <- if (tab == "Overall Summary") input$selected_summary_item else if (tab == "Radar Detail") input$selected_radar_item else return(NULL)
      selected_periods <- if (tab == "Overall Summary") input$selected_periods_summary else if (tab == "Radar Detail") input$selected_periods_radar else return(NULL)
      
      req(view_type, selected_item, selected_periods)
      
      ys_pairs <- lapply(selected_periods, function(ys) strsplit(ys, " ")[[1]])
      conditions <- sapply(ys_pairs, function(p) sprintf("(e.year = '%s' AND e.semester = '%s')", p[1], p[2]))
      period_condition <- paste(conditions, collapse = " OR ")
      
      if (view_type == "supplier") {
        query <- sprintf("SELECT *, e.year || ' ' || e.semester AS year_semester_label FROM evaluaciones e WHERE e.id_us = %d AND (%s)", as.integer(selected_item), period_condition)
        return(dbGetQuery(con, query))
      } else { 
        avg_cols <- tbl_vars(dbGetQuery(con, "SELECT * FROM evaluaciones LIMIT 0"))
        avg_cols <- avg_cols[!avg_cols %in% c("id_evaluacion", "id_us", "year", "semester", "fecha_evaluacion", "year_semester_label")]
        select_avg <- paste0("AVG(e.", avg_cols, ") AS ", avg_cols, collapse = ", ")
        
        query <- sprintf("SELECT e.year, e.semester, %s
                               FROM evaluaciones e
                               JOIN j4_details jd ON e.id_us = jd.id_us
                               WHERE jd.%s = '%s' AND (%s)
                               GROUP BY e.year, e.semester
                               ORDER BY e.year, e.semester", select_avg, view_type, selected_item, period_condition)
        
        df <- dbGetQuery(con, query)
        if(nrow(df) > 0) df$year_semester_label <- paste(df$year, df$semester)
        return(df)
      }
    })
    
    selected_j4_details <- reactive({
      req(input$dashboard_tabs)
      tab <- input$dashboard_tabs
      view_type <- if (tab == "Overall Summary") input$summary_view_type else if (tab == "Radar Detail") input$radar_view_type else return(NULL)
      
      req(view_type == "supplier") 
      
      id_to_fetch <- if(tab == "Overall Summary") {req(input$selected_summary_item); as.integer(input$selected_summary_item)} else if (tab == "Radar Detail") {req(input$selected_radar_item); as.integer(input$selected_radar_item)} else { return(NULL) }
      dbGetQuery(con, sprintf("SELECT supplier, cluster, country, region FROM j4_details WHERE id_us = %d LIMIT 1", id_to_fetch))
    })
    
    render_detail_text <- function(value) if(length(value) == 1 && !is.na(value) && nzchar(value)) as.character(value) else "N/A"
    output$j4_detail_supplier_summary<-renderText({render_detail_text(selected_j4_details()$supplier)});output$j4_detail_cluster_summary<-renderText({render_detail_text(selected_j4_details()$cluster)});output$j4_detail_country_summary<-renderText({render_detail_text(selected_j4_details()$country)});output$j4_detail_region_summary<-renderText({render_detail_text(selected_j4_details()$region)});output$j4_detail_radar_supplier<-renderText({render_detail_text(selected_j4_details()$supplier)});output$j4_detail_radar_cluster<-renderText({render_detail_text(selected_j4_details()$cluster)});output$j4_detail_radar_country<-renderText({render_detail_text(selected_j4_details()$country)});output$j4_detail_radar_region<-renderText({render_detail_text(selected_j4_details()$region)})
    
    output$main_summary_table_dashboard <- renderDT({req(dashboard_data_filtered(), nrow(dashboard_data_filtered()) > 0); df<-dashboard_data_filtered()%>%select(`Year`=year,`Semester`=semester,`ACHIEVED (%)`=achieved_total_pct,`A. Policy (%)`=pct_seccion_a_compromisos_politicos,`B. Due Diligence (%)`=pct_seccion_b_debida_diligencia,`C. Grievance (%)`=pct_seccion_c_mecanismos_queja,`D. Capacity (%)`=pct_seccion_d_capacidad_gestion); datatable(df,options=list(dom='t',scrollX=T,autoWidth=F),rownames=F)})
    output$achieved_timeline_plot_dashboard <- renderPlotly({req(dashboard_data_filtered(),nrow(dashboard_data_filtered())>0);df<-dashboard_data_filtered();plot_ly(df,x=~year_semester_label,y=~achieved_total_pct,type='scatter',mode='lines+markers')%>%layout(xaxis=list(title="Period"),yaxis=list(title="ACHIEVED (%)",range=c(0,105)))})
    output$achieved_barchart_dashboard <- renderPlotly({req(dashboard_data_filtered(),nrow(dashboard_data_filtered())>0);df<-dashboard_data_filtered();plot_ly(df,x=~year_semester_label,y=~achieved_total_pct,type='bar')%>%layout(xaxis=list(title="Period"),yaxis=list(title="ACHIEVED (%)",range=c(0,105)))})
    output$sections_timeline_plot_dashboard <- renderPlotly({req(dashboard_data_filtered(),nrow(dashboard_data_filtered())>0);df_long<-dashboard_data_filtered()%>%select(year_semester_label,`A. Policy`=pct_seccion_a_compromisos_politicos,`B. Due Diligence`=pct_seccion_b_debida_diligencia,`C. Grievance`=pct_seccion_c_mecanismos_queja,`D. Capacity`=pct_seccion_d_capacidad_gestion)%>%pivot_longer(cols=-year_semester_label,names_to="Section",values_to="Percentage");plot_ly(df_long,x=~year_semester_label,y=~Percentage,color=~Section,type='scatter',mode='lines+markers')%>%layout(xaxis=list(title="Period"),yaxis=list(title="Percentage (%)",range=c(0,105)),legend=list(orientation='h',y=-0.3))})
    output$sections_barchart_dashboard <- renderPlotly({req(dashboard_data_filtered(),nrow(dashboard_data_filtered())>0);df_long<-dashboard_data_filtered()%>%select(year_semester_label,`A. Policy`=pct_seccion_a_compromisos_politicos,`B. Due Diligence`=pct_seccion_b_debida_diligencia,`C. Grievance`=pct_seccion_c_mecanismos_queja,`D. Capacity`=pct_seccion_d_capacidad_gestion)%>%pivot_longer(cols=-year_semester_label,names_to="Section",values_to="Percentage");plot_ly(df_long,x=~year_semester_label,y=~Percentage,color=~Section,type='bar')%>%layout(barmode='group',xaxis=list(title="Period"),yaxis=list(title="Percentage (%)",range=c(0,105)),legend=list(orientation='h',y=-0.3))})
    
    output$radar_summary_tables_dashboard_ui<-renderUI({req(dashboard_data_filtered(),nrow(dashboard_data_filtered())>0);ui_elements<-lapply(seq_len(nrow(dashboard_data_filtered())),function(i){ys_label<-dashboard_data_filtered()$year_semester_label[i];column(4,wellPanel(h5(paste("Metrics for:",ys_label)),DTOutput(ns(paste0("radar_table_",i))))) });do.call(fluidRow,ui_elements)})
    
    observe({
      req(dashboard_data_filtered(), nrow(dashboard_data_filtered()) > 0)
      data_eval_radar <- dashboard_data_filtered()
      
      # Obtiene las etiquetas traducidas para la tabla
      current_table_labels <- sapply(radar_metrics_ordered_keys, function(key) {
        label_translations[[key]][[current_lang()]]
      }, USE.NAMES = FALSE)
      
      for (i in seq_len(nrow(data_eval_radar))) {
        local({
          my_i <- i
          period_data <- data_eval_radar[my_i, ]
          output[[paste0("radar_table_", my_i)]] <- renderDT({
            metrics_values <- sapply(radar_metrics_ordered_cols, function(col) period_data[[col]], USE.NAMES = FALSE)
            df_m_summary <- data.frame(Metric = current_table_labels, `Achieved (%)` = round(metrics_values, 2), check.names = FALSE)
            datatable(df_m_summary, rownames = FALSE, options = list(dom = 't', paging = FALSE, scrollY = "200px"))
          })
        })
      }
    })
    
    output$combined_radar_plot_dashboard <- renderPlotly({
      req(dashboard_data_filtered(), nrow(dashboard_data_filtered()) > 0)
      d <- dashboard_data_filtered()
      
      # Obtiene las etiquetas traducidas para el gráfico de radar
      current_theta_labels <- sapply(radar_metrics_ordered_keys, function(key) {
        label_translations[[key]][[current_lang()]]
      }, USE.NAMES = FALSE)
      
      blue_palette <- c("#0073C2", "#00A9E0", "#63B5E5", "#A8D5F5", "#005A9C")
      fig <- plot_ly(type = 'scatterpolar', fill = 'toself', mode = 'lines+markers')
      
      for(i in 1:nrow(d)){
        p <- d[i,]
        # Usa las columnas de datos correctas
        r_values <- sapply(radar_metrics_ordered_cols, function(c) p[[c]], USE.NAMES = FALSE)
        
        color_for_trace <- blue_palette[((i - 1) %% length(blue_palette)) + 1]
        
        rgb_val <- col2rgb(color_for_trace)
        color_for_fill <- sprintf('rgba(%s, %s, %s, 0.4)', rgb_val[1], rgb_val[2], rgb_val[3])
        
        fig <- fig %>% add_trace(
          r = c(r_values, r_values[1]),
          # Usa las etiquetas traducidas
          theta = c(current_theta_labels, current_theta_labels[1]),
          name = p$year_semester_label,
          fillcolor = color_for_fill,
          line = list(color = color_for_trace), 
          marker = list(color = color_for_trace, size = 8)
        )
      }
      
      fig %>% layout(
        polar = list(
          radialaxis = list(visible = TRUE, range = c(0, 100), angle = 90, tickangle = 90),
          angularaxis = list(direction = "clockwise", tickfont = list(size = 10))
        ),
        showlegend = TRUE,
        legend = list(orientation = "h", x = 0.5, xanchor = 'center', y = -0.1),
        font = list(family = "Arial, sans-serif"),
        paper_bgcolor='rgba(0,0,0,0)',
        plot_bgcolor='rgba(0,0,0,0)'
      )
    })
    
    # --- Lógica de la pestaña de comparativas (sin cambios) ---
    comp_all_j4_details<-reactive({dbGetQuery(con,"SELECT u.id_us,jd.supplier,u.usuario,jd.region,jd.country,e.year,e.semester FROM evaluaciones e JOIN usuarios u ON e.id_us=u.id_us LEFT JOIN j4_details jd ON u.id_us=jd.id_us WHERE u.rol='J4' GROUP BY u.id_us,jd.supplier,u.usuario,jd.region,jd.country,e.year,e.semester ORDER BY jd.region, jd.country, jd.supplier,u.usuario")})
    output$filter_year_comp_ui<-renderUI({c<-sort(unique(na.omit(comp_all_j4_details()$year)),decreasing=T);selectInput(ns("filter_year_comp"),"Year:",choices=c,multiple=T)})
    output$filter_semester_comp_ui<-renderUI({selectInput(ns("filter_semester_comp"),"Semester:",choices=c("S1","S2"),multiple=T)})
    output$filter_region_comp_ui<-renderUI({selectInput(ns("filter_region_comp"),"Region:",choices=sort(unique(na.omit(comp_all_j4_details()$region))),multiple=T)})
    output$filter_country_comp_ui<-renderUI({d<-if(!is.null(input$filter_region_comp))comp_all_j4_details()%>%filter(region%in%input$filter_region_comp)else comp_all_j4_details();selectInput(ns("filter_country_comp"),"Country:",choices=sort(unique(na.omit(d$country))),multiple=T)})
    
    output$filter_supplier_comp_ui<-renderUI({
      d <- comp_all_j4_details()
      if(!is.null(input$filter_region_comp) && length(input$filter_region_comp) > 0) d <- d %>% filter(region %in% input$filter_region_comp)
      if(!is.null(input$filter_country_comp) && length(input$filter_country_comp) > 0) d <- d %>% filter(country %in% input$filter_country_comp)
      
      req(nrow(d) > 0)
      
      choices_df <- d %>%
        mutate(label = paste(
          ifelse(is.na(region) | region == "", "N/A", region),
          ifelse(is.na(country) | country == "", "N/A", country),
          ifelse(is.na(supplier) | supplier == "", usuario, supplier),
          sep = " - ")
        ) %>%
        select(id_us, label) %>%
        distinct() %>%
        arrange(label)
      
      choices_list <- setNames(choices_df$id_us, choices_df$label)
      
      selectInput(ns("filter_supplier_comp"),"Supplier:", choices = choices_list, multiple = TRUE)
    })
    
    comparative_data_r<-eventReactive(input$btn_apply_comp_filters,{b<-"SELECT u.id_us,jd.supplier,u.usuario AS j4_name,jd.region,jd.country,e.year,e.semester,e.achieved_total_pct,e.pct_seccion_a_compromisos_politicos,e.pct_seccion_b_debida_diligencia,e.pct_seccion_c_mecanismos_queja,e.pct_seccion_d_capacidad_gestion FROM evaluaciones e JOIN usuarios u ON e.id_us=u.id_us LEFT JOIN j4_details jd ON u.id_us=jd.id_us WHERE u.rol='J4'";c<-list();a<-function(f,v,n=F)if(length(v)>0)sprintf("%s IN (%s)",f,if(n)paste(v,collapse=",")else paste0("'",gsub("'","''",v),"'",collapse=","));c$y<-a("e.year",input$filter_year_comp);c$s<-a("e.semester",input$filter_semester_comp);c$r<-a("jd.region",input$filter_region_comp);c$c<-a("jd.country",input$filter_country_comp);c$p<-a("e.id_us",input$filter_supplier_comp,n=T);q<-paste(b,if(length(Filter(Negate(is.null),c))>0)"AND"else"",paste(Filter(Negate(is.null),c),collapse=" AND "));dbGetQuery(con,paste(q,"ORDER BY jd.supplier,e.year,e.semester"))},ignoreNULL=F)
    
    comp_plot_data <- reactive({
      req(nrow(comparative_data_r()) > 0, input$comp_plot_group_by)
      group_var <- input$comp_plot_group_by
      df <- comparative_data_r()
      
      if (group_var == "Supplier") {
        df %>%
          mutate(group_label = paste(region, country, supplier, sep=" - "), period_label = paste(year, semester))
      } else if (group_var == "Country") {
        df %>%
          filter(!is.na(country) & country != "") %>%
          group_by(country, year, semester) %>%
          summarise(across(where(is.numeric), ~mean(.x, na.rm = TRUE)), .groups = 'drop') %>%
          mutate(group_label = country, period_label = paste(year, semester))
      } else {
        df %>%
          filter(!is.na(region) & region != "") %>%
          group_by(region, year, semester) %>%
          summarise(across(where(is.numeric), ~mean(.x, na.rm = TRUE)), .groups = 'drop') %>%
          mutate(group_label = region, period_label = paste(year, semester))
      }
    })
    
    output$comp_plot_grouped_bar_chart<-renderPlotly({
      req(nrow(comp_plot_data()) > 0, input$comp_metric_selector_plot, input$comp_sort_order)
      d <- comp_plot_data() %>% filter(!is.na(.data[[input$comp_metric_selector_plot]]))
      
      if (input$comp_sort_order == "desc") {
        d_avg <- d %>%
          group_by(group_label) %>%
          summarise(avg_metric = mean(.data[[input$comp_metric_selector_plot]], na.rm = TRUE)) %>%
          arrange(desc(avg_metric))
        d$group_label <- factor(d$group_label, levels = d_avg$group_label)
      } else {
        d$group_label <- factor(d$group_label, levels = sort(unique(d$group_label)))
      }
      
      m<-c("Overall Achieved (%)"="achieved_total_pct","Section A - Policy Commitments (%)"="pct_seccion_a_compromisos_politicos","Section B - Due Diligence (%)"="pct_seccion_b_debida_diligencia","Section C - Grievance Mechanism (%)"="pct_seccion_c_mecanismos_queja","Section D - Management Capacity (%)"="pct_seccion_d_capacidad_gestion")
      t<-names(m[m==input$comp_metric_selector_plot])
      
      plot_ly(d,x=~group_label,y=~.data[[input$comp_metric_selector_plot]],color=~period_label,type='bar',text=~sprintf("%.1f%%",.data[[input$comp_metric_selector_plot]]),textposition='none',hoverinfo='text',hovertext=~paste(group_label,"<br>",period_label,"<br>",sprintf("%.1f%%",.data[[input$comp_metric_selector_plot]]))) %>%
        layout(xaxis=list(title=input$comp_plot_group_by,tickangle=-45),
               yaxis=list(title="Achieved (%)",range=c(0,105)),
               barmode='group',
               legend=list(orientation='h', y=1.1, x=0.5, xanchor='center', yanchor='bottom'))
    })
    
    output$comp_plot_metric_trend_per_j4<-renderPlotly({
      req(nrow(comp_plot_data()) > 0, input$comp_metric_selector_plot)
      d <- comp_plot_data() %>% mutate(period_label = factor(period_label, ordered = TRUE))
      plot_ly(d, x=~period_label, y=~.data[[input$comp_metric_selector_plot]], color=~group_label, type='scatter', mode='lines+markers') %>%
        layout(xaxis=list(title="Period"), yaxis=list(title="Metric Value (%)", range=c(0, 105)), legend=list(orientation='h', y=-0.3))
    })
    
    output$comp_plot_metric_boxplot <- renderPlotly({
      req(nrow(comp_plot_data()) > 0, input$comp_metric_selector_plot)
      d <- comp_plot_data()
      plot_ly(d, y=~.data[[input$comp_metric_selector_plot]], color=~group_label, type="box", boxpoints="all", jitter=0.3) %>%
        layout(xaxis=list(title=input$comp_plot_group_by), yaxis=list(title="Metric Value (%)", range=c(0,105)))
    })
    
    render_comp_tbl<-function(d,c,n){
      if(is.null(d)||nrow(d)==0)return(datatable(data.frame(Message="No data to display. Please select filters and click 'Apply'.")));
      df<-d%>%select(Supplier=supplier,Region=region,Country=country,Year=year,Semester=semester,!!n:=all_of(c));
      datatable(df,rownames=F,filter='top',extensions='Buttons',
                options=list(dom='Bfrtip',buttons=c('copy','csv','excel'),scrollX=T,lengthMenu = list(c(10, 25, 50, -1), c('10', '25', '50', 'All')),pageLength = 10))
    };
    output$comp_table_section_a<-renderDT({render_comp_tbl(comparative_data_r(),"pct_seccion_a_compromisos_politicos","Section A (%)")});
    output$comp_table_section_b<-renderDT({render_comp_tbl(comparative_data_r(),"pct_seccion_b_debida_diligencia","Section B (%)")});
    output$comp_table_section_c<-renderDT({render_comp_tbl(comparative_data_r(),"pct_seccion_c_mecanismos_queja","Section C (%)")});
    output$comp_table_section_d<-renderDT({render_comp_tbl(comparative_data_r(),"pct_seccion_d_capacidad_gestion","Section D (%)")})
    
    # --- Lógica para la pestaña del mapa global (sin cambios) ---
    output$map_filter_year_ui <- renderUI({
      years <- dbGetQuery(con, "SELECT DISTINCT year FROM evaluaciones ORDER BY year DESC")$year
      selectInput(ns("map_year"), "Filter by Year:", choices = c("All", years), selected = "All")
    })
    
    output$map_filter_semester_ui <- renderUI({
      semesters <- dbGetQuery(con, "SELECT DISTINCT semester FROM evaluaciones ORDER BY semester")$semester
      selectInput(ns("map_semester"), "Filter by Semester:", choices = c("All", semesters), selected = "All")
    })
    
    output$performance_world_map <- renderPlotly({
      req(input$map_metric_selector, input$map_view_type, input$map_year, input$map_semester)
      
      metric_col <- input$map_metric_selector
      view_type <- input$map_view_type
      
      where_clauses <- list()
      params <- list()
      
      if (input$map_year != "All") {
        where_clauses <- c(where_clauses, "e.year = ?")
        params <- c(params, list(input$map_year))
      }
      if (input$map_semester != "All") {
        where_clauses <- c(where_clauses, "e.semester = ?")
        params <- c(params, list(input$map_semester))
      }
      
      if (view_type == "country") {
        country_where_clauses <- c("jd.country IS NOT NULL", "jd.country <> ''", paste0("e.", metric_col, " IS NOT NULL"), where_clauses)
        where_sql <- paste(country_where_clauses, collapse = " AND ")
        
        query <- sprintf(
          "SELECT jd.country, AVG(e.%s) as metric_value FROM evaluaciones e JOIN j4_details jd ON e.id_us=jd.id_us WHERE %s GROUP BY jd.country",
          metric_col, where_sql
        )
        
        df_map <- dbGetQuery(con, sqlInterpolate(con, query, .dots = params))
        req(nrow(df_map) > 0)
        
        blue_colorscale <- list(c(0, "red"), c(0.5, "yellow"), c(1, "green"))
        
        plot_ly(df_map, type='choropleth', locations=~country, locationmode='country names',
                z=~metric_value, text=~paste(country,'<br>',sprintf("%.2f%%",metric_value)),
                colorscale=blue_colorscale, zmin=0, zmax=100,
                colorbar=list(title="Avg Perf.")) %>%
          layout(title = "Global Performance by Country", 
                 geo=list(showframe=F,showcoastlines=T,projection=list(type='natural earth')))
        
      } else { 
        supplier_where_clauses <- c("j.latitude IS NOT NULL", "j.longitude IS NOT NULL", paste0("e.", metric_col, " IS NOT NULL"), where_clauses)
        where_sql <- paste(supplier_where_clauses, collapse = " AND ")
        
        query <- sprintf(
          "SELECT u.usuario, j.supplier, j.country, j.region, j.latitude, j.longitude, e.%s AS metric_value 
           FROM evaluaciones e 
           JOIN usuarios u ON e.id_us=u.id_us 
           JOIN j4_details j ON e.id_us=j.id_us 
           WHERE %s",
          metric_col, where_sql
        )
        
        df_map <- dbGetQuery(con, sqlInterpolate(con, query, .dots = params))
        req(nrow(df_map) > 0)
        
        df_map <- df_map %>% mutate(
          color = case_when(
            metric_value >= 70 ~ "green",  # Azul oscuro
            metric_value >= 30 ~ "yellow",  # Azul medio
            TRUE ~ "red"              # Azul claro
          ),
          hover = paste("<b>Supplier:</b>", supplier, "<br><b>Perf:</b>", sprintf("%.2f%%", metric_value))
        )
        
        plot_ly(df_map, lon=~longitude, lat=~latitude, type='scattergeo', mode='markers', text=~hover, hoverinfo='text',
                marker=list(color=~color, size=10, opacity=0.8)) %>%
          layout(title = "Global Supplier Performance", 
                 geo=list(scope='world', projection=list(type='natural earth'), showland=T, landcolor='rgb(243,243,243)', countrycolor='rgb(204,204,204)'))
      }
    })
  })
}