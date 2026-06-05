# =================================================================================
# 2.fulldata.R (Versión 4.0 - Layout Corregido)
# Se ajusta la UI para asegurar que todo el contenido se ajuste al
# ancho de la página, eliminando el desbordamiento horizontal.
# =================================================================================
library(shiny)
library(DT)
library(dplyr)
library(DBI)

fullDataUI <- function(id) {
  ns <- NS(id)
  tagList(
    # Panel de título para consistencia
    wellPanel(class = "module-title-panel", 
              h3(strong("Full Data View & Export"))
    ),
    
    # Panel de filtros
    wellPanel(
      h4("Data Filters"),
      fluidRow(
        column(2, selectInput(ns("filter_year_fd"), "Year:", choices = NULL, multiple = TRUE)), 
        column(2, selectInput(ns("filter_semester_fd"), "Semester:", choices = NULL, multiple = TRUE)), 
        column(3, selectInput(ns("filter_supplier_fd"), "Supplier (J4):", choices = NULL, multiple = TRUE)), 
        column(2, selectInput(ns("filter_country_fd"), "Country:", choices = NULL, multiple = TRUE)), 
        column(2, selectInput(ns("filter_region_fd"), "Region:", choices = NULL, multiple = TRUE)), 
        column(1, actionButton(ns("btn_apply_filters_fd"), "Apply", class="btn-primary", style="margin-top:25px;"))
      )
    ),
    
    hr(),
    
    # (CAMBIO) Envolver la tabla en una fila y columna para que respete el layout fluido
    fluidRow(
      column(12,
             DTOutput(ns("tbl_full_data_display"))
      )
    )
  )
}

fullDataServer <- function(id, con) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Lógica del servidor (sin cambios, ya es correcta)
    observe({
      years_avail <- dbGetQuery(con, "SELECT DISTINCT year FROM evaluaciones ORDER BY year DESC")$year
      semesters_avail <- dbGetQuery(con, "SELECT DISTINCT semester FROM evaluaciones ORDER BY semester")$semester
      
      j4_details_data <- dbGetQuery(con, "SELECT u.id_us, u.usuario, jd.supplier, jd.country, jd.region 
                                            FROM j4_details jd JOIN usuarios u ON jd.id_us = u.id_us 
                                            ORDER BY jd.supplier")
      
      updateSelectInput(session, "filter_year_fd", choices = years_avail, selected = years_avail)
      updateSelectInput(session, "filter_semester_fd", choices = semesters_avail, selected = semesters_avail)
      
      choices_supplier <- setNames(j4_details_data$id_us, paste(j4_details_data$supplier, "-", j4_details_data$usuario))
      updateSelectInput(session, "filter_supplier_fd", choices = choices_supplier) 
      
      countries_avail <- unique(na.omit(j4_details_data$country))
      updateSelectInput(session, "filter_country_fd", choices = countries_avail)
      
      regions_avail <- unique(na.omit(j4_details_data$region))
      updateSelectInput(session, "filter_region_fd", choices = regions_avail)
    })
    
    filtered_data_fd <- eventReactive(input$btn_apply_filters_fd, {
      base_query <- "SELECT jd.supplier, jd.cluster, jd.country, jd.region,
                           e.year, e.semester, e.score, e.achieved_total_pct,
                           e.pct_seccion_a_compromisos_politicos, e.pct_a1_declaracion_ddhh, e.pct_a2_convenios_oit,
                           e.pct_seccion_b_debida_diligencia, e.pct_b1_identificacion_impactos, e.pct_b2_evaluacion_impactos,
                           e.pct_b3_integracion_plan_accion, e.pct_b4_seguimiento_ddhh, e.pct_b5_comunicacion_ddhh,
                           e.pct_seccion_c_mecanismos_queja, e.pct_c1_mecanismos_eficientes,
                           e.pct_seccion_d_capacidad_gestion, e.pct_d1_equipo_implementacion, e.pct_d2_presupuesto_implementacion,
                           e.pct_d3_mecanismos_aplicacion_control, e.pct_d4_formacion_ddhh,
                           e.fecha_evaluacion
                      FROM evaluaciones e
                      JOIN usuarios u ON e.id_us = u.id_us
                      LEFT JOIN j4_details jd ON e.id_us = jd.id_us"
      
      conditions <- c() 
      
      add_condition <- function(field, values, is_numeric = FALSE) {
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
      
      year_cond <- add_condition("e.year", input$filter_year_fd)
      if (!is.null(year_cond)) conditions <- c(conditions, year_cond)
      
      semester_cond <- add_condition("e.semester", input$filter_semester_fd)
      if (!is.null(semester_cond)) conditions <- c(conditions, semester_cond)
      
      supplier_cond <- add_condition("e.id_us", input$filter_supplier_fd, is_numeric = TRUE) 
      if (!is.null(supplier_cond)) conditions <- c(conditions, supplier_cond)
      
      country_cond <- add_condition("jd.country", input$filter_country_fd)
      if (!is.null(country_cond)) conditions <- c(conditions, country_cond)
      
      region_cond <- add_condition("jd.region", input$filter_region_fd)
      if (!is.null(region_cond)) conditions <- c(conditions, region_cond)
      
      if (length(conditions) > 0) {
        final_query <- paste(base_query, "WHERE", paste(conditions, collapse = " AND "))
      } else {
        final_query <- base_query
      }
      final_query <- paste(final_query, "ORDER BY jd.supplier, e.year DESC, e.semester")
      
      tryCatch({
        dbGetQuery(con, final_query)
      }, error = function(e) {
        showNotification(paste("Error executing full data query:", e$message), type = "error")
        return(data.frame()) 
      })
      
    }, ignoreNULL = FALSE) 
    
    output$tbl_full_data_display <- renderDT({
      data_to_show <- filtered_data_fd()
      req(data_to_show) 
      
      display_names_map <- c(
        "supplier" = "SUPPLIER",
        "cluster" = "CLUSTER",
        "country" = "COUNTRY",
        "region" = "REGION",
        "year" = "YEAR",
        "semester" = "SEMESTER",
        "score" = "SCORE",
        "achieved_total_pct" = "ACHIEVED",
        "pct_seccion_a_compromisos_politicos" = "A. Policy Commitments",
        "pct_a1_declaracion_ddhh" = "A.1 Universal Declaration of Human Rights",
        "pct_a2_convenios_oit" = "A.2 ILO Fundamental Conventions",
        "pct_seccion_b_debida_diligencia" = "B. Human Rights Due Diligence",
        "pct_b1_identificacion_impactos" = "B.1 Identification of impacts",
        "pct_b2_evaluacion_impactos" = "B.2 Assessment of impacts",
        "pct_b3_integracion_plan_accion" = "B.3 Integration / Action Plan",
        "pct_b4_seguimiento_ddhh" = "B.4 Monitoring",
        "pct_b5_comunicacion_ddhh" = "B.5 Communication",
        "pct_seccion_c_mecanismos_queja" = "C. Grievance Mechanism",
        "pct_c1_mecanismos_eficientes" = "C.1 Efficient mechanisms",
        "pct_seccion_d_capacidad_gestion" = "D. Management's capacity",
        "pct_d1_equipo_implementacion" = "D.1 Implementation team",
        "pct_d2_presupuesto_implementacion" = "D.2 Budget assigned",
        "pct_d3_mecanismos_aplicacion_control" = "D.3 Application/control mechanisms",
        "pct_d4_formacion_ddhh" = "D.4 HR Training",
        "fecha_evaluacion" = "DATE"
      )
      
      current_data_colnames <- colnames(data_to_show)
      cols_to_keep_from_db <- intersect(current_data_colnames, names(display_names_map))
      
      if(length(cols_to_keep_from_db) > 0){
        data_for_dt <- data_to_show[, cols_to_keep_from_db, drop = FALSE]
        # Renombrar usando el mapa
        colnames(data_for_dt) <- display_names_map[cols_to_keep_from_db]
      } else {
        data_for_dt <- data.frame(Message="No columns to display based on map.")
      }
      
      datatable(data_for_dt,
                rownames = FALSE,
                filter = 'top', 
                extensions = c('Buttons', 'ColReorder', 'FixedHeader'),
                options = list(
                  dom = 'Bfrtip', 
                  buttons = list(
                    list(extend = 'copy', text = 'Copy'),
                    list(extend = 'csv', text = 'CSV', filename = paste0("HyR_FullData_", Sys.Date())),
                    list(extend = 'excel', text = 'Excel', filename = paste0("HyR_FullData_", Sys.Date())),
                    list(extend = 'pdf', text = 'PDF', filename = paste0("HyR_FullData_", Sys.Date()), orientation = 'landscape', pageSize = 'A0'),
                    list(extend = 'print', text = 'Print')
                  ),
                  colReorder = TRUE, 
                  fixedHeader = TRUE, 
                  pageLength = 15,
                  lengthMenu = c(15, 25, 50, 100, -1), 
                  scrollX = TRUE, 
                  autoWidth = FALSE, 
                  columnDefs = list(list(width = '180px', targets = '_all')) 
                ))
    })
  })
}