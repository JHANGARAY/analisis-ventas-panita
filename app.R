install.packages(c("shiny", "shinydashboard", "readxl", "dplyr", "ggplot2", "plotly", "scales"))

library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(scales)

# ==============================================================================
# 1. CARGA Y PREPARACIÓN DE DATOS
# ==============================================================================
# Asegúrate de que 'DATA VENTAS.xlsx' esté en tu directorio de trabajo (getwd())
datos <- read_excel("DATA VENTAS.xlsx", sheet = "Hoja1")

# Orden cronológico correcto de los meses (incluyendo 'SETIEMBRE' como figura en tu Excel)
orden_meses <- c("ENERO", "FEBRERO", "MARZO", "ABRIL", "MAYO", "JUNIO",
                 "JULIO", "AGOSTO", "SETIEMBRE", "OCTUBRE", "NOVIEMBRE", "DICIEMBRE")

datos <- datos %>%
  mutate(
    Mes = factor(toupper(trimws(Mes)), levels = orden_meses),
    Año = as.integer(Año),
    Tienda = as.character(Tienda)
  )

# ==============================================================================
# 2. INTERFAZ DE USUARIO (UI)
# ==============================================================================
ui <- dashboardPage(
  skin = "yellow",
  dashboardHeader(title = "Dashboard Comercial - Panita", titleWidth = 300),
  
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("Resumen y Evolución Anual (P1 - P4)", tabName = "anual", icon = icon("chart-line")),
      menuItem("Estacionalidad y Tickets (P5)", tabName = "mensual", icon = icon("calendar-alt")),
      menuItem("Rentabilidad y Margen (P6 - P7)", tabName = "rentabilidad", icon = icon("coins")),
      menuItem("Correlaciones y Desempeño (P8 - P10)", tabName = "relaciones", icon = icon("project-diagram"))
    ),
    hr(),
    h4("  Filtros Interactivos", style = "padding-left: 15px; font-weight: bold;"),
    selectInput(
      inputId = "filtro_tienda",
      label = "Seleccionar Tienda:",
      choices = c("Todas" = "TODAS", sort(unique(datos$Tienda))),
      selected = "TODAS"
    ),
    checkboxGroupInput(
      inputId = "filtro_anio",
      label = "Seleccionar Años:",
      choices = sort(unique(datos$Año)),
      selected = sort(unique(datos$Año))
    )
  ),
  
  dashboardBody(
    # Tarjetas KPI globales en la parte superior
    fluidRow(
      valueBoxOutput("kpi_ventas", width = 3),
      valueBoxOutput("kpi_crecimiento", width = 3),
      valueBoxOutput("kpi_ticket", width = 3),
      valueBoxOutput("kpi_margen", width = 3)
    ),
    
    tabItems(
      # ------------------------------------------------------------------------
      # PESTAÑA 1: PREGUNTAS 1, 2, 3 Y 4
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "anual",
        fluidRow(
          box(
            title = "1. Evolución de Ventas Anuales (Monto)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q1_ventas", height = 300),
            footer = textOutput("txt_q1")
          ),
          box(
            title = "2. Crecimiento Interanual en Ventas (Variación %)",
            status = "success", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q2_crecimiento", height = 300),
            footer = textOutput("txt_q2")
          )
        ),
        fluidRow(
          box(
            title = "3. Evolución de Cantidad de Operaciones",
            status = "info", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q3_cantidad", height = 300),
            footer = textOutput("txt_q3")
          ),
          box(
            title = "4. Evolución del Ticket Promedio Anual (Monto / Cantidad)",
            status = "warning", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q4_ticket_anual", height = 300),
            footer = textOutput("txt_q4")
          )
        )
      ),
      
      # ------------------------------------------------------------------------
      # PESTAÑA 2: PREGUNTA 5
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "mensual",
        fluidRow(
          box(
            title = "5. Ticket Promedio Mensual (Identificación de Máximos y Mínimos)",
            status = "warning", solidHeader = TRUE, width = 12,
            plotlyOutput("plot_q5_ticket_mensual", height = 420),
            footer = textOutput("txt_q5")
          )
        )
      ),
      
      # ------------------------------------------------------------------------
      # PESTAÑA 3: PREGUNTAS 6 Y 7
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "rentabilidad",
        fluidRow(
          box(
            title = "6. Evolución de la Utilidad Bruta Anual",
            status = "success", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q6_utilidad", height = 350),
            footer = textOutput("txt_q6")
          ),
          box(
            title = "7. Porcentaje de Margen Bruto Anual (Utilidad Bruta / Ventas)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q7_margen", height = 350),
            footer = textOutput("txt_q7")
          )
        )
      ),
      
      # ------------------------------------------------------------------------
      # PESTAÑA 4: PREGUNTAS 8, 9 Y 10
      # ------------------------------------------------------------------------
      tabItem(
        tabName = "relaciones",
        fluidRow(
          box(
            title = "8. Relación entre Ticket Promedio y Monto de Ventas (Correlación)",
            status = "info", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q8_correlacion", height = 330),
            footer = textOutput("txt_q8")
          ),
          box(
            title = "10. Crecimiento de Ventas vs. Rentabilidad (Margen Bruto %)",
            status = "danger", solidHeader = TRUE, width = 6,
            plotlyOutput("plot_q10_ventas_margen", height = 330),
            footer = textOutput("txt_q10")
          )
        ),
        fluidRow(
          box(
            title = "9. Desempeño Comercial por Mes (Ventas vs. Utilidad Bruta)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotlyOutput("plot_q9_mejores_meses", height = 350),
            footer = textOutput("txt_q9")
          )
        )
      )
    )
  )
)

# ==============================================================================
# 3. LÓGICA DEL SERVIDOR (SERVER)
# ==============================================================================
server <- function(input, output) {
  
  # Datos filtrados reactivamente
  datos_filtrados <- reactive({
    req(input$filtro_anio)
    df <- datos %>% filter(Año %in% input$filtro_anio)
    if (input$filtro_tienda != "TODAS") {
      df <- df %>% filter(Tienda == input$filtro_tienda)
    }
    df
  })
  
  # Resumen agrupado por Año (cálculo ponderado real de Ticket y Margen)
  resumen_anual <- reactive({
    datos_filtrados() %>%
      group_by(Año) %>%
      summarise(
        Monto = sum(Monto, na.rm = TRUE),
        Cantidad = sum(Cantidad, na.rm = TRUE),
        Utilidad = sum(Utilidada_bruta, na.rm = TRUE),
        Ticket_Prom = Monto / Cantidad,
        Margen_Pct = (Utilidad / Monto) * 100,
        .groups = "drop"
      ) %>%
      arrange(Año) %>%
      mutate(
        Var_Ventas_Pct = (Monto - lag(Monto)) / lag(Monto) * 100
      )
  })
  
  # Resumen agrupado por Mes
  resumen_mensual <- reactive({
    datos_filtrados() %>%
      group_by(Mes) %>%
      summarise(
        Monto = sum(Monto, na.rm = TRUE),
        Cantidad = sum(Cantidad, na.rm = TRUE),
        Utilidad = sum(Utilidada_bruta, na.rm = TRUE),
        Ticket_Prom = Monto / Cantidad,
        Margen_Pct = (Utilidad / Monto) * 100,
        .groups = "drop"
      ) %>%
      arrange(Mes)
  })
  
  # --- KPIs SUPERIORES ---
  output$kpi_ventas <- renderValueBox({
    total_v <- sum(datos_filtrados()$Monto, na.rm = TRUE)
    valueBox(
      value = dollar(total_v, prefix = "S/ ", big.mark = ","),
      subtitle = "Ventas Totales Acumuladas",
      icon = icon("sack-dollar"),
      color = "blue"
    )
  })
  
  output$kpi_crecimiento <- renderValueBox({
    df <- resumen_anual() %>% filter(!is.na(Var_Ventas_Pct))
    if (nrow(df) > 0) {
      mejor <- df %>% slice_max(Var_Ventas_Pct, n = 1)
      val <- paste0(round(mejor$Var_Ventas_Pct, 1), "% (", mejor$Año, ")")
    } else {
      val <- "N/A (Seleccione >1 año)"
    }
    valueBox(
      value = val,
      subtitle = "Mayor Crecimiento Anual",
      icon = icon("arrow-trend-up"),
      color = "green"
    )
  })
  
  output$kpi_ticket <- renderValueBox({
    df <- datos_filtrados()
    t_prom <- sum(df$Monto, na.rm = TRUE) / sum(df$Cantidad, na.rm = TRUE)
    valueBox(
      value = dollar(t_prom, prefix = "S/ ", accuracy = 0.01),
      subtitle = "Ticket Promedio General",
      icon = icon("receipt"),
      color = "yellow"
    )
  })
  
  output$kpi_margen <- renderValueBox({
    df <- datos_filtrados()
    m_prom <- (sum(df$Utilidada_bruta, na.rm = TRUE) / sum(df$Monto, na.rm = TRUE)) * 100
    valueBox(
      value = paste0(round(m_prom, 2), "%"),
      subtitle = "Margen Bruto Global",
      icon = icon("percent"),
      color = "purple"
    )
  })
  
  # --- PREGUNTA 1: EVOLUCIÓN DE VENTAS ANUALES ---
  output$plot_q1_ventas <- renderPlotly({
    df <- resumen_anual()
    p <- ggplot(df, aes(x = factor(Año), y = Monto, group = 1,
                        text = paste0("Año: ", Año, "<br>Ventas: S/ ", comma(Monto, accuracy = 0.01)))) +
      geom_col(fill = "#2c3e50", width = 0.55) +
      geom_line(color = "#e67e22", linewidth = 1) +
      geom_point(color = "#e67e22", size = 3) +
      scale_y_continuous(labels = label_number(prefix = "S/ ", scale_cut = cut_short_scale())) +
      labs(x = "Año", y = "Monto de Ventas") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q1 <- renderText({
    df <- resumen_anual()
    paste0("Indicador: Monto total de ventas. En el periodo seleccionado pasa de S/ ",
           comma(first(df$Monto)), " (", first(df$Año), ") a S/ ",
           comma(last(df$Monto)), " (", last(df$Año), ").")
  })
  
  # --- PREGUNTA 2: MAYOR CRECIMIENTO EN VENTAS ---
  output$plot_q2_crecimiento <- renderPlotly({
    df <- resumen_anual() %>% filter(!is.na(Var_Ventas_Pct))
    validate(need(nrow(df) > 0, "Selecciona al menos 2 años para calcular variación interanual."))
    
    p <- ggplot(df, aes(x = factor(Año), y = Var_Ventas_Pct, fill = Var_Ventas_Pct > 0,
                        text = paste0("Año: ", Año, "<br>Variación: ", round(Var_Ventas_Pct, 2), "%"))) +
      geom_col(width = 0.5, show.legend = FALSE) +
      scale_fill_manual(values = c("TRUE" = "#27ae60", "FALSE" = "#c0392b")) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(x = "Año", y = "Variación % vs Año Anterior") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q2 <- renderText({
    df <- resumen_anual() %>% filter(!is.na(Var_Ventas_Pct))
    if (nrow(df) == 0) return("Seleccione múltiples años para ver el crecimiento.")
    top <- df %>% slice_max(Var_Ventas_Pct, n = 1)
    paste0("Indicador: Variación porcentual anual. El mayor crecimiento se registró en ",
           top$Año, " con +", round(top$Var_Ventas_Pct, 2), "%.")
  })
  
  # --- PREGUNTA 3: CANTIDAD DE OPERACIONES ---
  output$plot_q3_cantidad <- renderPlotly({
    df <- resumen_anual()
    p <- ggplot(df, aes(x = factor(Año), y = Cantidad, group = 1,
                        text = paste0("Año: ", Año, "<br>Operaciones: ", comma(Cantidad)))) +
      geom_line(color = "#2980b9", linewidth = 1.2) +
      geom_point(color = "#2980b9", size = 4) +
      scale_y_continuous(labels = comma) +
      labs(x = "Año", y = "Cantidad de Operaciones") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q3 <- renderText({
    df <- resumen_anual()
    paste0("Indicador: Cantidad de operaciones. Total acumulado: ", comma(sum(df$Cantidad)), " transacciones.")
  })
  
  # --- PREGUNTA 4: EVOLUCIÓN DEL TICKET PROMEDIO ---
  output$plot_q4_ticket_anual <- renderPlotly({
    df <- resumen_anual()
    p <- ggplot(df, aes(x = factor(Año), y = Ticket_Prom, group = 1,
                        text = paste0("Año: ", Año, "<br>Ticket Promedio: S/ ", round(Ticket_Prom, 2)))) +
      geom_line(color = "#f39c12", linewidth = 1.2) +
      geom_point(color = "#d35400", size = 4) +
      scale_y_continuous(labels = label_dollar(prefix = "S/ ")) +
      labs(x = "Año", y = "Ticket Promedio") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q4 <- renderText({
    df <- resumen_anual()
    paste0("Indicador: Ticket promedio (Monto / Cantidad). Varía de S/ ",
           round(first(df$Ticket_Prom), 2), " (", first(df$Año), ") a S/ ",
           round(last(df$Ticket_Prom), 2), " (", last(df$Año), ").")
  })
  
  # --- PREGUNTA 5: MESES CON MAYORES Y MENORES TICKETS ---
  output$plot_q5_ticket_mensual <- renderPlotly({
    df <- resumen_mensual() %>%
      mutate(
        Categoria = case_when(
          Ticket_Prom == max(Ticket_Prom) ~ "Mayor Ticket",
          Ticket_Prom == min(Ticket_Prom) ~ "Menor Ticket",
          TRUE ~ "Regular"
        )
      )
    
    p <- ggplot(df, aes(x = Mes, y = Ticket_Prom, fill = Categoria,
                        text = paste0("Mes: ", Mes, "<br>Ticket Promedio: S/ ", round(Ticket_Prom, 2)))) +
      geom_col(width = 0.65) +
      scale_fill_manual(values = c("Mayor Ticket" = "#27ae60", "Menor Ticket" = "#e74c3c", "Regular" = "#95a5a6")) +
      scale_y_continuous(labels = label_dollar(prefix = "S/ ")) +
      labs(x = "Mes", y = "Ticket Promedio Mensual", fill = "Estado") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q5 <- renderText({
    df <- resumen_mensual()
    max_m <- df %>% slice_max(Ticket_Prom, n = 1)
    min_m <- df %>% slice_min(Ticket_Prom, n = 1)
    paste0("Indicador: Ticket mensual. Mayor ticket en ", max_m$Mes, " (S/ ", round(max_m$Ticket_Prom, 2),
           ") y menor ticket en ", min_m$Mes, " (S/ ", round(min_m$Ticket_Prom, 2), ").")
  })
  
  # --- PREGUNTA 6: EVOLUCIÓN DE UTILIDAD BRUTA ---
  output$plot_q6_utilidad <- renderPlotly({
    df <- resumen_anual()
    p <- ggplot(df, aes(x = factor(Año), y = Utilidad, group = 1,
                        text = paste0("Año: ", Año, "<br>Utilidad Bruta: S/ ", comma(Utilidad, accuracy = 0.01)))) +
      geom_col(fill = "#16a085", width = 0.55) +
      geom_line(color = "#0e6251", linewidth = 1) +
      geom_point(color = "#0e6251", size = 3) +
      scale_y_continuous(labels = label_number(prefix = "S/ ", scale_cut = cut_short_scale())) +
      labs(x = "Año", y = "Utilidad Bruta") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q6 <- renderText({
    df <- resumen_anual()
    paste0("Indicador: Utilidad bruta acumulada de S/ ", comma(sum(df$Utilidad), accuracy = 0.01), ".")
  })
  
  # --- PREGUNTA 7: PORCENTAJE DE MARGEN BRUTO ---
  output$plot_q7_margen <- renderPlotly({
    df <- resumen_anual()
    p <- ggplot(df, aes(x = factor(Año), y = Margen_Pct, group = 1,
                        text = paste0("Año: ", Año, "<br>Margen Bruto: ", round(Margen_Pct, 2), "%"))) +
      geom_line(color = "#8e44ad", linewidth = 1.2) +
      geom_point(color = "#8e44ad", size = 4) +
      scale_y_continuous(labels = function(x) paste0(round(x, 1), "%"), limits = c(0, max(df$Margen_Pct) * 1.2)) +
      labs(x = "Año", y = "Margen Bruto (%)") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q7 <- renderText({
    df <- datos_filtrados()
    m_global <- (sum(df$Utilidada_bruta) / sum(df$Monto)) * 100
    paste0("Indicador: Margen bruto (%). El margen bruto ponderado global es de ", round(m_global, 2), "%.")
  })
  
  # --- PREGUNTA 8: CORRELACIÓN TICKET PROMEDIO VS VENTAS ---
  output$plot_q8_correlacion <- renderPlotly({
    df <- datos_filtrados()
    p <- ggplot(df, aes(x = Ticket, y = Monto, color = Tienda,
                        text = paste0("Tienda: ", Tienda, " | ", Mes, " ", Año,
                                      "<br>Ticket: S/ ", round(Ticket, 2),
                                      "<br>Ventas: S/ ", comma(Monto)))) +
      geom_point(alpha = 0.75, size = 2.5) +
      geom_smooth(aes(group = 1), method = "lm", se = FALSE, color = "#2c3e50", linetype = "dashed") +
      scale_x_continuous(labels = label_dollar(prefix = "S/ ")) +
      scale_y_continuous(labels = label_number(prefix = "S/ ", scale_cut = cut_short_scale())) +
      labs(x = "Ticket Promedio", y = "Monto de Ventas") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_q8 <- renderText({
    df <- datos_filtrados()
    r <- cor(df$Ticket, df$Monto, use = "complete.obs")
    tipo <- ifelse(abs(r) > 0.7, "fuerte", ifelse(abs(r) > 0.3, "moderada", "débil"))
    paste0("Indicador: Coeficiente de correlación de Pearson r = ", round(r, 3),
           " (relación ", tipo, " entre ticket promedio y monto de ventas).")
  })
  
  # --- PREGUNTA 9: MEJORES MESES (VENTAS Y UTILIDAD) ---
  output$plot_q9_mejores_meses <- renderPlotly({
    df <- resumen_mensual()
    p <- plot_ly(df, x = ~Mes) %>%
      add_bars(y = ~Monto, name = "Ventas (Monto)", marker = list(color = "#3498db"),
               hovertemplate = "Mes: %{x}<br>Ventas: S/ %{y:,.2f}<extra></extra>") %>%
      add_bars(y = ~Utilidad, name = "Utilidad Bruta", marker = list(color = "#2ecc71"),
               hovertemplate = "Mes: %{x}<br>Utilidad: S/ %{y:,.2f}<extra></extra>") %>%
      layout(
        barmode = "group",
        xaxis = list(title = "Mes"),
        yaxis = list(title = "Monto (S/)"),
        legend = list(orientation = "h", x = 0.35, y = 1.1)
      )
    p
  })
  
  output$txt_q9 <- renderText({
    df <- resumen_mensual()
    top_v <- df %>% slice_max(Monto, n = 1)
    top_u <- df %>% slice_max(Utilidad, n = 1)
    paste0("Indicador: Ventas y Utilidad mensual. Mayor venta en ", top_v$Mes,
           " (S/ ", comma(top_v$Monto), ") y mayor utilidad en ", top_u$Mes,
           " (S/ ", comma(top_u$Utilidad), ").")
  })
  
  # --- PREGUNTA 10: VENTAS VS MARGEN BRUTO (%) ---
  output$plot_q10_ventas_margen <- renderPlotly({
    df <- resumen_anual()
    p <- plot_ly(df, x = ~factor(Año)) %>%
      add_bars(y = ~Monto, name = "Ventas (S/)", marker = list(color = "#bdc3c7"),
               hovertemplate = "Año: %{x}<br>Ventas: S/ %{y:,.2f}<extra></extra>") %>%
      add_lines(y = ~Margen_Pct, name = "Margen Bruto (%)", yaxis = "y2",
                line = list(color = "#e74c3c", width = 3),
                marker = list(color = "#e74c3c", size = 8),
                hovertemplate = "Año: %{x}<br>Margen: %{y:.2f}%<extra></extra>") %>%
      layout(
        xaxis = list(title = "Año"),
        yaxis = list(title = "Ventas (S/)", side = "left"),
        yaxis2 = list(title = "Margen Bruto (%)", overlaying = "y", side = "right",
                      range = c(0, max(df$Margen_Pct) * 1.25)),
        legend = list(orientation = "h", x = 0.25, y = 1.15)
      )
    p
  })
  
  output$txt_q10 <- renderText({
    df <- resumen_anual()
    paste0("Indicador: Comparativa Ventas vs. Margen (%). Permite evaluar si la expansión de ingresos mantiene o diluye el margen porcentual.")
  })
}

# ==============================================================================
# 4. EJECUCIÓN DE LA APLICACIÓN
# ==============================================================================
shinyApp(ui, server)