library(shiny)
library(bslib)
library(ggplot2)
library(scales)
library(DT)

ui <- page_sidebar(
  title = tags$div(
    class = "d-flex align-items-center justify-content-between w-100",
    tags$span(
      class = "d-flex align-items-center gap-2 fw-bold",
      icon("chart-line"),
      "ViabilizaR | Decisor de Viabilidad y Riesgo"
    ),
    tags$span(
      class = "badge-estado d-none d-md-inline-block",
      ""
    )
  ),
  fillable = FALSE,
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#0F766E",
    success = "#18BC9C",
    info = "#2980B9",
    warning = "#F39C12",
    danger = "#E74C3C",
    bg = "#F4F7FA",
    fg = "#1E293B"
  ),
  
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap');

      body {
        font-family: 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif !important;
        background-color: #F4F7FA !important;
        color: #1E293B;
      }

      .navbar, .bslib-page-title {
        background-color: #0F766E !important;
        color: #FFFFFF !important;
        box-shadow: 0 2px 10px rgba(15, 118, 110, 0.18);
        padding: 0.75rem 1.4rem !important;
      }
      .bslib-page-title {
        font-size: 1.15rem !important;
        font-weight: 700 !important;
        letter-spacing: -0.01em;
      }
      .badge-estado {
        background-color: rgba(255, 255, 255, 0.16);
        color: #ECFDF5;
        font-size: 0.78rem;
        font-weight: 600;
        padding: 0.3rem 0.75rem;
        border-radius: 6px;
        border: 1px solid rgba(255, 255, 255, 0.22);
      }

      .bslib-sidebar-layout > .sidebar {
        background-color: #FFFFFF !important;
        border-right: 1px solid #E2E8F0 !important;
        box-shadow: 2px 0 12px rgba(15, 23, 42, 0.03);
      }
      .sidebar .sidebar-title {
        font-size: 1.05rem !important;
        font-weight: 800 !important;
        color: #1E293B !important;
        margin-bottom: 0.6rem !important;
      }
      .sidebar-section-title {
        font-size: 0.82rem;
        font-weight: 700;
        color: #0F766E;
        margin-top: 0.25rem;
        margin-bottom: 0.55rem;
        display: block;
      }
      .sidebar .form-group {
        margin-bottom: 0.65rem !important;
      }
      .sidebar .control-label, .sidebar label {
        font-size: 0.82rem !important;
        font-weight: 500 !important;
        color: #475569 !important;
        margin-bottom: 0.2rem !important;
      }
      .sidebar .form-control, .sidebar .selectize-input {
        border-radius: 8px !important;
        border: 1px solid #CBD5E1 !important;
        font-size: 0.86rem !important;
        padding: 0.38rem 0.65rem !important;
        background-color: #F8FAFC !important;
      }
      .sidebar .form-control:focus, .sidebar .selectize-input.focus {
        border-color: #0F766E !important;
        background-color: #FFFFFF !important;
        box-shadow: 0 0 0 3px rgba(15, 118, 110, 0.14) !important;
      }
      .sidebar hr {
        margin: 0.75rem 0 !important;
        border-color: #E2E8F0 !important;
        opacity: 1 !important;
      }

      .irs--shiny .irs-bar {
        background: #0F766E !important;
        border-top: 1px solid #0F766E !important;
        border-bottom: 1px solid #0F766E !important;
      }
      .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to {
        background-color: #0F766E !important;
        border-radius: 5px !important;
        font-weight: 600 !important;
      }
      .irs--shiny .irs-handle {
        border: 2px solid #0F766E !important;
        background-color: #FFFFFF !important;
      }

      .btn-recalcular {
        border: 1.5px solid #0F766E !important;
        color: #0F766E !important;
        background-color: #FFFFFF !important;
        font-weight: 600 !important;
        border-radius: 9px !important;
        font-size: 0.85rem !important;
        padding: 0.48rem !important;
        transition: all 0.2s ease;
      }
      .btn-recalcular:hover {
        background-color: #F0FDFA !important;
        transform: translateY(-1px);
      }
      .btn-guardar {
        background-color: #18BC9C !important;
        border-color: #18BC9C !important;
        color: #FFFFFF !important;
        font-weight: 700 !important;
        border-radius: 9px !important;
        font-size: 0.85rem !important;
        padding: 0.5rem !important;
        box-shadow: 0 3px 8px rgba(24, 188, 156, 0.28);
        transition: all 0.2s ease;
      }
      .btn-guardar:hover {
        background-color: #149E83 !important;
        transform: translateY(-1px);
      }

      .kpi-box {
        border-radius: 14px !important;
        border: none !important;
        box-shadow: 0 4px 14px rgba(15, 23, 42, 0.08) !important;
        min-height: 102px !important;
        transition: transform 0.2s ease;
      }
      .kpi-box:hover {
        transform: translateY(-2px);
      }
      .kpi-box .value-box-area {
        padding: 1rem 1.2rem !important;
      }
      .kpi-box .value-box-title {
        font-size: 0.72rem !important;
        font-weight: 700 !important;
        text-transform: uppercase !important;
        letter-spacing: 0.05em !important;
        opacity: 0.9;
        margin-bottom: 0.2rem !important;
      }
      .kpi-box .value-box-value {
        font-size: 1.75rem !important;
        font-weight: 800 !important;
        line-height: 1.15 !important;
        letter-spacing: -0.02em;
      }
      .kpi-box .value-box-showcase {
        opacity: 0.88;
        font-size: 2rem !important;
      }
      .kpi-success { background: linear-gradient(135deg, #18BC9C 0%, #129E82 100%) !important; color: #FFFFFF !important; }
      .kpi-warning { background: linear-gradient(135deg, #F39C12 0%, #D9820B 100%) !important; color: #FFFFFF !important; }
      .kpi-danger  { background: linear-gradient(135deg, #E74C3C 0%, #C0392B 100%) !important; color: #FFFFFF !important; }
      .kpi-teal    { background: linear-gradient(135deg, #0F766E 0%, #115E59 100%) !important; color: #FFFFFF !important; }
      .kpi-blue    { background: linear-gradient(135deg, #2980B9 0%, #1F6696 100%) !important; color: #FFFFFF !important; }
      .kpi-navy    { background: linear-gradient(135deg, #2C3E50 0%, #1E293B 100%) !important; color: #FFFFFF !important; }

      .main-tabs-wrapper > .card {
        border-radius: 14px !important;
        border: 1px solid #E2E8F0 !important;
        box-shadow: 0 4px 16px rgba(15, 23, 42, 0.04) !important;
        background-color: #FFFFFF !important;
        overflow: hidden;
      }
      .main-tabs-wrapper > .card > .card-header {
        background-color: #F8FAFC !important;
        border-bottom: 1px solid #E2E8F0 !important;
        padding: 0.55rem 1rem 0 1rem !important;
      }
      .main-tabs-wrapper .nav-tabs {
        border-bottom: none !important;
        gap: 0.25rem;
      }
      .main-tabs-wrapper .nav-tabs .nav-link {
        color: #64748B !important;
        font-weight: 600 !important;
        font-size: 0.86rem !important;
        border-radius: 9px 9px 0 0 !important;
        padding: 0.6rem 1rem !important;
        border: 1px solid transparent !important;
        transition: all 0.15s ease;
      }
      .main-tabs-wrapper .nav-tabs .nav-link:hover {
        color: #0F766E !important;
        background-color: rgba(15, 118, 110, 0.05) !important;
      }
      .main-tabs-wrapper .nav-tabs .nav-link.active {
        color: #0F766E !important;
        background-color: #FFFFFF !important;
        border-color: #E2E8F0 #E2E8F0 #FFFFFF #E2E8F0 !important;
      }

      .alerta-suave {
        border-radius: 12px;
        padding: 1rem 1.25rem;
        font-size: 0.92rem;
        line-height: 1.5;
        margin-bottom: 0.25rem;
      }
      .alerta-exito {
        background-color: #ECFDF5;
        border: 1px solid #A7F3D0;
        color: #065F46;
      }
      .alerta-aviso {
        background-color: #FFFBEB;
        border: 1px solid #FDE68A;
        color: #92400E;
      }
      .alerta-peligro {
        background-color: #FEF2F2;
        border: 1px solid #FECACA;
        color: #991B1B;
      }

      .metric-card {
        border-radius: 12px !important;
        border: 1px solid #E2E8F0 !important;
        box-shadow: 0 2px 8px rgba(15, 23, 42, 0.03) !important;
        background-color: #FFFFFF !important;
      }
      .metric-card > .card-header {
        background-color: #FFFFFF !important;
        border-bottom: 1px solid #F1F5F9 !important;
        font-weight: 700 !important;
        font-size: 0.95rem !important;
        color: #1E293B !important;
        padding: 0.85rem 1.15rem !important;
      }
      .metric-card .card-body {
        padding: 0.5rem 1.15rem 0.9rem 1.15rem !important;
        overflow: visible !important;
      }
      .metric-card table.table {
        margin-bottom: 0 !important;
        font-size: 0.87rem !important;
      }
      .metric-card table.table thead {
        display: none;
      }
      .metric-card table.table td {
        padding: 0.72rem 0.25rem !important;
        border-bottom: 1px solid #F1F5F9 !important;
        border-top: none !important;
        vertical-align: middle;
      }
      .metric-card table.table tr:last-child td {
        border-bottom: none !important;
      }
      .metric-card table.table td:first-child {
        color: #475569;
        font-weight: 500;
      }
      .metric-card table.table td:last-child {
        text-align: right;
        font-weight: 700;
        color: #1E293B;
      }

      #tabla_riesgo tbody tr:nth-child(2) td { color: #B91C1C !important; font-weight: 600 !important; }
      #tabla_riesgo tbody tr:nth-child(3) td { color: #047857 !important; font-weight: 600 !important; }
      #tabla_margenes tbody tr:nth-child(1) td:last-child { color: #0F766E !important; }
      #tabla_margenes tbody tr:nth-child(4) td { color: #0F766E !important; font-weight: 600 !important; }
    "))
  ),
  
  sidebar = sidebar(
    width = 315,
    title = "Parámetros del Proyecto",
    
    selectInput(
      "preset",
      "Cargar caso de ejemplo:",
      choices = c(
        "Personalizado",
        "Cafetería / Food Truck",
        "Tienda Online de Ropa",
        "Agencia Digital / Servicios"
      ),
      selected = "Cafetería / Food Truck"
    ),
    
    textInput("nombre_escenario", "Nombre del escenario:", value = "Cafetería Local"),
    
    hr(),
    tags$span(class = "sidebar-section-title", "1. Estructura Económica (Mensual)"),
    numericInput("precio", "Precio de venta unitario ($):", value = 12, min = 0.1, step = 1),
    numericInput("costo_var", "Costo variable unitario ($):", value = 5, min = 0, step = 0.5),
    numericInput("costo_fijo", "Costos fijos mensuales ($):", value = 1800, min = 0, step = 100),
    numericInput("demanda_esperada", "Ventas esperadas al mes (unidades):", value = 350, min = 1, step = 10),
    
    hr(),
    tags$span(class = "sidebar-section-title", "2. Incertidumbre (Monte Carlo)"),
    sliderInput("volatilidad_demanda", "Variación de la demanda (%):", min = 5, max = 50, value = 20, post = "%"),
    sliderInput("volatilidad_costo", "Variación del costo variable (%):", min = 0, max = 30, value = 10, post = "%"),
    sliderInput("n_sim", "Número de simulaciones:", min = 500, max = 5000, value = 2000, step = 500),
    
    actionButton("resimular", "Recalcular Simulación", icon = icon("rotate"), class = "btn-recalcular w-100 mb-2"),
    actionButton("guardar_escenario", "Guardar en Comparador", icon = icon("plus"), class = "btn-guardar w-100")
  ),
  
  layout_columns(
    col_widths = c(3, 3, 3, 3),
    fill = FALSE,
    uiOutput("caja_decision"),
    value_box(
      title = "Probabilidad de Ganancia",
      value = textOutput("kpi_prob"),
      showcase = icon("percent"),
      showcase_layout = "top right",
      class = "kpi-box kpi-teal"
    ),
    value_box(
      title = "Punto de Equilibrio",
      value = textOutput("kpi_pe"),
      showcase = icon("scale-balanced"),
      showcase_layout = "top right",
      class = "kpi-box kpi-blue"
    ),
    value_box(
      title = "Utilidad Mensual Esperada",
      value = textOutput("kpi_utilidad"),
      showcase = icon("dollar-sign"),
      showcase_layout = "top right",
      class = "kpi-box kpi-navy"
    )
  ),
  
  tags$div(
    class = "main-tabs-wrapper",
    navset_card_tab(
      nav_panel(
        "Resumen y Recomendación",
        icon = icon("clipboard-check"),
        uiOutput("recomendacion_texto"),
        tags$div(class = "mt-3"),
        layout_columns(
          col_widths = c(6, 6),
          fill = FALSE,
          card(
            class = "metric-card",
            full_screen = FALSE,
            card_header("Métricas de Riesgo (Monte Carlo)"),
            tableOutput("tabla_riesgo")
          ),
          card(
            class = "metric-card",
            full_screen = FALSE,
            card_header("Diagnóstico de Márgenes"),
            tableOutput("tabla_margenes")
          )
        )
      ),
      
      nav_panel(
        "Gráfica de Punto de Equilibrio",
        icon = icon("chart-line"),
        p(
          class = "text-muted small mb-2",
          "Muestra a partir de cuántas unidades vendidas los ingresos superan a los costos totales."
        ),
        plotOutput("plot_equilibrio", height = "440px")
      ),
      
      nav_panel(
        "Simulación de Riesgo (Monte Carlo)",
        icon = icon("chart-column"),
        p(
          class = "text-muted small mb-2",
          "Distribución de la utilidad mensual tras simular miles de escenarios posibles bajo incertidumbre."
        ),
        plotOutput("plot_montecarlo", height = "440px")
      ),
      
      nav_panel(
        "Comparador de Escenarios",
        icon = icon("table"),
        p(
          class = "text-muted small mb-3",
          "Guarda distintas configuraciones desde el panel izquierdo para comparar alternativas antes de decidir."
        ),
        div(
          class = "mb-3 d-flex align-items-center gap-2",
          downloadButton("descargar_csv", "Descargar Tabla (CSV)", class = "btn-primary btn-sm fw-semibold"),
          actionButton("limpiar_tabla", "Limpiar Escenarios", icon = icon("trash"), class = "btn-outline-danger btn-sm fw-semibold")
        ),
        DTOutput("tabla_escenarios")
      )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$preset, {
    if (input$preset == "Cafetería / Food Truck") {
      updateTextInput(session, "nombre_escenario", value = "Cafetería Local")
      updateNumericInput(session, "precio", value = 12)
      updateNumericInput(session, "costo_var", value = 5)
      updateNumericInput(session, "costo_fijo", value = 1800)
      updateNumericInput(session, "demanda_esperada", value = 350)
      updateSliderInput(session, "volatilidad_demanda", value = 20)
      updateSliderInput(session, "volatilidad_costo", value = 10)
    } else if (input$preset == "Tienda Online de Ropa") {
      updateTextInput(session, "nombre_escenario", value = "Tienda Online")
      updateNumericInput(session, "precio", value = 35)
      updateNumericInput(session, "costo_var", value = 18)
      updateNumericInput(session, "costo_fijo", value = 1200)
      updateNumericInput(session, "demanda_esperada", value = 95)
      updateSliderInput(session, "volatilidad_demanda", value = 30)
      updateSliderInput(session, "volatilidad_costo", value = 8)
    } else if (input$preset == "Agencia Digital / Servicios") {
      updateTextInput(session, "nombre_escenario", value = "Agencia Digital")
      updateNumericInput(session, "precio", value = 250)
      updateNumericInput(session, "costo_var", value = 60)
      updateNumericInput(session, "costo_fijo", value = 1500)
      updateNumericInput(session, "demanda_esperada", value = 12)
      updateSliderInput(session, "volatilidad_demanda", value = 25)
      updateSliderInput(session, "volatilidad_costo", value = 5)
    }
  })
  
  resultados <- reactive({
    req(input$precio, input$costo_var, input$costo_fijo, input$demanda_esperada)
    
    margen_contrib <- input$precio - input$costo_var
    pe_unidades <- if (margen_contrib > 0) ceiling(input$costo_fijo / margen_contrib) else NA
    pe_dinero <- if (!is.na(pe_unidades)) pe_unidades * input$precio else NA
    
    set.seed(123 + input$resimular)
    n <- input$n_sim
    sd_demanda <- input$demanda_esperada * (input$volatilidad_demanda / 100)
    sd_costo <- input$costo_var * (input$volatilidad_costo / 100)
    
    demanda_sim <- pmax(0, rnorm(n, mean = input$demanda_esperada, sd = sd_demanda))
    costo_var_sim <- pmax(0, rnorm(n, mean = input$costo_var, sd = sd_costo))
    utilidad_sim <- demanda_sim * (input$precio - costo_var_sim) - input$costo_fijo
    
    prob_exito <- mean(utilidad_sim > 0) * 100
    utilidad_media <- mean(utilidad_sim)
    var_5 <- as.numeric(quantile(utilidad_sim, 0.05))
    mejor_95 <- as.numeric(quantile(utilidad_sim, 0.95))
    
    decision <- if (margen_contrib <= 0) {
      "DESCARTAR"
    } else if (prob_exito >= 75 && utilidad_media > 0) {
      "APROBAR"
    } else if (prob_exito >= 45) {
      "AJUSTAR"
    } else {
      "DESCARTAR"
    }
    
    list(
      margen_contrib = margen_contrib,
      pe_unidades = pe_unidades,
      pe_dinero = pe_dinero,
      utilidad_sim = utilidad_sim,
      prob_exito = prob_exito,
      utilidad_media = utilidad_media,
      var_5 = var_5,
      mejor_95 = mejor_95,
      decision = decision
    )
  })
  
  output$caja_decision <- renderUI({
    res <- resultados()
    clase_color <- switch(
      res$decision,
      "APROBAR" = "kpi-box kpi-success",
      "AJUSTAR" = "kpi-box kpi-warning",
      "DESCARTAR" = "kpi-box kpi-danger"
    )
    icono <- switch(
      res$decision,
      "APROBAR" = icon("circle-check"),
      "AJUSTAR" = icon("triangle-exclamation"),
      "DESCARTAR" = icon("circle-xmark")
    )
    value_box(
      title = "Veredicto Sugerido",
      value = res$decision,
      showcase = icono,
      showcase_layout = "top right",
      class = clase_color
    )
  })
  
  output$kpi_prob <- renderText({
    paste0(round(resultados()$prob_exito, 1), "%")
  })
  
  output$kpi_pe <- renderText({
    pe <- resultados()$pe_unidades
    if (is.na(pe)) "Inviable" else paste(format(pe, big.mark = ","), "uds.")
  })
  
  output$kpi_utilidad <- renderText({
    dollar(resultados()$utilidad_media, accuracy = 1)
  })
  
  output$recomendacion_texto <- renderUI({
    res <- resultados()
    if (res$margen_contrib <= 0) {
      div(
        class = "alerta-suave alerta-peligro",
        strong("Decisión: DESCARTAR O REFORMULAR PRECIO. "),
        "El costo variable supera o iguala al precio de venta. Cada unidad vendida genera pérdida."
      )
    } else if (res$decision == "APROBAR") {
      div(
        class = "alerta-suave alerta-exito",
        strong("Decisión: PROYECTO VIABLE (Riesgo Bajo). "),
        sprintf(
          "Tienes un %.1f%% de probabilidad de obtener ganancias. Necesitas vender %s unidades al mes para cubrir costos, y tu estimación es de %s unidades.",
          res$prob_exito, format(res$pe_unidades, big.mark = ","), format(input$demanda_esperada, big.mark = ",")
        )
      )
    } else if (res$decision == "AJUSTAR") {
      div(
        class = "alerta-suave alerta-aviso",
        strong("Decisión: RIESGO MODERADO (Requiere Ajustes). "),
        sprintf(
          "La probabilidad de ganancia es de %.1f%%. Conviene reducir costos fijos, mejorar el margen unitario o impulsar la demanda antes de invertir.",
          res$prob_exito
        )
      )
    } else {
      div(
        class = "alerta-suave alerta-peligro",
        strong("Decisión: ALTO RIESGO (No Recomendado). "),
        sprintf(
          "Solo existe un %.1f%% de probabilidad de ser rentable bajo las condiciones actuales. El punto de equilibrio (%s uds.) está demasiado cerca o por encima de la demanda esperada.",
          res$prob_exito, format(res$pe_unidades, big.mark = ",")
        )
      )
    }
  })
  
  output$tabla_riesgo <- renderTable({
    res <- resultados()
    data.frame(
      Indicador = c(
        "Utilidad promedio simulada",
        "Peor escenario probable (Percentil 5%)",
        "Mejor escenario probable (Percentil 95%)",
        "Probabilidad de pérdida"
      ),
      Valor = c(
        dollar(res$utilidad_media, accuracy = 1),
        dollar(res$var_5, accuracy = 1),
        dollar(res$mejor_95, accuracy = 1),
        paste0(round(100 - res$prob_exito, 1), "%")
      )
    )
  }, width = "100%")
  
  output$tabla_margenes <- renderTable({
    res <- resultados()
    margen_pct <- if (input$precio > 0) (res$margen_contrib / input$precio) * 100 else 0
    holgura <- if (is.na(res$pe_unidades)) {
      "Inviable"
    } else {
      diff_u <- input$demanda_esperada - res$pe_unidades
      paste0(ifelse(diff_u > 0, "+", ""), diff_u, " uds.")
    }
    
    data.frame(
      Indicador = c(
        "Margen de contribución unitario",
        "Porcentaje de margen bruto",
        "Ventas mínimas en dinero (Equilibrio)",
        "Holgura sobre el punto de equilibrio"
      ),
      Valor = c(
        dollar(res$margen_contrib, accuracy = 0.01),
        paste0(round(margen_pct, 1), "%"),
        if (is.na(res$pe_dinero)) "N/A" else dollar(res$pe_dinero, accuracy = 1),
        holgura
      )
    )
  }, width = "100%")
  
  output$plot_equilibrio <- renderPlot({
    res <- resultados()
    validate(need(res$margen_contrib > 0, "Aumenta el precio por encima del costo variable para graficar el punto de equilibrio."))
    
    max_q <- max(input$demanda_esperada * 1.5, res$pe_unidades * 1.5, 10)
    q_seq <- seq(0, max_q, length.out = 250)
    df <- data.frame(
      unidades = q_seq,
      ingresos = q_seq * input$precio,
      costos = input$costo_fijo + q_seq * input$costo_var
    )
    
    df_perdida <- subset(df, ingresos <= costos)
    df_ganancia <- subset(df, ingresos >= costos)
    
    p <- ggplot(df, aes(x = unidades))
    
    if (nrow(df_perdida) > 1) {
      p <- p + geom_ribbon(data = df_perdida, aes(ymin = ingresos, ymax = costos, fill = "Zona de Pérdida"), alpha = 0.18)
    }
    if (nrow(df_ganancia) > 1) {
      p <- p + geom_ribbon(data = df_ganancia, aes(ymin = costos, ymax = ingresos, fill = "Zona de Ganancia"), alpha = 0.18)
    }
    
    p +
      geom_line(aes(y = ingresos, color = "Ingresos Totales"), linewidth = 1.3) +
      geom_line(aes(y = costos, color = "Costos Totales"), linewidth = 1.3) +
      geom_point(aes(x = res$pe_unidades, y = res$pe_dinero), color = "#1E293B", size = 4) +
      geom_vline(xintercept = input$demanda_esperada, linetype = "dashed", color = "#2980B9", linewidth = 1) +
      annotate(
        "label",
        x = res$pe_unidades,
        y = res$pe_dinero,
        label = paste0("Equilibrio: ", res$pe_unidades, " uds."),
        vjust = -0.8,
        fill = "#FFFFFF",
        color = "#1E293B",
        fontface = "bold",
        size = 3.8
      ) +
      scale_y_continuous(labels = dollar_format()) +
      scale_color_manual(values = c("Ingresos Totales" = "#18BC9C", "Costos Totales" = "#E74C3C"), name = NULL) +
      scale_fill_manual(values = c("Zona de Pérdida" = "#E74C3C", "Zona de Ganancia" = "#18BC9C"), name = NULL) +
      labs(
        title = "Análisis de Punto de Equilibrio",
        subtitle = "La línea azul punteada indica tu nivel de ventas esperadas",
        x = "Unidades Vendidas al Mes",
        y = "Monto ($)"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold", color = "#1E293B"),
        plot.subtitle = element_text(color = "#64748B", size = 11),
        panel.grid.minor = element_blank(),
        legend.position = "bottom"
      )
  })
  
  output$plot_montecarlo <- renderPlot({
    res <- resultados()
    df_sim <- data.frame(
      utilidad = res$utilidad_sim,
      estado = ifelse(res$utilidad_sim > 0, "Ganancia", "Pérdida")
    )
    
    ggplot(df_sim, aes(x = utilidad, fill = estado)) +
      geom_histogram(bins = 38, color = "white", alpha = 0.88) +
      geom_vline(xintercept = 0, linetype = "dashed", color = "#1E293B", linewidth = 1.1) +
      geom_vline(xintercept = res$utilidad_media, linetype = "solid", color = "#2980B9", linewidth = 1.2) +
      scale_x_continuous(labels = dollar_format()) +
      scale_fill_manual(values = c("Ganancia" = "#18BC9C", "Pérdida" = "#E74C3C"), name = NULL) +
      labs(
        title = paste("Simulación de Monte Carlo (", format(input$n_sim, big.mark = ","), "escenarios )"),
        subtitle = "Línea punteada negra = $0 (Equilibrio) | Línea azul = Utilidad promedio esperada",
        x = "Utilidad Mensual Simulada ($)",
        y = "Frecuencia de Escenarios"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold", color = "#1E293B"),
        plot.subtitle = element_text(color = "#64748B", size = 11),
        panel.grid.minor = element_blank(),
        legend.position = "bottom"
      )
  })
  
  escenarios_guardados <- reactiveVal(
    data.frame(
      Escenario = character(),
      Precio = numeric(),
      Costo_Var = numeric(),
      Costo_Fijo = numeric(),
      Demanda = numeric(),
      Punto_Equilibrio = character(),
      Utilidad_Esperada = character(),
      Prob_Exito = character(),
      Decision = character(),
      stringsAsFactors = FALSE
    )
  )
  
  observeEvent(input$guardar_escenario, {
    res <- resultados()
    actual <- escenarios_guardados()
    nombre <- trimws(input$nombre_escenario)
    if (nombre == "") nombre <- paste("Escenario", nrow(actual) + 1)
    
    nueva_fila <- data.frame(
      Escenario = nombre,
      Precio = input$precio,
      Costo_Var = input$costo_var,
      Costo_Fijo = input$costo_fijo,
      Demanda = input$demanda_esperada,
      Punto_Equilibrio = if (is.na(res$pe_unidades)) "Inviable" else paste(res$pe_unidades, "uds."),
      Utilidad_Esperada = dollar(res$utilidad_media, accuracy = 1),
      Prob_Exito = paste0(round(res$prob_exito, 1), "%"),
      Decision = res$decision,
      stringsAsFactors = FALSE
    )
    
    escenarios_guardados(rbind(actual, nueva_fila))
    showNotification(paste("Escenario guardado:", nombre), type = "message")
  })
  
  observeEvent(input$limpiar_tabla, {
    escenarios_guardados(escenarios_guardados()[0, ])
  })
  
  output$tabla_escenarios <- renderDT({
    datatable(
      escenarios_guardados(),
      options = list(pageLength = 10, dom = "tip"),
      rownames = FALSE
    )
  })
  
  output$descargar_csv <- downloadHandler(
    filename = function() {
      paste0("comparacion_viabilizar_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(escenarios_guardados(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)