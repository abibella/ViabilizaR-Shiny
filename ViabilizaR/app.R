library(shiny)
library(bslib)
library(ggplot2)
library(scales)
library(DT)

ui <- page_sidebar(
  title = "ViabilizaR | Decisor de Viabilidad y Riesgo",
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2C3E50",
    success = "#18BC9C",
    warning = "#F39C12",
    danger = "#E74C3C"
  ),
  
  sidebar = sidebar(
    width = 330,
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
    
    textInput("nombre_escenario", "Nombre del escenario:", value = "Escenario Base"),
    
    hr(),
    strong("1. Estructura Económica (Mensual)"),
    numericInput("precio", "Precio de venta unitario ($):", value = 12, min = 0.1, step = 1),
    numericInput("costo_var", "Costo variable unitario ($):", value = 5, min = 0, step = 0.5),
    numericInput("costo_fijo", "Costos fijos mensuales ($):", value = 1800, min = 0, step = 100),
    numericInput("demanda_esperada", "Ventas esperadas al mes (unidades):", value = 350, min = 1, step = 10),
    
    hr(),
    strong("2. Incertidumbre (Monte Carlo)"),
    sliderInput("volatilidad_demanda", "Variación de la demanda (%):", min = 5, max = 50, value = 20, post = "%"),
    sliderInput("volatilidad_costo", "Variación del costo variable (%):", min = 0, max = 30, value = 10, post = "%"),
    sliderInput("n_sim", "Número de simulaciones:", min = 500, max = 5000, value = 2000, step = 500),
    
    actionButton("resimular", "Recalcular Simulación", icon = icon("rotate"), class = "btn-outline-primary w-100 mb-2"),
    actionButton("guardar_escenario", "Guardar en Comparador", icon = icon("plus"), class = "btn-success w-100")
  ),
  
  # Tarjetas superiores de indicadores clave
  layout_columns(
    col_widths = c(3, 3, 3, 3),
    uiOutput("caja_decision"),
    value_box(
      title = "Probabilidad de Ganancia",
      value = textOutput("kpi_prob"),
      showcase = icon("percent"),
      theme = "primary"
    ),
    value_box(
      title = "Punto de Equilibrio",
      value = textOutput("kpi_pe"),
      showcase = icon("scale-balanced"),
      theme = "info"
    ),
    value_box(
      title = "Utilidad Mensual Esperada",
      value = textOutput("kpi_utilidad"),
      showcase = icon("dollar-sign"),
      theme = "secondary"
    )
  ),
  
  # Pestañas principales
  navset_card_tab(
    title = "Análisis para la Toma de Decisiones",
    
    nav_panel(
      "Resumen y Recomendación",
      icon = icon("clipboard-check"),
      uiOutput("recomendacion_texto"),
      hr(),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("Métricas de Riesgo (Monte Carlo)"),
          tableOutput("tabla_riesgo")
        ),
        card(
          card_header("Diagnóstico de Márgenes"),
          tableOutput("tabla_margenes")
        )
      )
    ),
    
    nav_panel(
      "Gráfica de Punto de Equilibrio",
      icon = icon("chart-line"),
      p("Muestra a partir de cuántas unidades vendidas los ingresos superan a los costos totales."),
      plotOutput("plot_equilibrio", height = "430px")
    ),
    
    nav_panel(
      "Simulación de Riesgo (Monte Carlo)",
      icon = icon("chart-column"),
      p("Distribución de la utilidad mensual tras simular miles de escenarios posibles bajo incertidumbre."),
      plotOutput("plot_montecarlo", height = "430px")
    ),
    
    nav_panel(
      "Comparador de Escenarios",
      icon = icon("table"),
      p("Guarda distintas configuraciones desde el panel izquierdo para comparar alternativas antes de decidir."),
      div(
        class = "mb-3",
        downloadButton("descargar_csv", "Descargar Tabla (CSV)", class = "btn-primary btn-sm"),
        actionButton("limpiar_tabla", "Limpiar Escenarios", icon = icon("trash"), class = "btn-outline-danger btn-sm ms-2")
      ),
      DTOutput("tabla_escenarios")
    )
  )
)

server <- function(input, output, session) {
  
  # Cargar casos de ejemplo con 1 clic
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
  
  # Cálculos principales y Simulación de Monte Carlo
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
  
  # Semáforo de Decisión
  output$caja_decision <- renderUI({
    res <- resultados()
    tema <- switch(
      res$decision,
      "APROBAR" = "success",
      "AJUSTAR" = "warning",
      "DESCARTAR" = "danger"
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
      theme = tema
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
  
  # Recomendación redactada automáticamente
  output$recomendacion_texto <- renderUI({
    res <- resultados()
    if (res$margen_contrib <= 0) {
      div(
        class = "alert alert-danger",
        strong("Decisión: DESCARTAR O REFORMULAR PRECIO. "),
        "El costo variable supera o iguala al precio de venta. Cada unidad vendida genera pérdida."
      )
    } else if (res$decision == "APROBAR") {
      div(
        class = "alert alert-success",
        strong("Decisión: PROYECTO VIABLE (Riesgo Bajo). "),
        sprintf(
          "Tienes un %.1f%% de probabilidad de obtener ganancias. Necesitas vender %s unidades al mes para cubrir costos, y tu estimación es de %s unidades.",
          res$prob_exito, format(res$pe_unidades, big.mark = ","), format(input$demanda_esperada, big.mark = ",")
        )
      )
    } else if (res$decision == "AJUSTAR") {
      div(
        class = "alert alert-warning",
        strong("Decisión: RIESGO MODERADO (Requiere Ajustes). "),
        sprintf(
          "La probabilidad de ganancia es de %.1f%%. Conviene reducir costos fijos, mejorar el margen unitario o impulsar la demanda antes de invertir.",
          res$prob_exito
        )
      )
    } else {
      div(
        class = "alert alert-danger",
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
        if (is.na(res$pe_unidades)) "Inviable" else paste(input$demanda_esperada - res$pe_unidades, "uds.")
      )
    )
  }, width = "100%")
  
  # Gráfico 1: Punto de Equilibrio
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
      p <- p + geom_ribbon(data = df_perdida, aes(ymin = ingresos, ymax = costos, fill = "Zona de Pérdida"), alpha = 0.2)
    }
    if (nrow(df_ganancia) > 1) {
      p <- p + geom_ribbon(data = df_ganancia, aes(ymin = costos, ymax = ingresos, fill = "Zona de Ganancia"), alpha = 0.2)
    }
    
    p +
      geom_line(aes(y = ingresos, color = "Ingresos Totales"), linewidth = 1.2) +
      geom_line(aes(y = costos, color = "Costos Totales"), linewidth = 1.2) +
      geom_point(aes(x = res$pe_unidades, y = res$pe_dinero), color = "#2C3E50", size = 4) +
      geom_vline(xintercept = input$demanda_esperada, linetype = "dashed", color = "#2980B9", linewidth = 0.9) +
      annotate(
        "label",
        x = res$pe_unidades,
        y = res$pe_dinero,
        label = paste0("Equilibrio: ", res$pe_unidades, " uds."),
        vjust = -0.8,
        fill = "white"
      ) +
      scale_y_continuous(labels = dollar_format()) +
      scale_color_manual(values = c("Ingresos Totales" = "#18BC9C", "Costos Totales" = "#E74C3C"), name = "Curvas") +
      scale_fill_manual(values = c("Zona de Pérdida" = "#E74C3C", "Zona de Ganancia" = "#18BC9C"), name = "Áreas") +
      labs(
        title = "Análisis de Punto de Equilibrio",
        subtitle = "La línea azul punteada indica tu nivel de ventas esperadas",
        x = "Unidades Vendidas al Mes",
        y = "Monto ($)"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
  
  # Gráfico 2: Simulación de Monte Carlo
  output$plot_montecarlo <- renderPlot({
    res <- resultados()
    df_sim <- data.frame(
      utilidad = res$utilidad_sim,
      estado = ifelse(res$utilidad_sim > 0, "Ganancia", "Pérdida")
    )
    
    ggplot(df_sim, aes(x = utilidad, fill = estado)) +
      geom_histogram(bins = 40, color = "white", alpha = 0.85) +
      geom_vline(xintercept = 0, linetype = "dashed", color = "#2C3E50", linewidth = 1.1) +
      geom_vline(xintercept = res$utilidad_media, linetype = "solid", color = "#2980B9", linewidth = 1.1) +
      scale_x_continuous(labels = dollar_format()) +
      scale_fill_manual(values = c("Ganancia" = "#18BC9C", "Pérdida" = "#E74C3C"), name = "Resultado") +
      labs(
        title = paste("Simulación de Monte Carlo (", format(input$n_sim, big.mark = ","), "escenarios )"),
        subtitle = "Línea punteada negra = $0 (Equilibrio) | Línea azul = Utilidad promedio esperada",
        x = "Utilidad Mensual Simulada ($)",
        y = "Frecuencia de Escenarios"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
  
  # Gestión del comparador de escenarios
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