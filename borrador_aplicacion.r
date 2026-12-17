# Instalar paquetes si no los tienes:
# install.packages(c("shiny", "bslib", "catR", "ggplot2", "dplyr"))

library(shiny)
library(bslib)
library(catR)
library(ggplot2)
library(dplyr)

# ==============================================================================
# INTERFAZ DE USUARIO (UI)
# ==============================================================================
ui <- page_navbar(
  title = "Exposición TRI: Test Adaptativo Informatizado (CAT)",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  # ----------------------------------------------------------------------------
  # PESTAÑA 1: LA CAJA NEGRA PASO A PASO
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "1. Algoritmo Paso a Paso",
    layout_sidebar(
      sidebar = sidebar(
        title = "Parámetros del Estudiante",
        sliderInput("theta_real", "Habilidad Real Oculta (Theta):",
                    min = -3, max = 3, value = 1.2, step = 0.1),
        sliderInput("se_stop", "Regla de Parada (SE objetivo):",
                    min = 0.20, max = 0.50, value = 0.30, step = 0.05),
        sliderInput("max_items", "Máximo de ítems permitidos:",
                    min = 10, max = 30, value = 15, step = 1),
        actionButton("simular_uno", "Simular Nuevo Estudiante", 
                     class = "btn-primary w-100 mt-2"),
        hr(),
        helpText("Nota: El algoritmo inicia asumiendo habilidad media (Theta = 0) y selecciona ítems por Máxima Información de Fisher (MFI).")
      ),
      
      # Contenido principal Pestaña 1
      layout_columns(
        col_widths = c(12, 12),
        card(
          card_header("Evolución de la Estimación y Reducción del Error"),
          plotOutput("plot_paso_a_paso", height = "350px")
        ),
        card(
          card_header("Bitácora Interna del Algoritmo (Lo que pasa detrás de pantalla)"),
          tableOutput("tabla_paso_a_paso")
        )
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # PESTAÑA 2: TRI LINEAL VS. CAT (EL PLUS DE PRECISIÓN)
  # ----------------------------------------------------------------------------
  nav_panel(
    title = "2. Test Lineal vs. CAT",
    layout_sidebar(
      sidebar = sidebar(
        title = "Configuración del Experimento",
        numericInput("n_est", "Cantidad de estudiantes simulados:", 
                     value = 300, min = 100, max = 1000, step = 50),
        sliderInput("items_lineal", "Longitud del Test Lineal Fijo:",
                    min = 15, max = 50, value = 30, step = 5),
        sliderInput("se_cat_masivo", "Precisión objetivo del CAT (SE):",
                    min = 0.25, max = 0.45, value = 0.35, step = 0.05),
        actionButton("correr_masivo", "Ejecutar Comparación Masiva", 
                     class = "btn-success w-100 mt-2"),
        hr(),
        helpText("Compara cómo se comporta el error de medición según el nivel de habilidad del evaluado.")
      ),
      
      # Contenido principal Pestaña 2
      layout_columns(
        col_widths = c(12, 12),
        card(
          card_header("Resumen Global: Eficiencia y Precisión"),
          tableOutput("tabla_comparativa")
        ),
        card(
          card_header("El Plus del CAT: Error Estándar según Nivel de Habilidad (Theta)"),
          plotOutput("plot_error_condicional", height = "380px")
        )
      )
    )
  )
)

# ==============================================================================
# LÓGICA DEL SERVIDOR (SERVER)
# ==============================================================================
server <- function(input, output, session) {
  
  # Banco de ítems calibrado fijo (300 ítems modelo 2PL para cubrir bien los extremos)
  banco <- genDichoMatrix(items = 300, model = "2PL", seed = 123)

  
  # ----------------------------------------------------------------------------
  # LÓGICA PESTAÑA 1: SIMULACIÓN INDIVIDUAL PASO A PASO
  # ----------------------------------------------------------------------------
  datos_paso_a_paso <- eventReactive(input$simular_uno, {
    theta_real <- input$theta_real
    theta_est  <- 0
    se_est     <- 1
    items_usados <- c()
    respuestas   <- c()
    
    historial <- data.frame()
    
    for (paso in 1:input$max_items) {
      # A. Seleccionar ítem (MFI)
      sig_item  <- nextItem(itemBank = banco, theta = theta_est, out = items_usados, criterion = "MFI")
      id_item   <- sig_item$item
      b_item    <- banco[id_item, "b"]
      a_item    <- banco[id_item, "a"]
      info_item <- sig_item$info
      
      # B. Respuesta simulada según theta_real
      resp <- genPattern(th = theta_real, it = banco[id_item, , drop = FALSE])
      
      # C. Actualizar historial
      items_usados <- c(items_usados, id_item)
      respuestas   <- c(respuestas, resp)
      
      # D. Estimar nuevo Theta y Error Estándar (Bayes Modal)
      theta_est <- thetaEst(it = banco[items_usados, , drop = FALSE], x = respuestas, method = "BM")
      se_est    <- semTheta(th = theta_est, it = banco[items_usados, , drop = FALSE], x = respuestas, method = "BM")
      
      historial <- rbind(historial, data.frame(
        Paso = paso,
        Item_ID = id_item,
        Discriminacion_a = round(a_item, 2),
        Dificultad_b = round(b_item, 2),
        Info_Fisher = round(info_item, 2),
        Respuesta = ifelse(resp == 1, "Acierto (1)", "Fallo (0)"),
        Resp_Num = resp,
        Theta_Estimado = round(theta_est, 3),
        Error_Estandar = round(se_est, 3)
      ))
      
      if (se_est <= input$se_stop) break
    }
    historial
  }, ignoreNULL = FALSE)
  
  output$plot_paso_a_paso <- renderPlot({
    df <- datos_paso_a_paso()
    
    ggplot(df, aes(x = Paso, y = Theta_Estimado)) +
      geom_ribbon(aes(ymin = Theta_Estimado - Error_Estandar, 
                      ymax = Theta_Estimado + Error_Estandar), 
                  alpha = 0.2, fill = "#2c3e50") +
      geom_line(color = "#2c3e50", linewidth = 1.2) +
      geom_point(aes(color = Respuesta), size = 4.5) +
      geom_hline(yintercept = input$theta_real, linetype = "dashed", color = "#e74c3c", linewidth = 1.1) +
      scale_color_manual(values = c("Fallo (0)" = "#e74c3c", "Acierto (1)" = "#27ae60")) +
      scale_x_continuous(breaks = 1:max(df$Paso)) +
      coord_cartesian(ylim = c(-3.5, 3.5)) +
      labs(
        title = paste0("Convergencia hacia Habilidad Real (Theta = ", input$theta_real, ") en ", nrow(df), " ítems"),
        subtitle = "Línea roja punteada: Habilidad Real | Banda sombreada: ±1 Error Estándar (SE)",
        x = "Número de Ítem Administrado",
        y = "Habilidad Estimada (Theta)",
        color = "Resultado"
      ) +
      theme_minimal(base_size = 14)
  })
  
  output$tabla_paso_a_paso <- renderTable({
    datos_paso_a_paso() %>% select(-Resp_Num)
  })
  # ----------------------------------------------------------------------------
  # LÓGICA PESTAÑA 2: CONTRASTE MASIVO (ERROR POR NIVEL DE HABILIDAD)
  # ----------------------------------------------------------------------------
  datos_masivos <- eventReactive(input$correr_masivo, {
    withProgress(message = "Simulando evaluaciones...", value = 0.3, {
      
      # Generamos estudiantes cubriendo todo el espectro de habilidad (-3 a +3)
      thetas_reales <- seq(-3, 3, length.out = input$n_est)
      
      # 1. TEST LINEAL FIJO
      items_fijos <- banco[1:input$items_lineal, ]
      resp_lineal <- genPattern(th = thetas_reales, it = items_fijos)
      est_lineal  <- sapply(1:input$n_est, function(i) thetaEst(it = items_fijos, x = resp_lineal[i, ], method = "BM"))
      se_lineal   <- sapply(1:input$n_est, function(i) semTheta(th = est_lineal[i], it = items_fijos, x = resp_lineal[i, ], method = "BM"))
      
      incProgress(0.4)
      
      # 2. TEST ADAPTATIVO (CAT)
      sim_cat_list <- lapply(thetas_reales, function(th) {
        randomCAT(
          trueTheta = th,
          itemBank = banco,
          start = list(theta = 0),
          test = list(method = "BM", itemSelect = "MFI"),
          stop = list(rule = "precision", thr = input$se_cat_masivo),
          final = list(method = "BM")
        )
      })
      
      incProgress(0.3)
      
      est_cat <- sapply(sim_cat_list, function(x) x$thFinal)
      se_cat  <- sapply(sim_cat_list, function(x) x$seFinal)
      len_cat <- sapply(sim_cat_list, function(x) length(x$testItems))
      
      # Dataframe para el gráfico de Error Condicional
      df_error <- rbind(
        data.frame(Theta_Real = thetas_reales, SE = se_lineal, Metodo = "TRI Regular (Test Lineal Fijo)"),
        data.frame(Theta_Real = thetas_reales, SE = se_cat, Metodo = "TRI Adaptativo (CAT)")
      )
      
      # Tabla resumen
      rmse_lineal <- sqrt(mean((thetas_reales - est_lineal)^2))
      rmse_cat    <- sqrt(mean((thetas_reales - est_cat)^2))
      
      tabla_res <- data.frame(
        Enfoque = c("TRI Regular (Test Lineal Fijo)", "TRI Adaptativo (CAT)"),
        Items_Promedio_Usados = c(input$items_lineal, round(mean(len_cat), 1)),
        Ahorro_Items = c("0% (Base)", paste0(round((1 - mean(len_cat)/input$items_lineal)*100, 1), "%")),
        Correlacion_Theta_Real = c(round(cor(thetas_reales, est_lineal), 3), round(cor(thetas_reales, est_cat), 3)),
        Error_Global_RMSE = c(round(rmse_lineal, 3), round(rmse_cat, 3))
      )
      
      list(df_error = df_error, tabla_res = tabla_res)
    })
  }, ignoreNULL = FALSE)
    output$tabla_comparativa <- renderTable({
    datos_masivos()$tabla_res
  })

  output$plot_error_condicional <- renderPlot({
    df <- datos_masivos()$df_error
    
    ggplot(df, aes(x = Theta_Real, y = SE, color = Metodo)) +
      geom_point(alpha = 0.35, size = 2) +
      geom_smooth(se = FALSE, linewidth = 1.3) +
      geom_hline(yintercept = input$se_cat_masivo, linetype = "dashed", color = "#7f8c8d") +
      scale_color_manual(values = c(
        "TRI Regular (Test Lineal Fijo)" = "#e74c3c",
        "TRI Adaptativo (CAT)" = "#27ae60"
      )) +
      coord_cartesian(ylim = c(0, 1)) +
      labs(
        title = "Precisión de la Medición según la Habilidad del Estudiante",
        subtitle = "Línea punteada: Error Estándar objetivo del CAT | Curvas suavizadas de tendencia",
        x = "Habilidad Real del Estudiante (Theta)",
        y = "Error Estándar de Estimación (SE)",
        color = "Enfoque de Evaluación"
      ) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })

  }

    shinyApp(ui = ui, server = server)
