# 1. Instalar y cargar librerías necesarias (solo instala la primera vez)
if (!require("catR")) install.packages("catR")
if (!require("ggplot2")) install.packages("ggplot2")

library(catR)
library(ggplot2)

set.seed(123) # Para que siempre les salgan los mismos resultados en la exposición

# ==============================================================================
# PASO 1: CREAR EL BANCO DE ÍTEMS CALIBRADO (Modelo 2PL: Discriminación 'a' y Dificultad 'b')
# ==============================================================================
banco <- genDichoMatrix(items = 100, model = "2PL", seed = 123)
head(banco) # Mira las columnas: a (discriminación), b (dificultad), c (azar=0), d (1)


# ==============================================================================
# PASO 2: SIMULACIÓN PASO A PASO DE UN ESTUDIANTE (Para mostrar la "caja negra")
# ==============================================================================
theta_real <- 1.2       # Habilidad real oculta del estudiante (en escala logit, ej. +1.2 es alto)
theta_est  <- 0         # Estimación inicial (asumimos habilidad media = 0)
se_est     <- 1         # Error estándar inicial
items_usados <- c()     # Ítems ya administrados
respuestas   <- c()     # 1 = Acierto, 0 = Fallo

# Tabla para guardar la historia paso a paso
historial <- data.frame(
  Paso = integer(),
  Item_ID = integer(),
  Dificultad_b = numeric(),
  Informacion_Fisher = numeric(),
  Respuesta = integer(),
  Theta_Estimado = numeric(),
  Error_Estandar = numeric()
)

# Simulamos hasta 15 preguntas o hasta que el Error Estándar sea menor a 0.30
for (paso in 1:15) {
  
  # A. Seleccionar el siguiente mejor ítem por Máxima Información de Fisher (MFI)
  sig_item <- nextItem(itemBank = banco, theta = theta_est, out = items_usados, criterion = "MFI")
  id_item  <- sig_item$item
  b_item   <- banco[id_item, "b"]
  info_item <- sig_item$info
  
  # B. Simular si el estudiante acierta (1) o falla (0) según su theta_real
  resp <- genPattern(th = theta_real, it = banco[id_item, , drop = FALSE])
  
  # C. Actualizar listas de ítems y respuestas
  items_usados <- c(items_usados, id_item)
  respuestas   <- c(respuestas, resp)
  
  # D. Recalcular habilidad (theta) y su error estándar (SE) usando Bayes Modal (BM)
  theta_est <- thetaEst(it = banco[items_usados, , drop = FALSE], x = respuestas, method = "BM")
  se_est    <- semTheta(th = theta_est, it = banco[items_usados, , drop = FALSE], x = respuestas, method = "BM")
  
  # Guardar en el historial
  historial <- rbind(historial, data.frame(
    Paso = paso,
    Item_ID = id_item,
    Dificultad_b = round(b_item, 2),
    Informacion_Fisher = round(info_item, 2),
    Respuesta = resp,
    Theta_Estimado = round(theta_est, 2),
    Error_Estandar = round(se_est, 2)
  ))
  
  # E. Regla de parada por precisión (si ya estamos seguros de su nivel, paramos)
  if (se_est <= 0.30) {
    cat("\n--> El CAT se detuvo en el paso", paso, "porque alcanzó precisión (SE <= 0.30)\n")
    break
  }
}

print(historial)

# Gráfico 1: Evolución de la habilidad estimada paso a paso
ggplot(historial, aes(x = Paso, y = Theta_Estimado)) +
  geom_line(color = "#1f78b4", size = 1.2) +
  geom_point(aes(color = factor(Respuesta)), size = 4) +
  geom_ribbon(aes(ymin = Theta_Estimado - Error_Estandar, 
                  ymax = Theta_Estimado + Error_Estandar), alpha = 0.2, fill = "#1f78b4") +
  geom_hline(yintercept = theta_real, linetype = "dashed", color = "darkred", size = 1) +
  scale_color_manual(values = c("0" = "#e31a1c", "1" = "#33a02c"), 
                     labels = c("0" = "Fallo (0)", "1" = "Acierto (1)")) +
  labs(title = "Evolución del CAT Paso a Paso",
       subtitle = paste("Línea roja punteada = Habilidad Real (", theta_real, ") | Banda azul = Error Estándar"),
       x = "Número de pregunta administrada", y = "Habilidad Estimada (Theta)", color = "Respuesta") +
  theme_minimal()


# ==============================================================================
# PASO 3: CONTRASTE MASIVO (200 Estudiantes): TEST LINEAL vs. CAT
# ==============================================================================
n_est <- 200
thetas_reales <- rnorm(n_est, mean = 0, sd = 1) # 200 estudiantes con habilidades normales

# 1. Prueba Lineal Fija (Todos responden los mismos 30 primeros ítems del banco)
items_fijos <- banco[1:30, ]
resp_lineal <- genPattern(th = thetas_reales, it = items_fijos)
est_lineal  <- sapply(1:n_est, function(i) thetaEst(it = items_fijos, x = resp_lineal[i, ], method = "BM"))
se_lineal   <- sapply(1:n_est, function(i) semTheta(th = est_lineal[i], it = items_fijos, x = resp_lineal[i, ], method = "BM"))

# 2. Prueba CAT (Regla de parada: SE <= 0.30, máximo 30 ítems)
sim_cat <- simulateRespondents(
  thetas = thetas_reales,
  itemBank = banco,
  start = list(theta = 0),
  test = list(method = "BM", itemSelect = "MFI"),
  stop = list(rule = "precision", thr = 0.30),
  final = list(method = "BM")
)
# ==============================================================================
# PASO 3: CONTRASTE MASIVO (200 Estudiantes): TEST LINEAL vs. CAT
# ==============================================================================
n_est <- 200
thetas_reales <- rnorm(n_est, mean = 0, sd = 1)

# 1. Prueba Lineal Fija (Todos responden los mismos 30 primeros ítems del banco)
items_fijos <- banco[1:30, ]
resp_lineal <- genPattern(th = thetas_reales, it = items_fijos)
est_lineal  <- sapply(1:n_est, function(i) thetaEst(it = items_fijos, x = resp_lineal[i, ], method = "BM"))
se_lineal   <- sapply(1:n_est, function(i) semTheta(th = est_lineal[i], it = items_fijos, x = resp_lineal[i, ], method = "BM"))

# 2. Prueba CAT (Misma precisión objetivo que el test fijo: SE <= 0.40)
sim_cat <- simulateRespondents(
  thetas = thetas_reales,
  itemBank = banco,
  start = list(theta = 0),
  test = list(method = "BM", itemSelect = "MFI"),
  stop = list(rule = "precision", thr = 0.40), # Igualamos precisión para comparar eficiencia
  final = list(method = "BM")
)
# Calcula el RMSE del test fijo para compararlo directamente con sim_cat$RMSE
rmse_lineal <- sqrt(mean((thetas_reales - est_lineal)^2))

comparacion <- data.frame(
  Metodo = c("Test Lineal (Fijo)", "Test Adaptativo (CAT)"),
  Items_Promedio = c(30, round(mean(sim_cat$testLength), 1)),
  Correlacion_Real = c(round(cor(thetas_reales, est_lineal), 3), 
                       round(sim_cat$correlation, 3)),
  Error_RMSE = c(round(rmse_lineal, 3), 
                 round(sim_cat$RMSE, 3))
)

cat("\n=== TABLA COMPARATIVA: LINEAL VS CAT (A IGUAL PRECISIÓN) ===\n")
print(comparacion)
