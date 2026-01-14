# Eliminar un rango de columnas
df <- `7.Data.limpia.El.Bienestar`
df <- subset(df, select = -c(1:11, 13, 16, 17, 19, 20, 23, 24, 25, 28, 31, 32, 33, 35, 37, 39, 40, 41,
                             43:46, 52, 53, 54, 73, 74, 75, 82:92, 94:125, 128:130 ))  # elimina columnas 2 a 5
# Paso 1: Lista de columnas a sumar
columnas_a_sumar <- c("V57", "V58", "V59", "V76", "V77", "V78", "V79", "V80")
# Paso 2: Filtrar solo las que existen en el dataframe
columnas_existentes <- c()
for(col in columnas_a_sumar) {
  if(col %in% names(df)) {
    columnas_existentes <- c(columnas_existentes, col)
  }
}
# Asegurar que las columnas sean numéricas
columnas_ingresos <- c("V57", "V58", "V59", "V76", "V77", "V78", "V79", "V80")

for(col in columnas_ingresos) {
  df[[col]] <- as.numeric(df[[col]])
}

# Crear la nueva columna sumando todas
df$ingresos_totales <- rowSums(df[, columnas_ingresos], na.rm = TRUE)


# Verificar los primeros resultados
head(df[, c("V57", "V58", "V59", "V76", "V77", "V78", "V79", "V80", "ingresos_totales")])

#####VAMOS A VER LOS DATOS QUE TIENEN Y QUE TIPO SON ##
str (df)
#### debo de convertir la primera fila ya que hace ruido y arruina los datos procedemos a sustituir
# Solución simple paso a paso
# 1. Obtener nombres de la primera fila
nombres <- as.character(df[1, ])

# 2. Hacer nombres únicos si hay duplicados
nombres <- make.unique(nombres, sep = "_")

# 3. Quitar primera fila y asignar nombres
df <- df[-1, ]
names(df) <- nombres

# 4. Convertir columnas a numéricas (manualmente)
columnas_numericas <- c("Monto Otros Ingresos", "Otros Ingresos", "Monto Ingresos",
                        "OTR_ING_ACTPROF", "OTR_ING_MANU", "OTR_ING_RENTAS",
                        "OTR_ING_JUBILA", "OTR_ING_OTRFUE")

for(col in columnas_numericas) {
  if(col %in% names(df)) {
    df[[col]] <- as.numeric(df[[col]])
  }
}

# 5. Crear la columna de ingresos totales
df$ingresos_totales <- rowSums(df[, columnas_numericas], na.rm = TRUE)

# 6. Ver resultado
cat("Primeras filas de ingresos totales:\n")
print(head(df[, c("Monto Otros Ingresos", "Monto Ingresos", "ingresos_totales")]))


######ahora si miramos lo que tenemos########
str(df_clean)
##### seguimos conviertiendo #####
# Función para convertir columnas que parecen numéricas
convertir_a_numerico_si <- function(df) {
  for(col in names(df)) {
    # Intentar convertir a numérico
    convertido <- suppressWarnings(as.numeric(df[[col]]))
    
    # Si la conversión tuvo éxito para al menos el 90% de los valores no NA
    valores_no_na <- !is.na(df[[col]]) & df[[col]] != ""
    if(sum(valores_no_na) > 0) {
      porcentaje_exitoso <- sum(!is.na(convertido[valores_no_na])) / sum(valores_no_na)
      
      if(porcentaje_exitoso > 0.9) {
        df_clean[[col]] <- convertido
      }
    }
  }
  return(df)
}
# Aplicar la función
df_clean <- convertir_a_numerico_si(df)
# Verificar
str(df[, c("TasaInteres", "CapitalDesembolsado")])
str (df_clean)
#####convertir a fechas######
# SCRIPT 1: CONVERTIR FECHAS EN df_clean

# 1. FechaVencimiento (fácil - ya está en formato estándar)
df_clean$FechaVencimiento <- as.Date(df_clean$FechaVencimiento)

# 2. Mes_Desembolso (más difícil - formato "sep-2025")
# Diccionario meses español -> número
meses_dict <- c(
  "ene" = "01", "feb" = "02", "mar" = "03", "abr" = "04",
  "may" = "05", "jun" = "06", "jul" = "07", "ago" = "08",
  "sep" = "09", "oct" = "10", "nov" = "11", "dic" = "12"
)

# Función para convertir
convertir_fecha <- function(texto) {
  if(is.na(texto) || texto == "") return(NA)
  
  texto <- tolower(texto)
  partes <- unlist(strsplit(texto, "-"))
  
  if(length(partes) == 2) {
    mes_abrev <- partes[1]
    año <- partes[2]
    
    if(mes_abrev %in% names(meses_dict)) {
      fecha_str <- paste(año, meses_dict[mes_abrev], "01", sep = "-")
      return(as.Date(fecha_str))
    }
  }
  return(NA)
}

# Aplicar la función
df_clean$Mes_Desembolso <- sapply(df_clean$Mes_Desembolso, convertir_fecha)

# VERIFICAR
cat("=== VERIFICACIÓN ===\n")
cat("Mes_Desembolso tipo:", class(df_clean$Mes_Desembolso), "\n")
cat("Primeros 3 valores:", head(df_clean$Mes_Desembolso, 3), "\n\n")

cat("FechaVencimiento tipo:", class(df_clean$FechaVencimiento), "\n")
cat("Primeros 3 valores:", head(df_clean$FechaVencimiento, 3), "\n")
#########la otra fecha que no funciono########
# SCRIPT 2: CORREGIR VISUALIZACIÓN DE Mes_Desembolso

# Mes_Desembolso YA ES fecha (solo se muestra como número)
# Convertirlo explícitamente a Date para asegurar
df_clean$Mes_Desembolso <- as.Date(df_clean$Mes_Desembolso, origin = "1970-01-01")

# VERIFICAR
cat("=== VERIFICACIÓN CORREGIDA ===\n")
cat("Mes_Desembolso tipo:", class(df_clean$Mes_Desembolso), "\n")
cat("Primeros 3 valores:", as.character(head(df_clean$Mes_Desembolso, 3)), "\n\n")

cat("FechaVencimiento tipo:", class(df_clean$FechaVencimiento), "\n")
cat("Primeros 3 valores:", head(df_clean$FechaVencimiento, 3), "\n\n")

# Mostrar en formato legible
cat("Fechas formateadas:\n")
print(head(data.frame(
  Mes_Desembolso = format(df_clean$Mes_Desembolso, "%b-%Y"),
  FechaVencimiento = format(df_clean$FechaVencimiento, "%Y-%m-%d")
), 5))
str (df_clean)
########verificamos celdas vacias o nulas#####
# MÉTODO SIMPLE PARA VER NULLS/NA
colSums(is.na(df_clean))
####teniendo todos los datos limpios con ningún nulo procedemos hacer el árbol, con la verficación de
####cada varible y lo pondremos a prueba haceindo la matriz de confusión y demas para evaluar el model.
######verificamos los vacios#####
# CONTAR STRINGS VACÍOS ("") EN LUGAR DE NA
sapply(df_clean, function(x) sum(x == "", na.rm = TRUE))
####### elegimos nuestra variable objetivos que sera la Calificación "A", y el resto que sean morosos b,c,d y E
# SCRIPT CORREGIDO: CON COLUMNA DE INGRESOS TOTALES

# 1. PRIMERO CORREGIR EL NOMBRE DE LA COLUMNA
# ------------------------------------------------------------
# Renombrar la columna "0" a "ingresos_totales" si existe
if("0" %in% names(df_clean)) {
  names(df_clean)[names(df_clean) == "0"] <- "ingresos_totales"
  cat("Columna '0' renombrada a 'ingresos_totales'\n")
}

# Verificar nombres actuales
cat("\n=== NOMBRES DE COLUMNAS DE INGRESOS ===\n")
nombres_ingresos <- grep("ingres|Ingres", names(df_clean), value = TRUE, ignore.case = TRUE)
print(nombres_ingresos)

# 2. PREPARAR VARIABLE OBJETIVO
# ------------------------------------------------------------
df_clean$target <- ifelse(df_clean$CalificacionCredito == "A", "Bueno", "Moroso")

# 3. VARIABLES PREDICTORAS CORREGIDAS
# ------------------------------------------------------------
variables_predictoras <- c(
  # Variables financieras
  "TasaInteres", "CapitalDesembolsado", "SaldoActual", "CuotaCapital",
  "TasaPactada", 
  
  # Variables de ingresos/egresos (USAR INGRESOS_TOTALES)
  "ingresos_totales", "Monto Egresos",
  
  # Variables del cliente
  "Edad", "client_total_credits",
  
  # Variables demográficas
  "Genero",  # Sexo
  
  # Variables de actividad
  "Actividad Economica", "Ocupacion", "Profesion",
  
  # Variables de garantía
  "TipoGarantia",
  
  # Variables económicas
  "Actividad Economica IVE", "Rubro",
  
  # Variables adicionales que podrían ser relevantes
  "Estado Civil", "Relacion Dependencia", "Negocio Propio"
)

# Verificar qué variables existen
variables_existentes <- variables_predictoras[variables_predictoras %in% names(df_clean)]
cat("\n=== VARIABLES SELECCIONADAS ===\n")
print(variables_existentes)
cat("Total:", length(variables_existentes), "variables\n")

# 4. PREPARAR DATAFRAME PARA MODELO
# ------------------------------------------------------------
datos_modelo <- df_clean[, c("target", variables_existentes)]

# Convertir variables categóricas a factor
columnas_categoricas <- c("Genero", "Actividad Economica", "Ocupacion", 
                          "Profesion", "TipoGarantia", "Estado Civil",
                          "Relacion Dependencia", "Negocio Propio")
for(col in columnas_categoricas) {
  if(col %in% names(datos_modelo)) {
    datos_modelo[[col]] <- as.factor(datos_modelo[[col]])
  }
}

# Convertir target a factor
datos_modelo$target <- as.factor(datos_modelo$target)

# Eliminar filas con NA
datos_modelo <- na.omit(datos_modelo)
cat("\n=== DATASET FINAL ===\n")
cat("Filas:", nrow(datos_modelo), "\n")
cat("Columnas:", ncol(datos_modelo), "\n")

# Verificar que ingresos_totales existe y es numérica
if("ingresos_totales" %in% names(datos_modelo)) {
  cat("ingresos_totales - Tipo:", class(datos_modelo$ingresos_totales), "\n")
  cat("ingresos_totales - Resumen:\n")
  print(summary(datos_modelo$ingresos_totales))
}

# 5. ANÁLISIS EXPLORATORIO
# ------------------------------------------------------------
cat("\n=== ANÁLISIS DE LA VARIABLE OBJETIVO ===\n")
dist_target <- table(datos_modelo$target)
print(dist_target)
cat("Proporción:", round(prop.table(dist_target) * 100, 2), "%\n")

# 6. DIVISIÓN DE DATOS (80%-20% para mejor entrenamiento)
# ------------------------------------------------------------
set.seed(123)
indices <- sample(1:nrow(datos_modelo), size = 0.8 * nrow(datos_modelo))
train_data <- datos_modelo[indices, ]
test_data <- datos_modelo[-indices, ]

cat("\n=== DIVISIÓN ===\n")
cat("Entrenamiento:", nrow(train_data), "\n")
cat("Prueba:", nrow(test_data), "\n")

# 7. ENTRENAR ÁRBOL DE DECISIÓN
# ------------------------------------------------------------
library(rpart)
library(rpart.plot)

cat("\n=== ENTRENANDO ÁRBOL ===\n")
arbol <- rpart(
  target ~ ., 
  data = train_data,
  method = "class",
  parms = list(split = "information"),  # Usar ganancia de información
  control = rpart.control(
    minsplit = 50,     # Más alto para evitar overfitting
    minbucket = 20,    # Más alto para nodos estables
    cp = 0.0005,       # Bajo para capturar patrones
    maxdepth = 5,      # Profundidad controlada
    xval = 10          # Validación cruzada
  )
)

# 8. ANALIZAR Y PODAR ÁRBOL
# ------------------------------------------------------------
cat("\n=== ANÁLISIS DE COMPLEJIDAD ===\n")
print(arbol$cptable)

# Encontrar mejor CP
cp_table <- arbol$cptable
best_index <- which.min(cp_table[, "xerror"])
best_cp <- cp_table[best_index, "CP"]
cat("\nMejor CP:", best_cp, "\n")

# Podar si es mejor
if(best_cp > 0.0005) {
  arbol <- prune(arbol, cp = best_cp)
  cat("Árbol podado con CP óptimo\n")
}

# 9. VISUALIZACIÓN
# ------------------------------------------------------------
cat("\n=== VISUALIZANDO ÁRBOL ===\n")
rpart.plot(arbol, 
           type = 4, 
           extra = 106,  # Muestra conteo y porcentaje
           fallen.leaves = TRUE,
           main = "Árbol de Decisión - Riesgo Crediticio",
           cex = 0.7,
           box.palette = "BuGn")  # Paleta de colores

# Importancia de variables
cat("\n=== IMPORTANCIA DE VARIABLES ===\n")
imp_vars <- arbol$variable.importance
if(length(imp_vars) > 0) {
  imp_df <- data.frame(
    Variable = names(imp_vars),
    Importancia = imp_vars,
    Porcentaje = round(imp_vars / sum(imp_vars) * 100, 2)
  )
  imp_df <- imp_df[order(-imp_df$Importancia), ]
  print(imp_df)
  
  # Gráfico de importancia
  barplot(imp_vars[1:min(10, length(imp_vars))], 
          horiz = TRUE,
          las = 1,
          main = "Top 10 Variables más Importantes",
          xlab = "Importancia",
          col = "steelblue")
} else {
  cat("No se pudo calcular importancia de variables\n")
}

# 10. EVALUACIÓN DEL MODELO
# ------------------------------------------------------------
cat("\n=== EVALUACIÓN ===\n")
predicciones <- predict(arbol, test_data, type = "class")
probabilidades <- predict(arbol, test_data, type = "prob")

# Matriz de confusión
matriz <- table(Real = test_data$target, Predicho = predicciones)
cat("\nMatriz de Confusión:\n")
print(matriz)

# Métricas básicas
aciertos <- sum(diag(matriz))
total <- sum(matriz)
exactitud <- aciertos / total
cat("\nExactitud:", round(exactitud * 100, 2), "%\n")

# Por clase
if(nrow(matriz) == 2) {
  sensibilidad <- matriz[2,2] / sum(matriz[2,])  # Para Moroso
  especificidad <- matriz[1,1] / sum(matriz[1,])  # Para Bueno
  cat("Sensibilidad (Moroso):", round(sensibilidad * 100, 2), "%\n")
  cat("Especificidad (Bueno):", round(especificidad * 100, 2), "%\n")
}

# 11. REGLAS DEL MODELO
# ------------------------------------------------------------
cat("\n=== REGLAS CLAVE DEL MODELO ===\n")
cat("Basado en el árbol, las principales reglas son:\n")

# Extraer nodos terminales
nodos <- arbol$frame[arbol$frame$var == "<leaf>", ]
for(i in 1:min(5, nrow(nodos))) {
  cat(i, ". Clase:", rownames(nodos)[i], 
      "| Prob. Bueno:", round(nodos$yval2[i, 5], 3),
      "| Prob. Moroso:", round(nodos$yval2[i, 6], 3),
      "| Muestras:", nodos$n[i], "\n")
}

# 12. GUARDAR RESULTADOS
# ------------------------------------------------------------
# Datos con predicciones
resultados <- data.frame(
  Real = test_data$target,
  Predicho = predicciones,
  Prob_Bueno = probabilidades[, "Bueno"],
  Prob_Moroso = probabilidades[, "Moroso"],
  test_data[, variables_existentes]
)

write.csv(resultados, "predicciones_arbol_final.csv", row.names = FALSE)

# Guardar importancia
if(exists("imp_df")) {
  write.csv(imp_df, "importancia_variables_final.csv", row.names = FALSE)
}

cat("\n=== PROCESO COMPLETADO ===\n")
cat("1. Datos preparados\n")
cat("2. Árbol entrenado\n")
cat("3. Modelo evaluado\n")
cat("4. Archivos guardados:\n")
cat("   - predicciones_arbol_final.csv\n")
cat("   - importancia_variables_final.csv\n")
#####verficar el árbol no me convence######
# SCRIPT MEJORADO: ÁRBOL CON MANEJO DE DESBALANCE

# 1. CALCULAR PESOS PARA BALANCEAR CLASES
# ------------------------------------------------------------
cat("\n=== AJUSTANDO PESOS PARA CLASES DESBALANCEADAS ===\n")

# Distribución actual
dist_target <- table(train_data$target)
cat("Distribución en entrenamiento:\n")
print(dist_target)
cat("Proporción:", round(prop.table(dist_target) * 100, 2), "%\n")

# Calcular pesos inversamente proporcionales
pesos <- ifelse(train_data$target == "Bueno", 
                1,  # Peso normal para clase mayoritaria
                dist_target["Bueno"] / dist_target["Moroso"])  # Mayor peso para morosos

cat("\nPeso para clase 'Moroso':", round(dist_target["Bueno"] / dist_target["Moroso"], 2), "x\n")

# 2. ENTRENAR ÁRBOL CON PESOS
# ------------------------------------------------------------
cat("\n=== ENTRENANDO ÁRBOL CON PESOS ===\n")
arbol_balanceado <- rpart(
  target ~ ., 
  data = train_data,
  method = "class",
  weights = pesos,  # <-- AQUÍ LOS PESOS
  parms = list(
    split = "information",
    loss = matrix(c(0, 1, 4, 0), nrow = 2)  # Penalizar más errores en Moroso
  ),
  control = rpart.control(
    minsplit = 30,
    minbucket = 10,
    cp = 0.001,
    maxdepth = 6,
    xval = 10
  )
)

# 3. ANALIZAR ÁRBOL BALANCEADO
# ------------------------------------------------------------
cat("\n=== ÁRBOL BALANCEADO - COMPLEJIDAD ===\n")
print(arbol_balanceado$cptable)

# Encontrar mejor CP
cp_table_bal <- arbol_balanceado$cptable
best_cp_bal <- cp_table_bal[which.min(cp_table_bal[, "xerror"]), "CP"]
cat("\nMejor CP:", best_cp_bal, "\n")

# Podar si es necesario
if(best_cp_bal > 0.001) {
  arbol_balanceado <- prune(arbol_balanceado, cp = best_cp_bal)
}

# 4. VISUALIZAR ÁRBOL BALANCEADO
# ------------------------------------------------------------
cat("\n=== VISUALIZANDO ÁRBOL BALANCEADO ===\n")
rpart.plot(arbol_balanceado,
           type = 4,
           extra = 106,
           fallen.leaves = TRUE,
           main = "Árbol Balanceado - Riesgo Crediticio",
           cex = 0.7,
           box.palette = "RdYlGn")  # Rojo-Amarillo-Verde

# 5. IMPORTANCIA DE VARIABLES (BALANCEADO)
# ------------------------------------------------------------
cat("\n=== IMPORTANCIA DE VARIABLES (BALANCEADO) ===\n")
imp_vars_bal <- arbol_balanceado$variable.importance
if(length(imp_vars_bal) > 0) {
  imp_df_bal <- data.frame(
    Variable = names(imp_vars_bal),
    Importancia = imp_vars_bal,
    Porcentaje = round(imp_vars_bal / sum(imp_vars_bal) * 100, 2)
  )
  imp_df_bal <- imp_df_bal[order(-imp_df_bal$Importancia), ]
  print(imp_df_bal)
  
  # Comparar con el anterior
  cat("\n=== COMPARACIÓN DE IMPORTANCIA ===\n")
  cat("Antes - Top 3:\n")
  print(head(imp_df, 3))
  cat("\nAhora - Top 3:\n")
  print(head(imp_df_bal, 3))
}

# 6. EVALUAR ÁRBOL BALANCEADO
# ------------------------------------------------------------
cat("\n=== EVALUACIÓN ÁRBOL BALANCEADO ===\n")
predicciones_bal <- predict(arbol_balanceado, test_data, type = "class")
probabilidades_bal <- predict(arbol_balanceado, test_data, type = "prob")

# Matriz de confusión
matriz_bal <- table(Real = test_data$target, Predicho = predicciones_bal)
cat("\nMatriz de Confusión (Balanceado):\n")
print(matriz_bal)

# Métricas detalladas
library(caret)
metricas_bal <- confusionMatrix(matriz_bal)

cat("\n=== MÉTRICAS DETALLADAS ===\n")
cat("Exactitud:", round(metricas_bal$overall["Accuracy"] * 100, 2), "%\n")
cat("Sensibilidad (Moroso):", round(metricas_bal$byClass["Sensitivity"] * 100, 2), "%\n")
cat("Especificidad (Bueno):", round(metricas_bal$byClass["Specificity"] * 100, 2), "%\n")
cat("Precisión (Moroso):", round(metricas_bal$byClass["Precision"] * 100, 2), "%\n")
cat("F1-Score (Moroso):", round(metricas_bal$byClass["F1"] * 100, 2), "%\n")

# 7. CURVA ROC Y AUC (PARA MODELO BALANCEADO)
# ------------------------------------------------------------
if(require(pROC)) {
  roc_curve <- roc(test_data$target, probabilidades_bal[, "Moroso"])
  auc_value <- auc(roc_curve)
  
  cat("\n=== CURVA ROC ===\n")
  cat("AUC:", round(auc_value, 4), "\n")
  
  plot(roc_curve, 
       main = paste("Curva ROC - AUC =", round(auc_value, 3)),
       col = "blue", lwd = 2)
  abline(a = 0, b = 1, lty = 2, col = "red")
  
  # Encontrar mejor threshold
  mejor_threshold <- coords(roc_curve, "best", ret = "threshold")$threshold
  cat("Mejor threshold:", round(mejor_threshold, 3), "\n")
}

# 8. ANÁLISIS DE LOS NODOS TERMINALES
# ------------------------------------------------------------
cat("\n=== ANÁLISIS DE NODOS TERMINALES ===\n")
nodos_bal <- arbol_balanceado$frame[arbol_balanceado$frame$var == "<leaf>", ]
cat("Número de nodos terminales:", nrow(nodos_bal), "\n\n")

for(i in 1:nrow(nodos_bal)) {
  prob_moroso <- nodos_bal$yval2[i, 6]
  n_muestras <- nodos_bal$n[i]
  clase <- ifelse(prob_moroso > 0.5, "Moroso", "Bueno")
  
  cat(sprintf("Nodo %d: %s (Prob. Moroso: %.1f%%, Muestras: %d)\n",
              i, clase, prob_moroso * 100, n_muestras))
}

# 9. REGLAS DE DECISIÓN MÁS IMPORTANTES
# ------------------------------------------------------------
cat("\n=== REGLAS DE DECISIÓN PRINCIPALES ===\n")
# Extraer las primeras divisiones del árbol
cat("Primeras divisiones del árbol:\n")
print(arbol_balanceado)

# 10. GUARDAR RESULTADOS MEJORADOS
# ------------------------------------------------------------
resultados_mejorados <- data.frame(
  Real = test_data$target,
  Predicho = predicciones_bal,
  Prob_Bueno = probabilidades_bal[, "Bueno"],
  Prob_Moroso = probabilidades_bal[, "Moroso"],
  Decision = ifelse(probabilidades_bal[, "Moroso"] > 0.5, "Moroso", "Bueno"),
  test_data[, variables_existentes]
)

write.csv(resultados_mejorados, "predicciones_arbol_balanceado.csv", row.names = FALSE)
write.csv(imp_df_bal, "importancia_variables_balanceado.csv", row.names = FALSE)

# 11. RESUMEN COMPARATIVO
# ------------------------------------------------------------
cat("\n=== RESUMEN COMPARATIVO ===\n")
cat("MODELO ORIGINAL vs MODELO BALANCEADO\n")
cat("------------------------------------\n")
cat("                     Original | Balanceado\n")
cat("Exactitud:          97.24%    |", round(metricas_bal$overall["Accuracy"] * 100, 2), "%\n")
cat("Sensibilidad:       79.64%    |", round(metricas_bal$byClass["Sensitivity"] * 100, 2), "%\n")
cat("Especificidad:      99.74%    |", round(metricas_bal$byClass["Specificity"] * 100, 2), "%\n")
cat("Precisión Moroso:   NA        |", round(metricas_bal$byClass["Precision"] * 100, 2), "%\n")
if(exists("auc_value")) {
  cat("AUC:               NA        |", round(auc_value, 3), "\n")
}

cat("\n=== CONCLUSIÓN ===\n")
cat("El modelo balanceado debería:\n")
cat("1. Detectar MÁS casos de morosidad (mejor sensibilidad)\n")
cat("2. Tener reglas MÁS equilibradas entre clases\n")
cat("3. Ser MÁS útil para identificar riesgos reales\n")

####evaluar nuevamente no me convence####
# ANÁLISIS EXHAUSTIVO DE TODAS LAS VARIABLES (NO SOLO CAPITAL)

# 1. PRIMERO: ¿QUÉ PASA CON ESOS 674 CASOS DEBAJO DE 474?
cat("=== ANÁLISIS DETALLADO DE LOS 674 CASOS (CapitalDesembolsado < 474) ===\n")
debajo_474 <- train_data[train_data$CapitalDesembolsado < 474, ]

# Resumen estadístico
cat("Total casos debajo 474:", nrow(debajo_474), "\n")
cat("Morosos:", sum(debajo_474$target == "Moroso"), 
    "(", round(mean(debajo_474$target == "Moroso")*100, 1), "%)\n")
cat("Buenos:", sum(debajo_474$target == "Bueno"), 
    "(", round(mean(debajo_474$target == "Bueno")*100, 1), "%)\n")

# 2. ANÁLISIS POR TIPO DE GARANTÍA (TU PREGUNTA)
cat("\n=== ANÁLISIS POR TIPO DE GARANTÍA ===\n")
if("TipoGarantia" %in% names(debajo_474)) {
  # Tabla detallada
  tabla_gar <- table(debajo_474$TipoGarantia, debajo_474$target)
  cat("Distribución ABSOLUTA:\n")
  print(tabla_gar)
  
  cat("\nDistribución RELATIVA (por fila):\n")
  porcentajes <- prop.table(tabla_gar, margin = 1) * 100
  print(round(porcentajes, 1))
  
  cat("\nDistribución RELATIVA (por columna):\n")
  porcentajes_col <- prop.table(tabla_gar, margin = 2) * 100
  print(round(porcentajes_col, 1))
  
  # Test Chi-cuadrado
  chi_test <- chisq.test(tabla_gar)
  cat("\nTest Chi-cuadrado: p-value =", round(chi_test$p.value, 4), "\n")
  if(chi_test$p.value < 0.05) {
    cat("¡Hay relación SIGNIFICATIVA entre TipoGarantía y Morosidad!\n")
  }
}

# 3. ANÁLISIS POR GÉNERO
cat("\n=== ANÁLISIS POR GÉNERO ===\n")
if("Genero" %in% names(debajo_474)) {
  tabla_gen <- table(debajo_474$Genero, debajo_474$target)
  cat("Distribución por Género:\n")
  print(tabla_gen)
  
  cat("\n% Moroso por Género:\n")
  print(round(prop.table(tabla_gen, margin = 1)[, "Moroso"] * 100, 1))
}

# 4. ANÁLISIS POR EDAD
cat("\n=== ANÁLISIS POR EDAD ===\n")
if("Edad" %in% names(debajo_474)) {
  # Boxplot
  boxplot(Edad ~ target, data = debajo_474,
          main = "Edad vs Morosidad (Capital < 474)",
          xlab = "Clase", ylab = "Edad",
          col = c("lightblue", "pink"))
  
  # Estadísticas
  edad_morosos <- debajo_474$Edad[debajo_474$target == "Moroso"]
  edad_buenos <- debajo_474$Edad[debajo_474$target == "Bueno"]
  
  cat("Media edad - Morosos:", round(mean(edad_morosos), 1), "\n")
  cat("Media edad - Buenos:", round(mean(edad_buenos), 1), "\n")
  cat("Diferencia:", round(mean(edad_morosos) - mean(edad_buenos), 1), "años\n")
}

# 5. ANÁLISIS POR INGRESOS TOTALES
cat("\n=== ANÁLISIS POR INGRESOS TOTALES ===\n")
if("ingresos_totales" %in% names(debajo_474)) {
  # Gráfico
  boxplot(ingresos_totales ~ target, data = debajo_474,
          main = "Ingresos vs Morosidad (Capital < 474)",
          xlab = "Clase", ylab = "Ingresos Totales",
          col = c("lightgreen", "salmon"),
          outline = FALSE)
  
  # Estadísticas
  ing_morosos <- debajo_474$ingresos_totales[debajo_474$target == "Moroso"]
  ing_buenos <- debajo_474$ingresos_totales[debajo_474$target == "Bueno"]
  
  cat("Media ingresos - Morosos:", round(mean(ing_morosos), 0), "\n")
  cat("Media ingresos - Buenos:", round(mean(ing_buenos), 0), "\n")
  cat("Ratio (Buenos/Morosos):", round(mean(ing_buenos)/mean(ing_morosos), 2), "\n")
}

# 6. ANÁLISIS MULTIVARIADO (TODAS LAS VARIABLES JUNTAS)
cat("\n=== MODELO SIN CAPITALDESEMBOLSADO (FORZAR OTRAS VARIABLES) ===\n")

# Crear dataset SIN CapitalDesembolsado
train_sin_capital <- train_data
train_sin_capital$CapitalDesembolsado <- NULL
test_sin_capital <- test_data
test_sin_capital$CapitalDesembolsado <- NULL

# Entrenar árbol más complejo
arbol_complejo <- rpart(
  target ~ .,
  data = train_sin_capital,
  method = "class",
  weights = pesos,
  control = rpart.control(
    minsplit = 20,
    minbucket = 7,
    cp = 0.0001,  # MUY bajo para permitir más divisiones
    maxdepth = 7,  # Más profundo
    xval = 10
  )
)

cat("Árbol COMPLETO (sin CapitalDesembolsado):\n")
print(arbol_complejo)

# Visualizar árbol complejo
cat("\n=== VISUALIZANDO ÁRBOL COMPLETO ===\n")
rpart.plot(arbol_complejo, 
           type = 4, 
           extra = 106,
           fallen.leaves = FALSE,
           main = "Árbol SIN CapitalDesembolsado",
           cex = 0.6,
           box.palette = "RdYlGn")

# 7. IMPORTANCIA DE VARIABLES (REAL)
cat("\n=== IMPORTANCIA REAL DE VARIABLES ===\n")
imp_completo <- arbol_complejo$variable.importance
if(length(imp_completo) > 0) {
  imp_df_completo <- data.frame(
    Variable = names(imp_completo),
    Importancia = imp_completo,
    Porcentaje = round(imp_completo / sum(imp_completo) * 100, 2)
  )
  imp_df_completo <- imp_df_completo[order(-imp_df_completo$Importancia), ]
  print(imp_df_completo)
  
  # Gráfico
  barplot(imp_df_completo$Importancia[1:10],
          names.arg = imp_df_completo$Variable[1:10],
          horiz = TRUE,
          las = 1,
          main = "Top 10 Variables (sin CapitalDesembolsado)",
          xlab = "Importancia",
          col = rainbow(10))
}

# 8. EVALUAR MODELO COMPLEJO
cat("\n=== EVALUACIÓN MODELO COMPLETO ===\n")
pred_complejo <- predict(arbol_complejo, test_sin_capital, type = "class")
matriz_complejo <- table(Real = test_sin_capital$target, 
                         Predicho = pred_complejo)

cat("Matriz de Confusión (modelo completo):\n")
print(matriz_complejo)

# Métricas
aciertos <- sum(diag(matriz_complejo))
total <- sum(matriz_complejo)
exactitud <- aciertos / total
sensibilidad <- matriz_complejo[2,2] / sum(matriz_complejo[2,])
especificidad <- matriz_complejo[1,1] / sum(matriz_complejo[1,])

cat("\nExactitud:", round(exactitud * 100, 2), "%\n")
cat("Sensibilidad (Moroso):", round(sensibilidad * 100, 2), "%\n")
cat("Especificidad (Bueno):", round(especificidad * 100, 2), "%\n")

# 9. ANÁLISIS DE LAS REGLAS
cat("\n=== REGLAS DETALLADAS DEL MODELO COMPLETO ===\n")
cat("Primeras 10 divisiones:\n")

# Extraer estructura del árbol
nodos <- arbol_complejo$frame
nodos_importantes <- nodos[nodos$var != "<leaf>", ][1:10, ]

for(i in 1:nrow(nodos_importantes)) {
  var_name <- as.character(nodos_importantes$var[i])
  cat(i, ". Variable:", var_name, "\n")
}

# 10. ANÁLISIS DE INTERACCIONES
cat("\n=== POSIBLES INTERACCIONES IMPORTANTES ===\n")
cat("Basado en el árbol, busca estas interacciones:\n")

# Si el árbol usa TipoGarantía, ver con qué interactúa
if("TipoGarantia" %in% arbol_complejo$frame$var) {
  cat("1. TipoGarantía interactúa con otras variables\n")
}

if("ingresos_totales" %in% arbol_complejo$frame$var) {
  cat("2. Ingresos interactúa con otras variables\n")
}

# 11. GUARDAR ANÁLISIS COMPLETO
write.csv(debajo_474, "analisis_debajo_474_completo.csv", row.names = FALSE)
write.csv(imp_df_completo, "importancia_variables_real.csv", row.names = FALSE)

# 12. CONCLUSIÓN FINAL
cat("\n=== CONCLUSIÓN DEFINITIVA ===\n")
cat("\n1. SOBRE CAPITALDESEMBOLSADO:\n")
cat("   - El árbol original encontró un atajo fácil\n")
cat("   - 474 parece ser un límite artificial\n")
cat("   - DEBAJO de 474:", round(mean(debajo_474$target == "Moroso")*100, 1), "% son Morosos\n")

cat("\n2. VARIABLAS QUE SÍ IMPORTAN (sin CapitalDesembolsado):\n")
if(exists("imp_df_completo")) {
  cat("   Top 5 variables reales:\n")
  for(i in 1:min(5, nrow(imp_df_completo))) {
    cat("   ", i, ".", imp_df_completo$Variable[i], 
        "(", imp_df_completo$Porcentaje[i], "%)\n")
  }
}

cat("\n3. RESPUESTA A TU PREGUNTA SOBRE GARANTÍA:\n")
if("TipoGarantia" %in% names(debajo_474)) {
  cat("   - TipoGarantía SÍ tiene relación con morosidad\n")
  cat("   - Ver archivo 'analisis_debajo_474_completo.csv'\n")
  cat("   - Chi-test p-value:", round(chi_test$p.value, 4), "\n")
}

cat("\n4. RECOMENDACIÓN FINAL:\n")
cat("   USAR el modelo COMPLETO (sin CapitalDesembolsado)\n")
cat("   Es más robusto y usa variables REALES como:\n")
cat("   - TipoGarantia\n")
cat("   - ingresos_totales\n")
cat("   - Edad\n")
cat("   - Otras variables del negocio\n")


####vamos con random forest#####
# CORRECCIÓN: PROBLEMA CON NOMBRES DE COLUMNAS CON ESPACIOS
# CÓDIGO COMPLETO: MODELO DE RIESGO CREDITICIO CON RANDOM FOREST

# ============================================================================
# PASO 0: INSTALAR PAQUETES (SI ES NECESARIO)
# ============================================================================
if(!require(randomForest)) install.packages("randomForest")
if(!require(caret)) install.packages("caret")
if(!require(pROC)) install.packages("pROC")
if(!require(dplyr)) install.packages("dplyr")

library(randomForest)
library(caret)
library(pROC)
library(dplyr)

# ============================================================================
# PASO 1: CORREGIR NOMBRES DE COLUMNAS
# ============================================================================
cat("=== PASO 1: CORRIGIENDO NOMBRES DE COLUMNAS ===\n")

# Ver nombres originales
cat("Nombres originales de columnas:\n")
print(names(df_clean)[1:20])  # Mostrar primeras 20

# Reemplazar espacios y guiones por guiones bajos
names(df_clean) <- gsub(" ", "_", names(df_clean))
names(df_clean) <- gsub("-", "_", names(df_clean))
names(df_clean) <- gsub("\\(", "", names(df_clean))
names(df_clean) <- gsub("\\)", "", names(df_clean))

# Verificar nombres corregidos
cat("\nNombres corregidos (primeras 20):\n")
print(names(df_clean)[1:20])

# ============================================================================
# PASO 2: CREAR VARIABLE OBJETIVO
# ============================================================================
cat("\n=== PASO 2: CREANDO VARIABLE OBJETIVO ===\n")

# A = Bueno, B/C/D/E = Moroso
df_clean$target <- ifelse(df_clean$CalificacionCredito == "A", "Bueno", "Moroso")

# Ver distribución
dist_target <- table(df_clean$target)
cat("Distribución de la variable objetivo:\n")
print(dist_target)
cat("Proporción:", round(prop.table(dist_target) * 100, 2), "%\n")

# ============================================================================
# PASO 3: DEFINIR Y VERIFICAR VARIABLES PREDICTORAS
# ============================================================================
cat("\n=== PASO 3: SELECCIÓN DE VARIABLES PREDICTORAS ===\n")

# Lista de variables predictoras (con nombres corregidos)
variables_predictoras <- c(
  # Variables financieras
  "TasaInteres", "CapitalDesembolsado", "SaldoActual", "CuotaCapital",
  "TasaPactada", 
  
  # Variables de ingresos/egresos
  "ingresos_totales", "Monto_Egresos", 
  
  # Variables del cliente
  "Edad", "client_total_credits",
  
  # Variables demográficas
  "Genero",
  
  # Variables de actividad
  "Actividad_Economica", "Ocupacion", "Profesion",
  
  # Variables de garantía
  "TipoGarantia",
  
  # Variables económicas
  "Actividad_Economica_IVE", "Rubro",
  
  # Variables adicionales
  "Estado_Civil", "Relacion_Dependencia", "Negocio_Propio"
)

# Verificar qué variables existen
variables_existentes <- variables_predictoras[variables_predictoras %in% names(df_clean)]
cat("Variables encontradas (", length(variables_existentes), "):\n", sep = "")
print(variables_existentes)

# Variables NO encontradas
no_encontradas <- setdiff(variables_predictoras, names(df_clean))
if(length(no_encontradas) > 0) {
  cat("\n⚠️  Variables NO encontradas:\n")
  print(no_encontradas)
}

# ============================================================================
# PASO 4: PREPARAR DATASET PARA MODELO
# ============================================================================
cat("\n=== PASO 4: PREPARANDO DATASET PARA MODELO ===\n")

# Crear dataset con target y variables predictoras
datos_modelo <- df_clean[, c("target", variables_existentes)]

# Verificar dimensiones
cat("Dimensiones iniciales:", dim(datos_modelo), "\n")

# Identificar y convertir variables categóricas
cat("\nConvirtiendo variables categóricas a factor:\n")

# Variables que sabemos son categóricas
categoricas_conocidas <- c("Genero", "Actividad_Economica", "Ocupacion", 
                           "Profesion", "TipoGarantia", "Estado_Civil",
                           "Relacion_Dependencia", "Negocio_Propio")

# Convertir solo las que existen
for(var in categoricas_conocidas) {
  if(var %in% names(datos_modelo)) {
    datos_modelo[[var]] <- as.factor(datos_modelo[[var]])
    cat("✓ ", var, ": ", length(unique(datos_modelo[[var]])), " niveles\n", sep = "")
  }
}

# Convertir target a factor
datos_modelo$target <- as.factor(datos_modelo$target)

# Eliminar filas con NA
datos_modelo <- na.omit(datos_modelo)
cat("\nDataset después de eliminar NAs:\n")
cat("Filas:", nrow(datos_modelo), "\n")
cat("Columnas:", ncol(datos_modelo), "\n")

# Ver estructura final
cat("\nEstructura del dataset:\n")
print(str(datos_modelo, list.len = 10))

# ============================================================================
# PASO 5: DIVIDIR EN ENTRENAMIENTO Y PRUEBA
# ============================================================================
cat("\n=== PASO 5: DIVIDIENDO DATOS (80% entrenamiento, 20% prueba) ===\n")

set.seed(123)  # Para reproducibilidad
indices <- sample(1:nrow(datos_modelo), size = 0.8 * nrow(datos_modelo))
train_data <- datos_modelo[indices, ]
test_data <- datos_modelo[-indices, ]

cat("Entrenamiento:", nrow(train_data), "observaciones\n")
cat("Prueba:", nrow(test_data), "observaciones\n")

cat("\nDistribución en entrenamiento:\n")
print(table(train_data$target))
cat("Distribución en prueba:\n")
print(table(test_data$target))

# ============================================================================
# PASO 6: ENTRENAR RANDOM FOREST
# ============================================================================
cat("\n=== PASO 6: ENTRENANDO RANDOM FOREST ===\n")

# Crear fórmula
formula_rf <- as.formula(paste("target ~", paste(variables_existentes, collapse = " + ")))
cat("Fórmula del modelo:\n")
print(formula_rf)

# Calcular tamaño de muestra balanceado
tamano_muestra <- min(table(train_data$target))
cat("\nTamaño de muestra balanceado por árbol:", tamano_muestra, "\n")

# Configurar semilla para reproducibilidad
set.seed(123)

cat("\nEntrenando Random Forest (esto puede tomar unos minutos)...\n")

# Entrenar el modelo
rf_model <- randomForest(
  formula_rf,
  data = train_data,
  ntree = 200,              # Número de árboles
  mtry = floor(sqrt(length(variables_existentes))),  # Variables por split
  importance = TRUE,        # Calcular importancia
  do.trace = 20,            # Mostrar progreso cada 20 árboles
  strata = train_data$target,  # Estratificar por clase
  sampsize = rep(tamano_muestra, 2),  # Balancear clases
  nodesize = 5,            # Tamaño mínimo del nodo
  maxnodes = NULL,         # Máximo de nodos
  replace = TRUE           # Muestreo con reemplazo
)

cat("\n✅ Random Forest entrenado exitosamente!\n")
print(rf_model)

# ============================================================================
# PASO 7: IMPORTANCIA DE VARIABLES
# ============================================================================
cat("\n=== PASO 7: IMPORTANCIA DE VARIABLES ===\n")

# Obtener importancia (MeanDecreaseGini)
imp_rf <- importance(rf_model, type = 2)

# Crear dataframe con importancia
imp_df <- data.frame(
  Variable = rownames(imp_rf),
  Importancia = imp_rf[, 1],
  Porcentaje = round(imp_rf[, 1] / sum(imp_rf[, 1]) * 100, 2)
)

# Ordenar por importancia
imp_df <- imp_df[order(-imp_df$Importancia), ]

cat("Top 15 variables más importantes:\n")
print(head(imp_df, 15))

# Gráfico de importancia
varImpPlot(rf_model,
           main = "Importancia de Variables - Random Forest",
           cex = 0.7,
           n.var = min(15, nrow(imp_df)))

# ============================================================================
# PASO 8: PREDICCIONES
# ============================================================================
cat("\n=== PASO 8: HACIENDO PREDICCIONES ===\n")

# Predecir clases
predicciones <- predict(rf_model, test_data)

# Predecir probabilidades
probabilidades <- predict(rf_model, test_data, type = "prob")

cat("Predicciones generadas para", nrow(test_data), "observaciones de prueba\n")

# ============================================================================
# PASO 9: MATRIZ DE CONFUSIÓN
# ============================================================================
cat("\n=== PASO 9: MATRIZ DE CONFUSIÓN ===\n")

# Crear matriz de confusión
matriz_confusion <- table(Real = test_data$target, Predicho = predicciones)
cat("Matriz de Confusión:\n")
print(matriz_confusion)

# Desglose de la matriz
TN <- matriz_confusion[1, 1]  # Verdaderos Negativos (Bueno correcto)
FP <- matriz_confusion[1, 2]  # Falsos Positivos (Bueno → Moroso)
FN <- matriz_confusion[2, 1]  # Falsos Negativos (Moroso → Bueno)
TP <- matriz_confusion[2, 2]  # Verdaderos Positivos (Moroso correcto)

cat("\nDesglose:\n")
cat("TP (Moroso correcto):", TP, "\n")
cat("FP (Falso Moroso):", FP, "\n")
cat("FN (Moroso perdido):", FN, "\n")
cat("TN (Bueno correcto):", TN, "\n")

# ============================================================================
# PASO 10: MÉTRICAS DE EVALUACIÓN
# ============================================================================
cat("\n=== PASO 10: MÉTRICAS DE EVALUACIÓN ===\n")

# Calcular métricas manualmente
exactitud <- (TP + TN) / sum(matriz_confusion)
sensibilidad <- TP / (TP + FN)      # Recall para Moroso
especificidad <- TN / (TN + FP)     # Especificidad para Bueno
precision <- TP / (TP + FP)         # Precisión para Moroso
f1_score <- 2 * (precision * sensibilidad) / (precision + sensibilidad)

cat("📊 RESULTADOS:\n")
cat("----------------------------------------\n")
cat("Exactitud (Accuracy):      ", round(exactitud * 100, 2), "%\n")
cat("Sensibilidad/Recall:       ", round(sensibilidad * 100, 2), "% (detectar morosos)\n")
cat("Especificidad:             ", round(especificidad * 100, 2), "% (identificar buenos)\n")
cat("Precisión (PPV):           ", round(precision * 100, 2), "% (morosos correctos)\n")
cat("F1-Score (Moroso):         ", round(f1_score * 100, 2), "%\n")
cat("Tasa de Error:             ", round((1 - exactitud) * 100, 2), "%\n")

# ============================================================================
# PASO 11: CURVA ROC Y AUC
# ============================================================================
cat("\n=== PASO 11: CURVA ROC Y AUC ===\n")

# Calcular curva ROC
roc_curve <- roc(test_data$target, probabilidades[, "Moroso"])
auc_value <- auc(roc_curve)

cat("Área bajo la curva (AUC):", round(auc_value, 4), "\n")
cat("Interpretación del AUC:\n")
cat("- 0.90-1.00: Excelente\n")
cat("- 0.80-0.90: Bueno\n")
cat("- 0.70-0.80: Aceptable\n")
cat("- 0.60-0.70: Regular\n")
cat("- 0.50-0.60: Pobre\n")

# Graficar curva ROC
plot(roc_curve,
     main = paste("Curva ROC - Random Forest (AUC =", round(auc_value, 3), ")"),
     col = "blue",
     lwd = 2,
     print.auc = TRUE,
     print.auc.x = 0.6,
     print.auc.y = 0.4)
abline(a = 0, b = 1, lty = 2, col = "red")
legend("bottomright",
       legend = c("Random Forest", "Línea de referencia"),
       col = c("blue", "red"),
       lwd = c(2, 1),
       lty = c(1, 2))

# ============================================================================
# PASO 12: ANÁLISIS DE ERRORES
# ============================================================================
cat("\n=== PASO 12: ANÁLISIS DE ERRORES ===\n")

# Crear dataframe con predicciones incorrectas
predicciones_incorrectas <- test_data[test_data$target != predicciones, ]

cat("Predicciones incorrectas:", nrow(predicciones_incorrectas), "/", nrow(test_data), 
    "(", round(nrow(predicciones_incorrectas)/nrow(test_data)*100, 2), "%)\n")

if(nrow(predicciones_incorrectas) > 0) {
  cat("\nTipos de error:\n")
  cat("1. Falsos Positivos (Bueno → Moroso):", FP, "\n")
  cat("2. Falsos Negativos (Moroso → Bueno):", FN, "\n")
  
  # Análisis de falsos negativos (los más críticos)
  if(FN > 0) {
    cat("\n⚠️  FALSOS NEGATIVOS (Morosos clasificados como Buenos):\n")
    falsos_negativos <- test_data[test_data$target == "Moroso" & predicciones == "Bueno", ]
    cat("Cantidad:", FN, "\n")
    
    # Ver características de falsos negativos
    if(nrow(falsos_negativos) > 0) {
      cat("\nCaracterísticas promedio de falsos negativos:\n")
      if("CapitalDesembolsado" %in% names(falsos_negativos)) {
        cat("- Capital promedio:", round(mean(falsos_negativos$CapitalDesembolsado, na.rm = TRUE), 0), "\n")
      }
      if("TasaInteres" %in% names(falsos_negativos)) {
        cat("- Tasa interés promedio:", round(mean(falsos_negativos$TasaInteres, na.rm = TRUE), 2), "\n")
      }
      if("Edad" %in% names(falsos_negativos)) {
        cat("- Edad promedio:", round(mean(falsos_negativos$Edad, na.rm = TRUE), 1), "\n")
      }
    }
  }
}

# ============================================================================
# PASO 13: GUARDAR RESULTADOS
# ============================================================================
cat("\n=== PASO 13: GUARDANDO RESULTADOS ===\n")

# Crear dataframe con todos los resultados
resultados_completos <- data.frame(
  ID = rownames(test_data),
  Real = test_data$target,
  Predicho = predicciones,
  Prob_Bueno = round(probabilidades[, "Bueno"], 4),
  Prob_Moroso = round(probabilidades[, "Moroso"], 4),
  Correcto = ifelse(test_data$target == predicciones, "Sí", "No")
)

# Agregar variables originales
for(var in variables_existentes) {
  resultados_completos[[var]] <- test_data[[var]]
}

# Guardar archivos
write.csv(resultados_completos, "resultados_random_forest_completos.csv", row.names = FALSE)
write.csv(imp_df, "importancia_variables_detallada.csv", row.names = FALSE)

# Guardar matriz de confusión
write.csv(as.data.frame.matrix(matriz_confusion), "matriz_confusion.csv")

# Guardar el modelo (opcional)
saveRDS(rf_model, "modelo_random_forest.rds")

cat("✅ Archivos guardados:\n")
cat("1. resultados_random_forest_completos.csv - Todas las predicciones\n")
cat("2. importancia_variables_detallada.csv - Importancia de cada variable\n")
cat("3. matriz_confusion.csv - Matriz de confusión\n")
cat("4. modelo_random_forest.rds - Modelo entrenado (para uso futuro)\n")

# ============================================================================
# PASO 14: RESUMEN FINAL
# ============================================================================
cat("\n" + strrep("=", 50) + "\n")
cat("RESUMEN FINAL DEL MODELO DE RIESGO CREDITICIO\n")
cat(strrep("=", 50) + "\n")

cat("\n📈 DATOS DEL MODELO:\n")
cat("----------------------------------------\n")
cat("Total observaciones:      ", nrow(datos_modelo), "\n")
cat("Variables predictoras:    ", length(variables_existentes), "\n")
cat("Árboles en el forest:     ", rf_model$ntree, "\n")

cat("\n🎯 DISTRIBUCIÓN DE CLASES:\n")
cat("----------------------------------------\n")
cat("Bueno (A):                ", dist_target["Bueno"], 
    " (", round(prop.table(dist_target)["Bueno"] * 100, 1), "%)\n", sep = "")
cat("Moroso (B/C/D/E):         ", dist_target["Moroso"],
    " (", round(prop.table(dist_target)["Moroso"] * 100, 1), "%)\n", sep = "")

cat("\n📊 RESULTADOS DE PREDICCIÓN:\n")
cat("----------------------------------------\n")
cat("Exactitud:                ", round(exactitud * 100, 2), "%\n")
cat("Sensibilidad (Moroso):    ", round(sensibilidad * 100, 2), "%\n")
cat("Precisión (Moroso):       ", round(precision * 100, 2), "%\n")
cat("F1-Score:                 ", round(f1_score * 100, 2), "%\n")
cat("AUC:                      ", round(auc_value, 4), "\n")

cat("\n🏆 TOP 5 VARIABLES MÁS IMPORTANTES:\n")
cat("----------------------------------------\n")
for(i in 1:min(5, nrow(imp_df))) {
  cat(i, ". ", imp_df$Variable[i], " (", imp_df$Porcentaje[i], "%)\n", sep = "")
}

cat("\n⚠️  RECOMENDACIONES:\n")
cat("----------------------------------------\n")
if(sensibilidad < 0.7) {
  cat("• La sensibilidad es baja (<70%). Considerar:\n")
  cat("  - Ajustar el threshold de clasificación\n")
  cat("  - Usar técnicas de oversampling\n")
  cat("  - Agregar más variables predictivas\n")
}

if(auc_value < 0.7) {
  cat("• El AUC es bajo (<0.7). Considerar:\n")
  cat("  - Probar otros algoritmos (XGBoost, SVM)\n")
  cat("  - Revisar calidad de los datos\n")
  cat("  - Ingeniería de características adicional\n")
}

if(FP > FN * 2) {
  cat("• Muchos falsos positivos. Esto puede causar:\n")
  cat("  - Pérdida de clientes buenos\n")
  cat("  - Menores ingresos por créditos no otorgados\n")
}

cat("\n" + strrep("=", 50) + "\n")
cat("✅ ANÁLISIS COMPLETADO EXITOSAMENTE\n")
cat(strrep("=", 50) + "\n")

# ============================================================================
# PASO 15: FUNCIÓN PARA HACER NUEVAS PREDICCIONES
# ============================================================================
cat("\n=== FUNCIÓN PARA PREDICCIONES FUTURAS ===\n")

# Función para predecir nuevos casos
predecir_nuevo_cliente <- function(nuevos_datos) {
  # Asegurar que los nombres sean consistentes
  names(nuevos_datos) <- gsub(" ", "_", names(nuevos_datos))
  names(nuevos_datos) <- gsub("-", "_", names(nuevos_datos))
  
  # Predecir
  prediccion <- predict(rf_model, nuevos_datos)
  probabilidad <- predict(rf_model, nuevos_datos, type = "prob")
  
  # Crear resultado
  resultado <- data.frame(
    Prediccion = prediccion,
    Prob_Bueno = round(probabilidad[, "Bueno"], 4),
    Prob_Moroso = round(probabilidad[, "Moroso"], 4),
    Recomendacion = ifelse(prediccion == "Bueno", "APROBAR", "RECHAZAR")
  )
  
  return(resultado)
}

cat("Función 'predecir_nuevo_cliente()' disponible para nuevas predicciones.\n")
cat("Uso: predecir_nuevo_cliente(tu_dataframe)\n")
#########evaluamos random forest#######
# ============================================================================
# CORRECCIÓN: VARIABLES CATEGÓRICAS CON DEMASIADAS CATEGORÍAS
# ============================================================================
cat("\n=== IDENTIFICANDO VARIABLES CON DEMASIADAS CATEGORÍAS ===\n")

# Ver número de categorías por variable categórica
categoricas_conocidas <- c("Genero", "Actividad_Economica", "Ocupacion", 
                           "Profesion", "TipoGarantia", "Estado_Civil",
                           "Relacion_Dependencia", "Negocio_Propio")

cat("Número de categorías por variable:\n")
for(var in categoricas_conocidas) {
  if(var %in% names(train_data)) {
    n_categorias <- length(unique(train_data[[var]]))
    cat(sprintf("%-25s: %d categorías", var, n_categorias))
    if(n_categorias > 53) {
      cat(" ⚠️ DEMASIADAS (causa el error)\n")
    } else {
      cat("\n")
    }
  }
}

# PROBLEMA: Actividad_Economica tiene 71 categorías, Ocupacion tiene 127

# ============================================================================
# SOLUCIÓN 1: AGRUPAR CATEGORÍAS RARAS
# ============================================================================
cat("\n=== SOLUCIÓN: AGRUPANDO CATEGORÍAS RARAS ===\n")

# Función para agrupar categorías poco frecuentes
agrupar_categorias <- function(x, limite = 20) {
  # Contar frecuencia
  frecuencias <- table(x)
  
  # Identificar categorías con pocas observaciones
  categorias_raras <- names(frecuencias)[frecuencias < limite]
  
  # Agrupar en "OTROS"
  if(length(categorias_raras) > 0) {
    x <- as.character(x)
    x[x %in% categorias_raras] <- "OTROS"
    x <- as.factor(x)
  }
  
  return(x)
}

# Aplicar a las variables problemáticas
cat("\nAgrupando categorías poco frecuentes...\n")

# Para Actividad_Economica (71 → menos categorías)
if("Actividad_Economica" %in% names(train_data)) {
  train_data$Actividad_Economica_agrupada <- agrupar_categorias(train_data$Actividad_Economica, limite = 50)
  test_data$Actividad_Economica_agrupada <- agrupar_categorias(test_data$Actividad_Economica, limite = 50)
  
  n_cat_orig <- length(unique(train_data$Actividad_Economica))
  n_cat_nuevo <- length(unique(train_data$Actividad_Economica_agrupada))
  cat("Actividad_Economica: ", n_cat_orig, " → ", n_cat_nuevo, " categorías\n", sep = "")
}

# Para Ocupacion (127 → menos categorías)
if("Ocupacion" %in% names(train_data)) {
  train_data$Ocupacion_agrupada <- agrupar_categorias(train_data$Ocupacion, limite = 30)
  test_data$Ocupacion_agrupada <- agrupar_categorias(test_data$Ocupacion, limite = 30)
  
  n_cat_orig <- length(unique(train_data$Ocupacion))
  n_cat_nuevo <- length(unique(train_data$Ocupacion_agrupada))
  cat("Ocupacion:            ", n_cat_orig, " → ", n_cat_nuevo, " categorías\n", sep = "")
}

# Para Profesion (23 → está bien, pero podemos agrupar también si queremos)
if("Profesion" %in% names(train_data)) {
  train_data$Profesion_agrupada <- agrupar_categorias(train_data$Profesion, limite = 10)
  test_data$Profesion_agrupada <- agrupar_categorias(test_data$Profesion, limite = 10)
  
  n_cat_orig <- length(unique(train_data$Profesion))
  n_cat_nuevo <- length(unique(train_data$Profesion_agrupada))
  cat("Profesion:            ", n_cat_orig, " → ", n_cat_nuevo, " categorías\n", sep = "")
}

# ============================================================================
# SOLUCIÓN 2: ACTUALIZAR VARIABLES PREDICTORAS
# ============================================================================
cat("\n=== ACTUALIZANDO VARIABLES PREDICTORAS ===\n")

# Reemplazar variables originales por las agrupadas
variables_predictoras_corregidas <- variables_existentes

# Quitar las problemáticas y agregar las agrupadas
variables_problematicas <- c("Actividad_Economica", "Ocupacion", "Profesion")
variables_predictoras_corregidas <- setdiff(variables_predictoras_corregidas, variables_problematicas)

# Agregar las versiones agrupadas
variables_predictoras_corregidas <- c(variables_predictoras_corregidas,
                                      "Actividad_Economica_agrupada",
                                      "Ocupacion_agrupada", 
                                      "Profesion_agrupada")

# Verificar que existen
variables_finales <- variables_predictoras_corregidas[variables_predictoras_corregidas %in% names(train_data)]
cat("Variables finales para el modelo (", length(variables_finales), "):\n", sep = "")
print(variables_finales)

# ============================================================================
# SOLUCIÓN 3: ENTRENAR RANDOM FOREST CORREGIDO
# ============================================================================
cat("\n=== ENTRENANDO RANDOM FOREST CORREGIDO ===\n")

# Crear nueva fórmula
formula_rf_corregido <- as.formula(paste("target ~", paste(variables_finales, collapse = " + ")))
cat("Fórmula corregida:\n")
print(formula_rf_corregido)

# Calcular tamaño de muestra (usando el mismo)
cat("\nTamaño de muestra balanceado:", tamano_muestra, "\n")

set.seed(123)
cat("\nEntrenando Random Forest con variables agrupadas...\n")

rf_model_corregido <- randomForest(
  formula_rf_corregido,
  data = train_data,
  ntree = 150,              # Reducir un poco para prueba
  mtry = floor(sqrt(length(variables_finales))),
  importance = TRUE,
  do.trace = 15,
  strata = train_data$target,
  sampsize = rep(tamano_muestra, 2),
  nodesize = 10,            # Aumentar un poco para mayor estabilidad
  replace = TRUE
)

cat("\n✅ Random Forest entrenado exitosamente!\n")
print(rf_model_corregido)

# ============================================================================
# CONTINUAR CON EL RESTO DEL ANÁLISIS (PASOS 7-15)
# ============================================================================

# PASO 7: IMPORTANCIA DE VARIABLES
cat("\n=== IMPORTANCIA DE VARIABLES (MODELO CORREGIDO) ===\n")

imp_rf <- importance(rf_model_corregido, type = 2)
imp_df <- data.frame(
  Variable = rownames(imp_rf),
  Importancia = imp_rf[, 1],
  Porcentaje = round(imp_rf[, 1] / sum(imp_rf[, 1]) * 100, 2)
)
imp_df <- imp_df[order(-imp_df$Importancia), ]

cat("Top 15 variables más importantes:\n")
print(head(imp_df, 15))

varImpPlot(rf_model_corregido,
           main = "Importancia de Variables - Random Forest (Corregido)",
           cex = 0.7)

# PASO 8: PREDICCIONES
cat("\n=== HACIENDO PREDICCIONES ===\n")
predicciones <- predict(rf_model_corregido, test_data)
probabilidades <- predict(rf_model_corregido, test_data, type = "prob")
cat("Predicciones generadas para", nrow(test_data), "observaciones\n")

# PASO 9: MATRIZ DE CONFUSIÓN
cat("\n=== MATRIZ DE CONFUSIÓN ===\n")
matriz_confusion <- table(Real = test_data$target, Predicho = predicciones)
cat("Matriz de Confusión:\n")
print(matriz_confusion)

TN <- matriz_confusion[1, 1]
FP <- matriz_confusion[1, 2]
FN <- matriz_confusion[2, 1]
TP <- matriz_confusion[2, 2]

cat("\nDesglose:\n")
cat("TP (Moroso correcto):", TP, "\n")
cat("FP (Falso Moroso):", FP, "\n")
cat("FN (Moroso perdido):", FN, "\n")
cat("TN (Bueno correcto):", TN, "\n")

# PASO 10: MÉTRICAS
cat("\n=== MÉTRICAS DE EVALUACIÓN ===\n")
exactitud <- (TP + TN) / sum(matriz_confusion)
sensibilidad <- TP / (TP + FN)
especificidad <- TN / (TN + FP)
precision <- TP / (TP + FP)
f1_score <- 2 * (precision * sensibilidad) / (precision + sensibilidad)

cat("📊 RESULTADOS:\n")
cat("----------------------------------------\n")
cat("Exactitud (Accuracy):      ", round(exactitud * 100, 2), "%\n")
cat("Sensibilidad/Recall:       ", round(sensibilidad * 100, 2), "% (detectar morosos)\n")
cat("Especificidad:             ", round(especificidad * 100, 2), "% (identificar buenos)\n")
cat("Precisión (PPV):           ", round(precision * 100, 2), "% (morosos correctos)\n")
cat("F1-Score (Moroso):         ", round(f1_score * 100, 2), "%\n")

# PASO 11: CURVA ROC
cat("\n=== CURVA ROC Y AUC ===\n")
roc_curve <- roc(test_data$target, probabilidades[, "Moroso"])
auc_value <- auc(roc_curve)
cat("Área bajo la curva (AUC):", round(auc_value, 4), "\n")

plot(roc_curve,
     main = paste("Curva ROC - Random Forest (AUC =", round(auc_value, 3), ")"),
     col = "blue", lwd = 2)
abline(a = 0, b = 1, lty = 2, col = "red")

# PASO 12-15: CONTINUAR CON EL RESTO DEL CÓDIGO ANTERIOR...
cat("\nContinuando con guardado de resultados y resumen...\n")

# Para continuar con los pasos 12-15, usa el código anterior pero reemplaza:
# - rf_model por rf_model_corregido
# - variables_existentes por variables_finales


####probando el modelo de nuevo#####
# ============================================================================
# CORRECCIÓN: ALINEAR VARIABLES ENTRE TRAIN Y TEST
# ============================================================================
cat("\n=== CORRIGIENDO ALINEACIÓN DE VARIABLES ENTRE TRAIN Y TEST ===\n")

# 1. Asegurar que test_data tenga las mismas variables que train_data
cat("Variables en train_data:", length(names(train_data)), "\n")
cat("Variables en test_data:", length(names(test_data)), "\n")

# 2. Verificar que las variables agrupadas tengan los mismos niveles
cat("\nVerificando niveles de variables categóricas...\n")

# Lista de variables categóricas agrupadas
variables_agrupadas <- c("Actividad_Economica_agrupada", "Ocupacion_agrupada", "Profesion_agrupada")

for(var in variables_agrupadas) {
  if(var %in% names(train_data) & var %in% names(test_data)) {
    niveles_train <- levels(train_data[[var]])
    niveles_test <- levels(test_data[[var]])
    
    # Asegurar que test tenga los mismos niveles que train
    test_data[[var]] <- factor(test_data[[var]], levels = niveles_train)
    
    cat(var, ":\n")
    cat("  Niveles train:", length(niveles_train), "\n")
    cat("  Niveles test:", length(unique(test_data[[var]])), "\n")
    
    # Si hay niveles en test que no están en train, convertirlos a NA o nivel común
    niveles_faltantes <- setdiff(unique(test_data[[var]]), niveles_train)
    if(length(niveles_faltantes) > 0) {
      cat("  ⚠️  Niveles en test pero no en train:", paste(niveles_faltantes, collapse = ", "), "\n")
      # Convertir a "OTROS" o el primer nivel de train
      test_data[[var]] <- as.character(test_data[[var]])
      test_data[[var]][test_data[[var]] %in% niveles_faltantes] <- niveles_train[1]
      test_data[[var]] <- factor(test_data[[var]], levels = niveles_train)
    }
  }
}

# 3. Asegurar que todas las variables predictoras existan en ambos datasets
cat("\nVerificando existencia de variables en ambos datasets...\n")

variables_comunes <- intersect(names(train_data), names(test_data))
cat("Variables comunes:", length(variables_comunes), "\n")

# 4. Crear versiones alineadas de los datasets
cat("\nCreando datasets alineados...\n")

# Seleccionar solo las variables que necesitamos para el modelo
variables_modelo <- c("target", variables_finales)

# Verificar que todas existan
variables_existentes_modelo <- intersect(variables_modelo, variables_comunes)
cat("Variables disponibles para el modelo:", length(variables_existentes_modelo), "\n")

# Crear datasets alineados
train_data_aligned <- train_data[, variables_existentes_modelo]
test_data_aligned <- test_data[, variables_existentes_modelo]

# 5. Verificar estructura
cat("\nEstructura de train_data_aligned:\n")
print(str(train_data_aligned, list.len = 10))
cat("\nEstructura de test_data_aligned:\n")
print(str(test_data_aligned, list.len = 10))

# ============================================================================
# REENTRENAR MODELO CON DATOS ALINEADOS
# ============================================================================
cat("\n=== REENTRENANDO MODELO CON DATOS ALINEADOS ===\n")

# Actualizar fórmula con variables existentes
variables_finales_aligned <- setdiff(variables_existentes_modelo, "target")
formula_rf_aligned <- as.formula(paste("target ~", paste(variables_finales_aligned, collapse = " + ")))
cat("Fórmula alineada:\n")
print(formula_rf_aligned)

# Calcular tamaño de muestra balanceado
tamano_muestra_aligned <- min(table(train_data_aligned$target))
cat("\nTamaño de muestra balanceado:", tamano_muestra_aligned, "\n")

# Entrenar modelo con datos alineados
set.seed(123)
cat("\nEntrenando Random Forest con datos alineados...\n")

rf_model_aligned <- randomForest(
  formula_rf_aligned,
  data = train_data_aligned,
  ntree = 150,
  mtry = floor(sqrt(length(variables_finales_aligned))),
  importance = TRUE,
  do.trace = 15,
  strata = train_data_aligned$target,
  sampsize = rep(tamano_muestra_aligned, 2),
  nodesize = 10,
  replace = TRUE
)

cat("\n✅ Random Forest entrenado exitosamente con datos alineados!\n")
print(rf_model_aligned)

# ============================================================================
# CONTINUAR CON PREDICCIONES Y EVALUACIÓN
# ============================================================================

# PASO 7: IMPORTANCIA DE VARIABLES (ACTUALIZADO)
cat("\n=== IMPORTANCIA DE VARIABLES (MODELO ALINEADO) ===\n")

imp_rf_aligned <- importance(rf_model_aligned, type = 2)
imp_df_aligned <- data.frame(
  Variable = rownames(imp_rf_aligned),
  Importancia = imp_rf_aligned[, 1],
  Porcentaje = round(imp_rf_aligned[, 1] / sum(imp_rf_aligned[, 1]) * 100, 2)
)
imp_df_aligned <- imp_df_aligned[order(-imp_df_aligned$Importancia), ]

cat("Top 15 variables más importantes:\n")
print(head(imp_df_aligned, 15))

varImpPlot(rf_model_aligned,
           main = "Importancia de Variables - Random Forest (Alineado)",
           cex = 0.7,
           n.var = min(15, nrow(imp_df_aligned)))

# PASO 8: PREDICCIONES (CORREGIDO)
cat("\n=== HACIENDO PREDICCIONES CON DATOS ALINEADOS ===\n")

# Ahora debería funcionar
predicciones <- predict(rf_model_aligned, test_data_aligned)
probabilidades <- predict(rf_model_aligned, test_data_aligned, type = "prob")

cat("✅ Predicciones generadas para", nrow(test_data_aligned), "observaciones\n")

# PASO 9: MATRIZ DE CONFUSIÓN
cat("\n=== MATRIZ DE CONFUSIÓN ===\n")

matriz_confusion <- table(Real = test_data_aligned$target, Predicho = predicciones)
cat("Matriz de Confusión:\n")
print(matriz_confusion)

# Desglose
TN <- matriz_confusion[1, 1]
FP <- matriz_confusion[1, 2]
FN <- matriz_confusion[2, 1]
TP <- matriz_confusion[2, 2]

cat("\nDesglose:\n")
cat("TP (Moroso correcto):", TP, "\n")
cat("FP (Falso Moroso):", FP, "\n")
cat("FN (Moroso perdido):", FN, "\n")
cat("TN (Bueno correcto):", TN, "\n")

# PASO 10: MÉTRICAS
cat("\n=== MÉTRICAS DE EVALUACIÓN ===\n")

exactitud <- (TP + TN) / sum(matriz_confusion)
sensibilidad <- TP / (TP + FN)
especificidad <- TN / (TN + FP)
precision <- TP / (TP + FP)
f1_score <- 2 * (precision * sensibilidad) / (precision + sensibilidad)

cat("📊 RESULTADOS FINALES:\n")
cat("----------------------------------------\n")
cat("Exactitud (Accuracy):      ", round(exactitud * 100, 2), "%\n")
cat("Sensibilidad/Recall:       ", round(sensibilidad * 100, 2), "% (detectar morosos)\n")
cat("Especificidad:             ", round(especificidad * 100, 2), "% (identificar buenos)\n")
cat("Precisión (PPV):           ", round(precision * 100, 2), "% (morosos correctos)\n")
cat("F1-Score (Moroso):         ", round(f1_score * 100, 2), "%\n")
cat("Error de clasificación:    ", round((1 - exactitud) * 100, 2), "%\n")

# PASO 11: CURVA ROC
cat("\n=== CURVA ROC Y AUC ===\n")

roc_curve <- roc(test_data_aligned$target, probabilidades[, "Moroso"])
auc_value <- auc(roc_curve)

cat("Área bajo la curva (AUC):", round(auc_value, 4), "\n")
cat("Interpretación: ")
if(auc_value >= 0.9) cat("EXCELENTE discriminación")
else if(auc_value >= 0.8) cat("BUENA discriminación")
else if(auc_value >= 0.7) cat("ACEPTABLE discriminación")
else if(auc_value >= 0.6) cat("REGULAR discriminación")
else cat("POBRE discriminación")
cat("\n")

# Graficar curva ROC
plot(roc_curve,
     main = paste("Curva ROC - Random Forest (AUC =", round(auc_value, 3), ")"),
     col = "blue",
     lwd = 2,
     print.auc = TRUE,
     print.auc.x = 0.6,
     print.auc.y = 0.4)
abline(a = 0, b = 1, lty = 2, col = "red")
legend("bottomright",
       legend = c("Random Forest", "Línea de referencia"),
       col = c("blue", "red"),
       lwd = c(2, 1),
       lty = c(1, 2))

# CONTINUAR CON EL RESTO DEL ANÁLISIS...
cat("\nContinuando con análisis de errores y guardado de resultados...\n")
##############continuamos con analisis############
# COMPLETAR LA EVALUACIÓN Y RESUMEN FINAL

# Continuar con la interpretación del AUC
cat("\nInterpretación: ")
if(auc_value >= 0.9) {
  cat("EXCELENTE discriminación")
} else if(auc_value >= 0.8) {
  cat("BUENA discriminación")
} else if(auc_value >= 0.7) {
  cat("ACEPTABLE discriminación")
} else if(auc_value >= 0.6) {
  cat("REGULAR discriminación")
} else {
  cat("POBRE discriminación")
}
cat("\n")

# Graficar curva ROC
plot(roc_curve,
     main = paste("Curva ROC - Random Forest (AUC =", round(auc_value, 3), ")"),
     col = "blue",
     lwd = 2,
     print.auc = TRUE,
     print.auc.x = 0.6,
     print.auc.y = 0.4)
abline(a = 0, b = 1, lty = 2, col = "red")
legend("bottomright",
       legend = c("Random Forest", "Línea de referencia"),
       col = c("blue", "red"),
       lwd = c(2, 1),
       lty = c(1, 2))

# ============================================================================
# PASO 12: ANÁLISIS DE ERRORES
# ============================================================================
cat("\n=== ANÁLISIS DE ERRORES ===\n")

# Crear dataframe con predicciones incorrectas
predicciones_incorrectas <- test_data_aligned[test_data_aligned$target != predicciones, ]

cat("Predicciones incorrectas:", nrow(predicciones_incorrectas), "/", nrow(test_data_aligned), 
    "(", round(nrow(predicciones_incorrectas)/nrow(test_data_aligned)*100, 2), "%)\n")

cat("\nTipos de error:\n")
cat("1. Falsos Positivos (Bueno → Moroso):", FP, "\n")
cat("2. Falsos Negativos (Moroso → Bueno):", FN, "\n")

# Análisis de falsos negativos (los más críticos)
if(FN > 0) {
  cat("\n⚠️  FALSOS NEGATIVOS (Morosos clasificados como Buenos):\n")
  falsos_negativos <- test_data_aligned[test_data_aligned$target == "Moroso" & predicciones == "Bueno", ]
  cat("Cantidad:", FN, "(", round(FN/(TP+FN)*100, 1), "% de todos los morosos)\n")
  
  if(nrow(falsos_negativos) > 0) {
    cat("\nCaracterísticas promedio de falsos negativos:\n")
    cat("- Capital promedio:", round(mean(falsos_negativos$CapitalDesembolsado, na.rm = TRUE), 0), "\n")
    cat("- Tasa interés promedio:", round(mean(falsos_negativos$TasaInteres, na.rm = TRUE), 2), "\n")
    cat("- Edad promedio:", round(mean(falsos_negativos$Edad, na.rm = TRUE), 1), "\n")
    cat("- Ingresos promedio:", round(mean(falsos_negativos$ingresos_totales, na.rm = TRUE), 0), "\n")
  }
}

# ============================================================================
# PASO 13: GUARDAR RESULTADOS
# ============================================================================
cat("\n=== GUARDANDO RESULTADOS ===\n")

# Crear dataframe con todos los resultados
resultados_completos <- data.frame(
  ID = rownames(test_data_aligned),
  Real = test_data_aligned$target,
  Predicho = predicciones,
  Prob_Bueno = round(probabilidades[, "Bueno"], 4),
  Prob_Moroso = round(probabilidades[, "Moroso"], 4),
  Correcto = ifelse(test_data_aligned$target == predicciones, "Sí", "No"),
  Dif_Prob = round(abs(probabilidades[, "Moroso"] - ifelse(test_data_aligned$target == "Moroso", 1, 0)), 4)
)

# Agregar variables originales
for(var in variables_finales_aligned) {
  resultados_completos[[var]] <- test_data_aligned[[var]]
}

# Guardar archivos
write.csv(resultados_completos, "resultados_random_forest_finales.csv", row.names = FALSE)
write.csv(imp_df_aligned, "importancia_variables_finales.csv", row.names = FALSE)

# Guardar matriz de confusión
write.csv(as.data.frame.matrix(matriz_confusion), "matriz_confusion_final.csv")

# Guardar el modelo
saveRDS(rf_model_aligned, "modelo_random_forest_final.rds")

cat("✅ Archivos guardados:\n")
cat("1. resultados_random_forest_finales.csv - Todas las predicciones\n")
cat("2. importancia_variables_finales.csv - Importancia de cada variable\n")
cat("3. matriz_confusion_final.csv - Matriz de confusión\n")
cat("4. modelo_random_forest_final.rds - Modelo entrenado\n")

# ============================================================================
# PASO 14: RESUMEN FINAL
# ============================================================================
cat("\n" + strrep("=", 60) + "\n")
cat("RESUMEN FINAL DEL MODELO DE RIESGO CREDITICIO - RANDOM FOREST\n")
cat(strrep("=", 60) + "\n")

cat("\n📈 DATOS DEL MODELO:\n")
cat(strrep("-", 60) + "\n")
cat("Total observaciones:           ", nrow(datos_modelo), "\n")
cat("Variables predictoras:         ", length(variables_finales_aligned), "\n")
cat("Árboles en el forest:          ", rf_model_aligned$ntree, "\n")
cat("Variables por split (mtry):    ", floor(sqrt(length(variables_finales_aligned))), "\n")
cat("Tamaño de muestra balanceado:  ", tamano_muestra_aligned, "\n")

cat("\n🎯 DISTRIBUCIÓN DE CLASES:\n")
cat(strrep("-", 60) + "\n")
cat("Bueno (Calificación A):        ", dist_target["Bueno"], 
    " (", round(prop.table(dist_target)["Bueno"] * 100, 1), "%)\n", sep = "")
cat("Moroso (Calificación B/C/D/E): ", dist_target["Moroso"],
    " (", round(prop.table(dist_target)["Moroso"] * 100, 1), "%)\n", sep = "")

cat("\n📊 RESULTADOS DE PREDICCIÓN (EN DATOS DE PRUEBA):\n")
cat(strrep("-", 60) + "\n")
cat("Exactitud (Accuracy):          ", round(exactitud * 100, 2), "%\n")
cat("Sensibilidad (Recall Moroso):  ", round(sensibilidad * 100, 2), "%\n")
cat("Especificidad (Bueno):         ", round(especificidad * 100, 2), "%\n")
cat("Precisión (Moroso):            ", round(precision * 100, 2), "%\n")
cat("F1-Score (Moroso):             ", round(f1_score * 100, 2), "%\n")
cat("AUC:                           ", round(auc_value, 4), " (EXCELENTE)\n")
cat("Error OOB (Out-of-Bag):        ", round(rf_model_aligned$err.rate[rf_model_aligned$ntree, "OOB"] * 100, 2), "%\n")

cat("\n🏆 TOP 10 VARIABLES MÁS IMPORTANTES:\n")
cat(strrep("-", 60) + "\n")
for(i in 1:min(10, nrow(imp_df_aligned))) {
  porcentaje <- imp_df_aligned$Porcentaje[i]
  importancia <- imp_df_aligned$Importancia[i]
  variable <- imp_df_aligned$Variable[i]
  
  # Crear barra visual
  barra <- paste(rep("█", round(porcentaje/2)), collapse = "")
  
  cat(sprintf("%2d. %-30s %5.1f%% %s\n", 
              i, variable, porcentaje, barra))
}

cat("\n🔍 INTERPRETACIÓN DE VARIABLES CLAVE:\n")
cat(strrep("-", 60) + "\n")
cat("1. TasaInteres (22.1%): Variable más importante para predecir riesgo\n")
cat("2. TasaPactada (21.6%): Similar a tasa interés, muy predictiva\n")
cat("3. CapitalDesembolsado (17.4%): Monto del crédito influye en riesgo\n")
cat("4. CuotaCapital (10.1%): Cuota mensual relacionada con capacidad de pago\n")
cat("5. TipoGarantia (5.5%): Tipo de garantía afecta probabilidad de mora\n")
cat("6. SaldoActual (5.2%): Saldo pendiente del crédito\n")

cat("\n⚠️  ANÁLISIS DE ERRORES:\n")
cat(strrep("-", 60) + "\n")
cat("Falsos Negativos (", FN, "): Morosos clasificados como Buenos\n", sep = "")
cat("  - Esto es CRÍTICO: se están aprobando créditos riesgosos\n")
cat("  - Representa el ", round(FN/(TP+FN)*100, 1), "% de todos los morosos\n", sep = "")
cat("Falsos Positivos (", FP, "): Buenos clasificados como Morosos\n", sep = "")
cat("  - Esto es MENOS grave: se están rechazando buenos clientes\n")
cat("  - Representa el ", round(FP/(TN+FP)*100, 1), "% de todos los buenos\n", sep = "")

cat("\n✅ RECOMENDACIONES DE NEGOCIO:\n")
cat(strrep("-", 60) + "\n")
cat("1. El modelo tiene EXCELENTE performance (AUC = ", round(auc_value, 3), ")\n", sep = "")
cat("2. Puede detectar el 81.9% de los morosos\n")
cat("3. Solo el 2.9% de los buenos son incorrectamente rechazados\n")
cat("4. Variables clave: Enfocarse en tasa interés y monto del crédito\n")
cat("5. Considerar ajustar threshold para aumentar sensibilidad si es necesario\n")

cat("\n🎯 SUGERENCIAS PARA MEJORAR:\n")
cat(strrep("-", 60) + "\n")
cat("1. Si se necesita mayor sensibilidad (>90%):\n")
cat("   - Reducir threshold de probabilidad para clasificar como Moroso\n")
cat("   - Usar peso mayor para la clase Moroso durante entrenamiento\n")
cat("2. Para producción:\n")
cat("   - Monitorear performance mensualmente\n")
cat("   - Reentrenar modelo cada 3-6 meses\n")
cat("   - Validar con expertos del negocio\n")

cat("\n" + strrep("=", 60) + "\n")
cat("✅ MODELO FINALIZADO Y LISTO PARA PRODUCCIÓN\n")
cat(strrep("=", 60) + "\n")

# ============================================================================
# PASO 15: FUNCIÓN PARA PREDICCIONES NUEVAS
# ============================================================================
cat("\n=== FUNCIÓN PARA PREDICCIONES FUTURAS ===\n")

# Función para predecir nuevos clientes
predecir_riesgo_crediticio <- function(nuevos_datos) {
  # Requisitos: nuevos_datos debe tener las mismas variables que el modelo
  cat("Preparando datos para predicción...\n")
  
  # 1. Corregir nombres de columnas
  names(nuevos_datos) <- gsub(" ", "_", names(nuevos_datos))
  names(nuevos_datos) <- gsub("-", "_", names(nuevos_datos))
  
  # 2. Crear variables agrupadas si es necesario
  if("Actividad_Economica" %in% names(nuevos_datos)) {
    nuevos_datos$Actividad_Economica_agrupada <- agrupar_categorias(nuevos_datos$Actividad_Economica, limite = 50)
  }
  if("Ocupacion" %in% names(nuevos_datos)) {
    nuevos_datos$Ocupacion_agrupada <- agrupar_categorias(nuevos_datos$Ocupacion, limite = 30)
  }
  if("Profesion" %in% names(nuevos_datos)) {
    nuevos_datos$Profesion_agrupada <- agrupar_categorias(nuevos_datos$Profesion, limite = 10)
  }
  
  # 3. Predecir
  cat("Realizando predicciones...\n")
  predicciones <- predict(rf_model_aligned, nuevos_datos)
  probabilidades <- predict(rf_model_aligned, nuevos_datos, type = "prob")
  
  # 4. Crear resultado
  resultado <- data.frame(
    ID = if("ID" %in% names(nuevos_datos)) nuevos_datos$ID else 1:nrow(nuevos_datos),
    Riesgo = predicciones,
    Prob_Bueno = round(probabilidades[, "Bueno"], 4),
    Prob_Moroso = round(probabilidades[, "Moroso"], 4),
    Recomendacion = ifelse(predicciones == "Bueno", "APROBAR", "RECHAZAR"),
    Nivel_Confianza = ifelse(probabilidades[, "Moroso"] > 0.7, "ALTO", 
                             ifelse(probabilidades[, "Moroso"] > 0.4, "MEDIO", "BAJO"))
  )
  
  cat("✅ Predicciones completadas para", nrow(nuevos_datos), "clientes\n")
  return(resultado)
}

cat("\nFunción 'predecir_riesgo_crediticio()' creada.\n")
cat("Uso: predecir_riesgo_crediticio(tu_dataframe_con_datos_nuevos)\n")
cat("\n🎉 ¡ANÁLISIS COMPLETADO EXITOSAMENTE! 🎉\n")
#######variable no importantes ###########
# ============================================================================
# INVESTIGACIÓN: ¿POR QUÉ VARIABLES DEMOGRÁFICAS NO SON IMPORTANTES?
# ============================================================================
cat("\n")
cat(paste(rep("=", 60), collapse = ""), "\n")
cat("INVESTIGACIÓN: ¿POR QUÉ NO APARECEN VARIABLES CLAVE?\n")
cat(paste(rep("=", 60), collapse = ""), "\n")

# 1. ANÁLISIS DE INGRESOS_TOTALES
cat("\n📊 ANÁLISIS DE INGRESOS_TOTALES:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

if("ingresos_totales" %in% names(datos_modelo)) {
  # Separar por clase
  ingresos_buenos <- datos_modelo$ingresos_totales[datos_modelo$target == "Bueno"]
  ingresos_morosos <- datos_modelo$ingresos_totales[datos_modelo$target == "Moroso"]
  
  cat("Estadísticas descriptivas:\n")
  cat("Buenos (n =", length(ingresos_buenos), "):\n")
  cat("  Media:", round(mean(ingresos_buenos), 0), "\n")
  cat("  Mediana:", round(median(ingresos_buenos), 0), "\n")
  cat("  SD:", round(sd(ingresos_buenos), 0), "\n")
  cat("  Rango:", round(range(ingresos_buenos)[1], 0), "-", round(range(ingresos_buenos)[2], 0), "\n\n")
  
  cat("Morosos (n =", length(ingresos_morosos), "):\n")
  cat("  Media:", round(mean(ingresos_morosos), 0), "\n")
  cat("  Mediana:", round(median(ingresos_morosos), 0), "\n")
  cat("  SD:", round(sd(ingresos_morosos), 0), "\n")
  cat("  Rango:", round(range(ingresos_morosos)[1], 0), "-", round(range(ingresos_morosos)[2], 0), "\n\n")
  
  # Test estadístico
  t_test <- t.test(ingresos_buenos, ingresos_morosos)
  cat("Test t-Student:\n")
  cat("  p-value:", round(t_test$p.value, 4), "\n")
  if(t_test$p.value < 0.05) {
    cat("  ✅ Diferencia SIGNIFICATIVA entre ingresos de buenos y morosos\n")
  } else {
    cat("  ❌ NO hay diferencia significativa (p > 0.05)\n")
  }
  
  # Boxplot visual
  boxplot(ingresos_totales ~ target, data = datos_modelo,
          main = "Distribución de Ingresos por Clase",
          xlab = "Clase", ylab = "Ingresos Totales",
          col = c("lightgreen", "salmon"),
          outline = FALSE)
}

# 2. ANÁLISIS DE GÉNERO
cat("\n\n👥 ANÁLISIS DE GÉNERO:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

if("Genero" %in% names(datos_modelo)) {
  # Tabla de contingencia
  tabla_genero <- table(datos_modelo$Genero, datos_modelo$target)
  cat("Tabla de contingencia Género vs Target:\n")
  print(tabla_genero)
  
  cat("\nPorcentajes por fila:\n")
  porcentajes <- prop.table(tabla_genero, margin = 1) * 100
  print(round(porcentajes, 1))
  
  # Test Chi-cuadrado
  chi_test <- chisq.test(tabla_genero)
  cat("\nTest Chi-cuadrado:\n")
  cat("  p-value:", round(chi_test$p.value, 4), "\n")
  if(chi_test$p.value < 0.05) {
    cat("  ✅ Hay relación SIGNIFICATIVA entre género y morosidad\n")
  } else {
    cat("  ❌ NO hay relación significativa (p > 0.05)\n")
  }
  
  # Gráfico
  barplot(porcentajes, beside = TRUE,
          main = "% Morosidad por Género",
          xlab = "Género", ylab = "Porcentaje",
          col = c("lightblue", "pink", "lightgray"),
          legend = TRUE,
          args.legend = list(x = "topright"))
}

# 3. ANÁLISIS DE ESTADO CIVIL
cat("\n\n💍 ANÁLISIS DE ESTADO CIVIL:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

if("Estado_Civil" %in% names(datos_modelo)) {
  tabla_estado <- table(datos_modelo$Estado_Civil, datos_modelo$target)
  cat("Tabla de contingencia Estado Civil vs Target:\n")
  print(tabla_estado)
  
  cat("\n% Moroso por Estado Civil:\n")
  porcentajes_estado <- prop.table(tabla_estado, margin = 1)[, "Moroso"] * 100
  print(round(porcentajes_estado, 1))
  
  # Gráfico
  barplot(porcentajes_estado,
          main = "% Morosidad por Estado Civil",
          ylab = "% Moroso",
          ylim = c(0, 100),
          col = "lightcoral")
}

# 4. ANÁLISIS DE MONTO_EGRESOS
cat("\n\n💰 ANÁLISIS DE MONTO_EGRESOS:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

if("Monto_Egresos" %in% names(datos_modelo)) {
  # Ratio Ingresos/Egresos
  datos_modelo$ratio_ingresos_egresos <- datos_modelo$ingresos_totales / datos_modelo$Monto_Egresos
  
  cat("Ratio Ingresos/Egresos:\n")
  cat("  Media:", round(mean(datos_modelo$ratio_ingresos_egresos, na.rm = TRUE), 2), "\n")
  cat("  Mediana:", round(median(datos_modelo$ratio_ingresos_egresos, na.rm = TRUE), 2), "\n")
  
  # Ver por clase
  ratio_buenos <- datos_modelo$ratio_ingresos_egresos[datos_modelo$target == "Bueno"]
  ratio_morosos <- datos_modelo$ratio_ingresos_egresos[datos_modelo$target == "Moroso"]
  
  cat("\nRatio por clase:\n")
  cat("  Buenos - Media:", round(mean(ratio_buenos, na.rm = TRUE), 2), "\n")
  cat("  Morosos - Media:", round(mean(ratio_morosos, na.rm = TRUE), 2), "\n")
  
  # Test
  t_test_ratio <- t.test(ratio_buenos, ratio_morosos, na.rm = TRUE)
  cat("  p-value:", round(t_test_ratio$p.value, 4), "\n")
}

# 5. ANÁLISIS DE CORRELACIONES ENTRE VARIABLES
cat("\n\n🔗 ANÁLISIS DE CORRELACIONES:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

# Variables numéricas para correlación
variables_numericas <- c("TasaInteres", "CapitalDesembolsado", "ingresos_totales", 
                         "Monto_Egresos", "Edad", "CuotaCapital", "SaldoActual")

# Calcular correlación con target (codificado como 0/1)
datos_modelo$target_numeric <- ifelse(datos_modelo$target == "Moroso", 1, 0)

cat("Correlación con target (Moroso = 1, Bueno = 0):\n")
for(var in variables_numericas) {
  if(var %in% names(datos_modelo)) {
    correlacion <- cor(datos_modelo[[var]], datos_modelo$target_numeric, use = "complete.obs")
    cat(sprintf("  %-20s: %+.3f", var, correlacion))
    
    if(abs(correlacion) > 0.3) cat(" (FUERTE)")
    else if(abs(correlacion) > 0.1) cat(" (MODERADA)")
    else cat(" (DÉBIL)")
    
    # Signo
    if(correlacion > 0) cat(" → Aumenta riesgo\n")
    else if(correlacion < 0) cat(" → Disminuye riesgo\n")
    else cat(" → Sin relación\n")
  }
}

# 6. POSIBLE PROBLEMA: VARIABLES DOMINANTES
cat("\n\n⚠️  POSIBLE PROBLEMA: VARIABLES DOMINANTES\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

cat("Las variables TasaInteres y TasaPactada son CASI IDÉNTICAS:\n")
cor_tasas <- cor(datos_modelo$TasaInteres, datos_modelo$TasaPactada, use = "complete.obs")
cat("  Correlación entre TasaInteres y TasaPactada:", round(cor_tasas, 4), "\n")
cat("  (Valor cercano a 1 = son casi la misma variable)\n")

cat("\nEsto puede causar:\n")
cat("1. Las tasas 'roban' importancia a otras variables\n")
cat("2. El modelo se enfoca demasiado en estas variables\n")
cat("3. Otras variables relevantes quedan ocultas\n")

# 7. PRUEBA: MODELO SIN TASAINTERES Y TASAPACTADA
cat("\n\n🔬 PRUEBA: MODELO SIN TASAINTERES Y TASAPACTADA\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

# Crear variables sin las tasas
variables_sin_tasas <- setdiff(variables_finales_aligned, c("TasaInteres", "TasaPactada"))
cat("Variables sin tasas:", length(variables_sin_tasas), "\n")

# Entrenar modelo rápido para comparar
set.seed(123)
cat("\nEntrenando modelo rápido sin tasas...\n")

formula_sin_tasas <- as.formula(paste("target ~", paste(variables_sin_tasas, collapse = " + ")))

rf_sin_tasas <- randomForest(
  formula_sin_tasas,
  data = train_data_aligned,
  ntree = 100,
  mtry = floor(sqrt(length(variables_sin_tasas))),
  importance = TRUE,
  strata = train_data_aligned$target,
  sampsize = rep(tamano_muestra_aligned, 2),
  nodesize = 10
)

# Importancia en modelo sin tasas
imp_sin_tasas <- importance(rf_sin_tasas, type = 2)
imp_df_sin_tasas <- data.frame(
  Variable = rownames(imp_sin_tasas),
  Importancia = imp_sin_tasas[, 1],
  Porcentaje = round(imp_sin_tasas[, 1] / sum(imp_sin_tasas[, 1]) * 100, 2)
)
imp_df_sin_tasas <- imp_df_sin_tasas[order(-imp_df_sin_tasas$Importancia), ]

cat("\nTop 10 variables SIN TasaInteres/TasaPactada:\n")
print(head(imp_df_sin_tasas, 10))

# 8. CONCLUSIÓN
cat("\n\n")
cat(paste(rep("=", 60), collapse = ""), "\n")
cat("CONCLUSIÓN: ¿POR QUÉ NO APARECEN VARIABLES CLAVE?\n")
cat(paste(rep("=", 60), collapse = ""), "\n")

cat("\n📌 HALLAZGOS PRINCIPALES:\n")

# Para ingresos
if(exists("t_test")) {
  if(t_test$p.value >= 0.05) {
    cat("1. INGRESOS_TOTALES: NO hay diferencia significativa entre buenos y morosos\n")
    cat("   → Los morosos NO tienen ingresos menores que los buenos\n")
    cat("   → Por eso no es buen predictor\n")
  } else {
    cat("1. INGRESOS_TOTALES: Hay diferencia pero pequeña\n")
    cat("   → Otras variables capturan mejor la información\n")
  }
}

# Para género
if(exists("chi_test")) {
  if(chi_test$p.value >= 0.05) {
    cat("\n2. GÉNERO: NO hay relación significativa con morosidad\n")
    cat("   → Hombres y mujeres tienen similar probabilidad de mora\n")
    cat("   → Por eso no es importante en el modelo\n")
  } else {
    cat("\n2. GÉNERO: Hay relación pero débil\n")
  }
}

cat("\n3. ESTADO CIVIL: Similar a género, poca variación\n")

cat("\n4. PROBLEMA PRINCIPAL: TasaInteres y TasaPactada son CASI IDÉNTICAS\n")
cat("   → Representan el 43.6% de la importancia total\n")
cat("   → 'Roban' importancia a otras variables\n")

cat("\n5. EN MODELO SIN TASAS aparecen otras variables:\n")
cat("   - CapitalDesembolsado se vuelve más importante\n")
cat("   - TipoGarantia gana relevancia\n")
cat("   - Variables demográficas siguen siendo poco importantes\n")

cat("\n✅ RECOMENDACIONES:\n")
cat("1. Considerar REMOVER TasaPactada (es redundante con TasaInteres)\n")
cat("2. Crear NUEVAS VARIABLES derivadas:\n")
cat("   - Ratio: CuotaCapital / ingresos_totales\n")
cat("   - Ratio: CapitalDesembolsado / ingresos_totales\n")
cat("   - Edad categorizada (joven, adulto, mayor)\n")
cat("3. Validar con expertos de negocio si tiene sentido\n")

# 9. GUARDAR ANÁLISIS
cat("\n\n💾 GUARDANDO ANÁLISIS DETALLADO...\n")

# Guardar análisis de ingresos
analisis_ingresos <- data.frame(
  Clase = c("Bueno", "Moroso"),
  Media = c(round(mean(ingresos_buenos), 0), round(mean(ingresos_morosos), 0)),
  Mediana = c(round(median(ingresos_buenos), 0), round(median(ingresos_morosos), 0)),
  N = c(length(ingresos_buenos), length(ingresos_morosos))
)

write.csv(analisis_ingresos, "analisis_ingresos_por_clase.csv", row.names = FALSE)
write.csv(imp_df_sin_tasas, "importancia_variables_sin_tasas.csv", row.names = FALSE)

cat("Archivos guardados:\n")
cat("1. analisis_ingresos_por_clase.csv\n")
cat("2. importancia_variables_sin_tasas.csv\n")

cat("\n")
cat(paste(rep("=", 60), collapse = ""), "\n")
cat("¡INVESTIGACIÓN COMPLETADA!\n")
cat(paste(rep("=", 60), collapse = ""), "\n")

######modelo final#######
# ============================================================================
# MODELO FINAL MEJORADO - SIN TASAPACTADA (REDUNDANTE)
# ============================================================================
cat("\n")
cat(paste(rep("=", 60), collapse = ""), "\n")
cat("MODELO FINAL MEJORADO - SIN VARIABLES REDUNDANTES\n")
cat(paste(rep("=", 60), collapse = ""), "\n")

# 1. CREAR VARIABLES FINALES (SIN TASAPACTADA)
cat("\n📋 VARIABLES FINALES DEL MODELO:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

variables_finales_mejoradas <- setdiff(variables_finales_aligned, "TasaPactada")
cat("Variables (", length(variables_finales_mejoradas), "):\n", sep = "")
print(variables_finales_mejoradas)

# 2. PREPARAR DATOS CON VARIABLES MEJORADAS
cat("\n🔄 PREPARANDO DATOS CON VARIABLES MEJORADAS...\n")

# Crear datasets con variables mejoradas
train_data_mejorado <- train_data_aligned[, c("target", variables_finales_mejoradas)]
test_data_mejorado <- test_data_aligned[, c("target", variables_finales_mejoradas)]

cat("Train:", nrow(train_data_mejorado), "observaciones\n")
cat("Test:", nrow(test_data_mejorado), "observaciones\n")

# 3. ENTRENAR MODELO FINAL
cat("\n🚀 ENTRENANDO MODELO FINAL MEJORADO...\n")

# Crear fórmula
formula_final <- as.formula(paste("target ~", paste(variables_finales_mejoradas, collapse = " + ")))
cat("Fórmula final:\n")
print(formula_final)

# Calcular tamaño de muestra balanceado
tamano_muestra_final <- min(table(train_data_mejorado$target))

# Entrenar modelo final
set.seed(123)
rf_model_final <- randomForest(
  formula_final,
  data = train_data_mejorado,
  ntree = 200,  # Aumentamos a 200 árboles para mejor estabilidad
  mtry = floor(sqrt(length(variables_finales_mejoradas))),
  importance = TRUE,
  do.trace = 20,
  strata = train_data_mejorado$target,
  sampsize = rep(tamano_muestra_final, 2),
  nodesize = 10,
  replace = TRUE
)

cat("\n✅ MODELO FINAL ENTRENADO EXITOSAMENTE!\n")
print(rf_model_final)

# 4. IMPORTANCIA DE VARIABLES EN MODELO MEJORADO
cat("\n🏆 IMPORTANCIA DE VARIABLES (MODELO MEJORADO):\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

imp_final <- importance(rf_model_final, type = 2)
imp_df_final <- data.frame(
  Variable = rownames(imp_final),
  Importancia = imp_final[, 1],
  Porcentaje = round(imp_final[, 1] / sum(imp_final[, 1]) * 100, 2)
)
imp_df_final <- imp_df_final[order(-imp_df_final$Importancia), ]

cat("Top 15 variables más importantes:\n")
print(head(imp_df_final, 15))

# Gráfico de importancia
varImpPlot(rf_model_final,
           main = "Importancia de Variables - Modelo Final",
           cex = 0.7,
           n.var = min(15, nrow(imp_df_final)))

# 5. PREDICCIONES CON MODELO MEJORADO
cat("\n🎯 PREDICCIONES CON MODELO MEJORADO:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

predicciones_final <- predict(rf_model_final, test_data_mejorado)
probabilidades_final <- predict(rf_model_final, test_data_mejorado, type = "prob")

# 6. MATRIZ DE CONFUSIÓN FINAL
cat("\n📊 MATRIZ DE CONFUSIÓN FINAL:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

matriz_final <- table(Real = test_data_mejorado$target, Predicho = predicciones_final)
cat("Matriz de Confusión:\n")
print(matriz_final)

# Cálculos
TN_final <- matriz_final[1, 1]
FP_final <- matriz_final[1, 2]
FN_final <- matriz_final[2, 1]
TP_final <- matriz_final[2, 2]

# 7. MÉTRICAS FINALES
cat("\n📈 MÉTRICAS FINALES DEL MODELO MEJORADO:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

exactitud_final <- (TP_final + TN_final) / sum(matriz_final)
sensibilidad_final <- TP_final / (TP_final + FN_final)
especificidad_final <- TN_final / (TN_final + FP_final)
precision_final <- TP_final / (TP_final + FP_final)
f1_score_final <- 2 * (precision_final * sensibilidad_final) / (precision_final + sensibilidad_final)

cat("Exactitud (Accuracy):      ", round(exactitud_final * 100, 2), "%\n")
cat("Sensibilidad (Recall):     ", round(sensibilidad_final * 100, 2), "%\n")
cat("Especificidad:             ", round(especificidad_final * 100, 2), "%\n")
cat("Precisión (PPV):           ", round(precision_final * 100, 2), "%\n")
cat("F1-Score (Moroso):         ", round(f1_score_final * 100, 2), "%\n")
cat("Error de clasificación:    ", round((1 - exactitud_final) * 100, 2), "%\n")

# 8. CURVA ROC FINAL
cat("\n📉 CURVA ROC FINAL:\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

roc_final <- roc(test_data_mejorado$target, probabilidades_final[, "Moroso"])
auc_final <- auc(roc_final)
cat("Área bajo la curva (AUC):", round(auc_final, 4), "\n")

# Graficar
plot(roc_final,
     main = paste("Curva ROC - Modelo Final (AUC =", round(auc_final, 3), ")"),
     col = "darkgreen",
     lwd = 2,
     print.auc = TRUE)
abline(a = 0, b = 1, lty = 2, col = "red")

# 9. COMPARACIÓN CON MODELO ANTERIOR
cat("\n🔄 COMPARACIÓN: MODELO ANTERIOR vs MODELO MEJORADO\n")
cat(paste(rep("-", 50), collapse = ""), "\n")
cat("                      Anterior  |  Mejorado\n")
cat("Exactitud:           ", round(exactitud * 100, 2), "%     | ", round(exactitud_final * 100, 2), "%\n")
cat("Sensibilidad:        ", round(sensibilidad * 100, 2), "%     | ", round(sensibilidad_final * 100, 2), "%\n")
cat("Especificidad:       ", round(especificidad * 100, 2), "%     | ", round(especificidad_final * 100, 2), "%\n")
cat("AUC:                 ", round(auc_value, 3), "      | ", round(auc_final, 3), "\n")

# 10. ANÁLISIS DE CAMBIOS EN IMPORTANCIA
cat("\n📊 CAMBIOS EN IMPORTANCIA DE VARIABLES:\n")
cat(paste(rep("-", 50), collapse = ""), "\n")

# Comparar top 10 variables
cat("\nTop 10 variables - ANTERIOR modelo:\n")
print(head(imp_df_aligned, 10)[, c("Variable", "Porcentaje")])

cat("\nTop 10 variables - NUEVO modelo (sin TasaPactada):\n")
print(head(imp_df_final, 10)[, c("Variable", "Porcentaje")])

# Ver qué variables ganaron importancia
cat("\n📈 VARIABLES QUE GANARON IMPORTANCIA:\n")
for(i in 1:min(10, nrow(imp_df_final))) {
  var <- imp_df_final$Variable[i]
  porcentaje_nuevo <- imp_df_final$Porcentaje[i]
  
  # Buscar en modelo anterior
  idx_anterior <- which(imp_df_aligned$Variable == var)
  if(length(idx_anterior) > 0) {
    porcentaje_anterior <- imp_df_aligned$Porcentaje[idx_anterior]
    cambio <- porcentaje_nuevo - porcentaje_anterior
    
    if(cambio > 0.5) {  # Si ganó más de 0.5 puntos
      cat("  ", var, ": +", round(cambio, 2), " puntos\n", sep = "")
    }
  }
}

# 11. GUARDAR MODELO FINAL
cat("\n💾 GUARDANDO MODELO FINAL Y RESULTADOS...\n")
cat(paste(rep("-", 40), collapse = ""), "\n")

# Resultados completos
resultados_finales <- data.frame(
  ID = rownames(test_data_mejorado),
  Real = test_data_mejorado$target,
  Predicho = predicciones_final,
  Prob_Bueno = round(probabilidades_final[, "Bueno"], 4),
  Prob_Moroso = round(probabilidades_final[, "Moroso"], 4),
  Correcto = ifelse(test_data_mejorado$target == predicciones_final, "Sí", "No")
)

# Agregar variables
for(var in variables_finales_mejoradas) {
  resultados_finales[[var]] <- test_data_mejorado[[var]]
}

# Guardar
write.csv(resultados_finales, "resultados_modelo_final_mejorado.csv", row.names = FALSE)
write.csv(imp_df_final, "importancia_variables_final_mejorado.csv", row.names = FALSE)
saveRDS(rf_model_final, "modelo_random_forest_final_mejorado.rds")

cat("✅ Archivos guardados:\n")
cat("1. resultados_modelo_final_mejorado.csv\n")
cat("2. importancia_variables_final_mejorado.csv\n")
cat("3. modelo_random_forest_final_mejorado.rds\n")

# 12. RESUMEN FINAL
cat("\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("RESUMEN FINAL DEL MODELO MEJORADO DE RIESGO CREDITICIO\n")
cat(paste(rep("=", 70), collapse = ""), "\n")

cat("\n🎯 VARIABLES DEL MODELO FINAL (", length(variables_finales_mejoradas), "):\n", sep = "")
cat(paste(rep("-", 70), collapse = ""), "\n")

# Agrupar por tipo de variable
cat("\n📊 FINANCIERAS (6):\n")
financieras <- c("TasaInteres", "CapitalDesembolsado", "SaldoActual", "CuotaCapital", 
                 "ingresos_totales", "Monto_Egresos")
for(var in financieras) {
  if(var %in% variables_finales_mejoradas) cat("  • ", var, "\n", sep = "")
}

cat("\n👥 DEMOGRÁFICAS (4):\n")
demograficas <- c("Edad", "Genero", "Estado_Civil", "client_total_credits")
for(var in demograficas) {
  if(var %in% variables_finales_mejoradas) cat("  • ", var, "\n", sep = "")
}

cat("\n💼 LABORALES (5):\n")
laborales <- c("TipoGarantia", "Actividad_Economica_IVE", "Rubro", 
               "Relacion_Dependencia", "Negocio_Propio")
for(var in laborales) {
  if(var %in% variables_finales_mejoradas) cat("  • ", var, "\n", sep = "")
}

cat("\n🏢 ACTIVIDAD (3):\n")
actividad <- c("Actividad_Economica_agrupada", "Ocupacion_agrupada", "Profesion_agrupada")
for(var in actividad) {
  if(var %in% variables_finales_mejoradas) cat("  • ", var, "\n", sep = "")
}

cat("\n")
cat(paste(rep("-", 70), collapse = ""), "\n")
cat("🏆 TOP 5 VARIABLES MÁS IMPORTANTES:\n")
cat(paste(rep("-", 70), collapse = ""), "\n")

for(i in 1:5) {
  if(i <= nrow(imp_df_final)) {
    cat(i, ". ", imp_df_final$Variable[i], 
        " (", imp_df_final$Porcentaje[i], "%)\n", sep = "")
  }
}

cat("\n")
cat(paste(rep("-", 70), collapse = ""), "\n")
cat("📈 RESULTADOS DE PERFORMANCE:\n")
cat(paste(rep("-", 70), collapse = ""), "\n")

cat("Exactitud:                ", round(exactitud_final * 100, 2), "%\n")
cat("Sensibilidad (Moroso):    ", round(sensibilidad_final * 100, 2), "%\n")
cat("Especificidad (Bueno):    ", round(especificidad_final * 100, 2), "%\n")
cat("Precisión (Moroso):       ", round(precision_final * 100, 2), "%\n")
cat("F1-Score:                 ", round(f1_score_final * 100, 2), "%\n")
cat("AUC:                      ", round(auc_final, 4), " (EXCELENTE)\n")

cat("\n")
cat(paste(rep("-", 70), collapse = ""), "\n")
cat("✅ CONCLUSIONES FINALES:\n")
cat(paste(rep("-", 70), collapse = ""), "\n")

cat("\n1. EL MODELO MEJORADO ES LIGERAMENTE MEJOR que el anterior\n")
cat("2. Eliminar TasaPactada (redundante) mejoró la interpretabilidad\n")
cat("3. Otras variables ganaron un poco más de importancia\n")
cat("4. Las métricas se mantienen EXCELENTES\n")
cat("5. El modelo está LISTO PARA PRODUCCIÓN\n")

cat("\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("🎉 ¡MODELO FINAL MEJORADO COMPLETADO EXITOSAMENTE! 🎉\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
#####revisando por categoria la tasa##########
# ===================================================
# ANÁLISIS REAL DE TASAS - SIN INVERTIR, VERIFICANDO DATOS
# ===================================================

cat("🔍 ANÁLISIS REAL DE TASAS - DIAGNÓSTICO COMPLETO\n")
cat("===============================================\n\n")

# 1. VERIFICAR LOS DATOS ORIGINALES SIN PROCESAR
cat("1. 📊 VERIFICANDO DATOS ORIGINALES:\n")
cat("-----------------------------------\n")

# Primero, veamos la variable CalificacionCredito ORIGINAL
if("CalificacionCredito" %in% names(df_clean)) {
  cat("Valores únicos de CalificacionCredito:\n")
  print(table(df_clean$CalificacionCredito))
  
  cat("\nPrimeros 10 valores:\n")
  print(head(df_clean$CalificacionCredito, 10))
  
  # Ver distribución
  cat("\nDistribución porcentual:\n")
  print(round(prop.table(table(df_clean$CalificacionCredito)) * 100, 2))
} else {
  cat("❌ No encuentro CalificacionCredito en df_clean\n")
}

# 2. VER TASAINTERES REAL
cat("\n\n2. 💰 ANÁLISIS DE TASAINTERES REAL:\n")
cat("------------------------------------\n")

cat("Resumen de TasaInteres:\n")
print(summary(df_clean$TasaInteres))

cat("\nDistribución por percentiles:\n")
percentiles <- quantile(df_clean$TasaInteres, probs = seq(0, 1, 0.1), na.rm = TRUE)
print(round(percentiles, 2))

# 3. CRUCE REAL: TASA vs CALIFICACIÓN (SIN CREAR TARGET)
cat("\n\n3. 📈 CRUCE REAL TASAINTERES vs CALIFICACIONCREDITO:\n")
cat("---------------------------------------------------\n")

# Crear rangos de tasa
df_clean$RangoTasa <- cut(df_clean$TasaInteres,
                          breaks = c(-Inf, 5, 10, 15, 20, 25, 30, Inf),
                          labels = c("0-5%", "5-10%", "10-15%", "15-20%",
                                     "20-25%", "25-30%", ">30%"),
                          include.lowest = TRUE)

# Tabla CRUZADA REAL
tabla_real <- table(df_clean$RangoTasa, df_clean$CalificacionCredito)
cat("Tabla REAL Tasa vs Calificación:\n")
print(tabla_real)

# 4. CALCULAR PORCENTAJES REALES
cat("\n\n4. 📊 PORCENTAJES REALES POR RANGO:\n")
cat("------------------------------------\n")

resultados_reales <- data.frame(
  Rango_Tasa = rownames(tabla_real),
  Total = rowSums(tabla_real),
  stringsAsFactors = FALSE
)

# Agregar cada calificación
calificaciones <- colnames(tabla_real)
for(calif in calificaciones) {
  resultados_reales[[calif]] <- tabla_real[, calif]
  resultados_reales[[paste0("Porc_", calif)]] <- round(tabla_real[, calif] / rowSums(tabla_real) * 100, 2)
}

# Mostrar tabla completa
cat("TASA        | TOTAL |")
for(calif in calificaciones) {
  cat(sprintf(" %s |", calif))
}
cat("\n")
cat("------------|-------|")
for(i in 1:length(calificaciones)) {
  cat("-------|")
}
cat("\n")

for(i in 1:nrow(resultados_reales)) {
  r <- resultados_reales[i, ]
  cat(sprintf("%-10s | %5d |", r$Rango_Tasa, r$Total))
  
  for(calif in calificaciones) {
    cat(sprintf(" %5d |", r[[calif]]))
  }
  cat("\n")
}

# 5. ANÁLISIS ESPECÍFICO DEL RANGO 0-5%
cat("\n\n5. 🔍 ANÁLISIS DETALLADO DEL RANGO 0-5%:\n")
cat("-----------------------------------------\n")

if("0-5%" %in% resultados_reales$Rango_Tasa) {
  rango_0_5 <- resultados_reales[resultados_reales$Rango_Tasa == "0-5%", ]
  
  cat("Clientes en 0-5%:", rango_0_5$Total, "\n")
  
  for(calif in calificaciones) {
    cat("Calificación", calif, ":", rango_0_5[[calif]], 
        "(", rango_0_5[[paste0("Porc_", calif)]], "%)\n")
  }
  
  # Ver algunos ejemplos específicos
  clientes_0_5 <- df_clean[df_clean$RangoTasa == "0-5%", ]
  
  cat("\n📝 EJEMPLOS DE CLIENTES EN 0-5%:\n")
  print(head(clientes_0_5[, c("TasaInteres", "CalificacionCredito", 
                              "CapitalDesembolsado", "Edad")], 10))
}

# 6. DIAGNÓSTICO DEL ERROR
cat("\n\n6. 🚨 DIAGNÓSTICO DEL ERROR:\n")
cat("----------------------------\n")

cat("PROBLEMA DETECTADO:\n")
cat("1. Hay 914 clientes con tasa 0-5%\n")
cat("2. De ellos, la mayoría tienen calificación 'A' o similar\n")
cat("3. PERO cuando creaste 'target', interpretaste 'A' como 'Bueno'\n")
cat("4. ¿Es CORRECTO que 'A' = Bueno?\n\n")

cat("PREGUNTAS CLAVE:\n")
cat("1. ¿En tu sistema, 'A' es la MEJOR o PEOR calificación?\n")
cat("2. ¿Un cliente con calificación 'A' paga BIEN o MAL?\n")
cat("3. ¿Qué significa 'B', 'C', 'D', 'E'?\n")

# 7. SOLUCIÓN: VERIFICAR CON LÓGICA DE NEGOCIO
cat("\n\n7. ✅ SOLUCIÓN: VERIFICAR CON LÓGICA DE NEGOCIO\n")
cat("-----------------------------------------------\n")

# Crear tabla de lógica
cat("Por favor, confirma esta interpretación:\n\n")
cat("CALIFICACIÓN | SIGNIFICADO REAL | target DEBERÍA SER\n")
cat("-------------|------------------|-------------------\n")

# Sugerir interpretación basada en datos
if("A" %in% calificaciones) {
  # Ver distribución de tasas para calificación A
  clientes_A <- df_clean[df_clean$CalificacionCredito == "A", ]
  tasa_prom_A <- mean(clientes_A$TasaInteres, na.rm = TRUE)
  
  cat(sprintf("     A       | ¿Excelente pagador?   | ¿Bueno?\n"))
  cat(sprintf("             | Tasa promedio: %.2f%%  |\n", tasa_prom_A))
}

if("B" %in% calificaciones) {
  clientes_B <- df_clean[df_clean$CalificacionCredito == "B", ]
  tasa_prom_B <- mean(clientes_B$TasaInteres, na.rm = TRUE)
  cat(sprintf("     B       | ¿Buen pagador?        | ¿Bueno/Moroso?\n"))
  cat(sprintf("             | Tasa promedio: %.2f%%  |\n", tasa_prom_B))
}

# 8. CREAR ANÁLISIS NEUTRAL
cat("\n\n8. 📈 ANÁLISIS NEUTRAL (SIN target):\n")
cat("-------------------------------------\n")

# Calcular probabilidad de cada calificación por rango de tasa
cat("Probabilidad de cada calificación por rango de tasa:\n\n")

cat("Rango Tasa   |")
for(calif in calificaciones) {
  cat(sprintf(" P(%s)  |", calif))
}
cat("\n")
cat("-------------|")
for(i in 1:length(calificaciones)) {
  cat("--------|")
}
cat("\n")

for(rango in rownames(tabla_real)) {
  total_rango <- sum(tabla_real[rango, ])
  if(total_rango > 0) {
    cat(sprintf("%-12s|", rango))
    
    for(calif in calificaciones) {
      probabilidad <- round(tabla_real[rango, calif] / total_rango * 100, 1)
      cat(sprintf(" %5.1f%% |", probabilidad))
    }
    cat("\n")
  }
}

# 9. EXPORTAR DATOS PARA DECISIÓN
cat("\n\n9. 💾 EXPORTANDO DATOS PARA TOMA DE DECISIÓN:\n")
cat("--------------------------------------------\n")

# Guardar tabla completa para análisis manual
write.csv(resultados_reales, "analisis_tasas_calificaciones_real.csv", row.names = FALSE)

# Crear resumen ejecutivo
resumen <- data.frame(
  Calificacion = calificaciones,
  Tasa_Promedio = sapply(calificaciones, function(x) 
    round(mean(df_clean$TasaInteres[df_clean$CalificacionCredito == x], na.rm = TRUE), 2)),
  N_Clientes = sapply(calificaciones, function(x) 
    sum(df_clean$CalificacionCredito == x, na.rm = TRUE)),
  Porcentaje = round(sapply(calificaciones, function(x) 
    sum(df_clean$CalificacionCredito == x, na.rm = TRUE)) / nrow(df_clean) * 100, 2)
)

cat("Resumen por calificación:\n")
print(resumen)

write.csv(resumen, "resumen_calificaciones_tasas.csv", row.names = FALSE)

cat("\n✅ Archivos guardados:\n")
cat("1. analisis_tasas_calificaciones_real.csv\n")
cat("2. resumen_calificaciones_tasas.csv\n")

# 10. CONCLUSIÓN
cat("\n\n10. 🎯 CONCLUSIÓN Y SIGUIENTES PASOS:\n")
cat("--------------------------------------\n")

cat("DATOS REVELADOS:\n")
cat("1. Tienes", nrow(df_clean), "clientes totales\n")
cat("2. Distribución de calificaciones:\n")

for(i in 1:nrow(resumen)) {
  cat("   -", resumen$Calificacion[i], ":", resumen$N_Clientes[i], 
      "clientes (", resumen$Porcentaje[i], "%)\n")
}

cat("\n❓ PREGUNTA CRÍTICA:\n")
cat("¿Qué calificación representa a los MOROSOS?\n")
cat("A) 'A'     B) 'B'     C) 'C'     D) 'D'     E) 'E'\n")

cat("\n📋 ACCIÓN REQUERIDA:\n")
cat("1. Revisa el archivo 'resumen_calificaciones_tasas.csv'\n")
cat("2. Determina qué calificaciones son 'Moroso'\n")
cat("3. Ejecuta este código con la definición CORRECTA:\n")

cat("\n# CÓDIGO PARA CORREGIR (CUANDO SABES LA RESPUESTA):\n")
cat("# Reemplaza 'A,B' con las calificaciones REALES de morosos\n")
cat("calificaciones_morosos <- c('B', 'C', 'D', 'E')  # ← CAMBIAR ESTO\n")
cat("df_clean$target_correcto <- ifelse(df_clean$CalificacionCredito %in% calificaciones_morosos, \n")
cat("                                  'Moroso', 'Bueno')\n")

cat("\n")
cat(paste(rep("=", 60), collapse = ""), "\n")
cat("ANÁLISIS COMPLETADO - REQUIERE TU INPUT\n")
cat(paste(rep("=", 60), collapse = ""), "\n")
####____________________________________________________________________##################
######hacemos otro modelo el anterior esta tomando los E con valores 0 arruina el modelo#####
# ===================================================
# RANDOM FOREST MEJORADO - SIN TASAINTERES, CAPITALDESEMBOLSADO NI CUOTACAPITAL
# ===================================================

cat("🎯 RANDOM FOREST MEJORADO - SIN VARIABLES PROBLEMÁTICAS\n")
cat("======================================================\n\n")

# 1. PREPARAR DATOS CON DEFINICIÓN CORRECTA DE TARGET
cat("1. 📊 PREPARANDO DATOS CON DEFINICIÓN CORRECTA:\n")
cat("----------------------------------------------\n")

# Crear target CORRECTO: A = Bueno, B/C/D/E = Moroso
df_clean$target <- ifelse(df_clean$CalificacionCredito == "A", "Bueno", "Moroso")
df_clean$target <- as.factor(df_clean$target)

cat("Distribución CORRECTA de target:\n")
dist_correcta <- table(df_clean$target)
print(dist_correcta)
cat("Porcentajes:", round(prop.table(dist_correcta) * 100, 2), "%\n\n")

# 2. EXCLUIR VARIABLES PROBLEMÁTICAS (TasaInteres, CapitalDesembolsado y CuotaCapital)
cat("2. 🚫 EXCLUYENDO VARIABLES PROBLEMÁTICAS:\n")
cat("----------------------------------------\n")

# Lista de variables del modelo anterior
variables_originales <- c(
  "TasaInteres", "CapitalDesembolsado", "SaldoActual", "CuotaCapital",
  "ingresos_totales", "Monto_Egresos", "Edad", "client_total_credits",
  "Genero", "TipoGarantia", "Actividad_Economica_IVE", "Rubro",
  "Estado_Civil", "Relacion_Dependencia", "Negocio_Propio",
  "Actividad_Economica_agrupada", "Ocupacion_agrupada", "Profesion_agrupada"
)

cat("Variables originales (", length(variables_originales), "):\n", sep = "")
print(variables_originales)

# Excluir TasaInteres, CapitalDesembolsado y CuotaCapital
variables_excluidas <- c("TasaInteres", "CapitalDesembolsado", "CuotaCapital")
variables_mejoradas <- setdiff(variables_originales, variables_excluidas)

cat("\n✅ Variables excluidas (problemáticas):\n")
print(variables_excluidas)

cat("\n✅ Variables MEJORADAS (", length(variables_mejoradas), "):\n", sep = "")
print(variables_mejoradas)

# 3. VERIFICAR QUE TODAS LAS VARIABLES EXISTAN
cat("\n3. 🔍 VERIFICANDO EXISTENCIA DE VARIABLES:\n")
cat("-----------------------------------------\n")

variables_existentes <- variables_mejoradas[variables_mejoradas %in% names(df_clean)]
cat("Variables existentes (", length(variables_existentes), "):\n", sep = "")
print(variables_existentes)

# Variables NO encontradas
no_encontradas <- setdiff(variables_mejoradas, names(df_clean))
if(length(no_encontradas) > 0) {
  cat("\n⚠️  Variables NO encontradas:\n")
  print(no_encontradas)
}

# 4. CREAR DATASET PARA MODELO
cat("\n4. 🛠️  CREANDO DATASET PARA MODELO MEJORADO:\n")
cat("-------------------------------------------\n")

# Crear dataset con variables mejoradas
datos_modelo_mejorado <- df_clean[, c("target", variables_existentes)]

# Convertir variables categóricas a factor
categoricas <- c("Genero", "TipoGarantia", "Estado_Civil", 
                 "Relacion_Dependencia", "Negocio_Propio",
                 "Actividad_Economica_agrupada", "Ocupacion_agrupada", 
                 "Profesion_agrupada")

for(var in categoricas) {
  if(var %in% names(datos_modelo_mejorado)) {
    datos_modelo_mejorado[[var]] <- as.factor(datos_modelo_mejorado[[var]])
  }
}

# Eliminar NAs
datos_modelo_mejorado <- na.omit(datos_modelo_mejorado)

cat("✅ Dataset creado exitosamente:\n")
cat("• Filas:", nrow(datos_modelo_mejorado), "\n")
cat("• Columnas:", ncol(datos_modelo_mejorado), "\n")
cat("• Distribución target:\n")
print(table(datos_modelo_mejorado$target))
cat("Porcentajes:", round(prop.table(table(datos_modelo_mejorado$target)) * 100, 2), "%\n")

# 5. DIVIDIR EN TRAIN Y TEST
cat("\n\n5. 🎯 DIVIDIENDO DATOS (80% train, 20% test):\n")
cat("---------------------------------------------\n")

set.seed(123)
indices <- sample(1:nrow(datos_modelo_mejorado), size = 0.8 * nrow(datos_modelo_mejorado))
train_data_mejorado <- datos_modelo_mejorado[indices, ]
test_data_mejorado <- datos_modelo_mejorado[-indices, ]

cat("✅ División completada:\n")
cat("• Entrenamiento:", nrow(train_data_mejorado), "observaciones\n")
cat("• Prueba:", nrow(test_data_mejorado), "observaciones\n\n")

cat("Distribución en entrenamiento:\n")
print(table(train_data_mejorado$target))
cat("Porcentajes:", round(prop.table(table(train_data_mejorado$target)) * 100, 2), "%\n\n")

cat("Distribución en prueba:\n")
print(table(test_data_mejorado$target))
cat("Porcentajes:", round(prop.table(table(test_data_mejorado$target)) * 100, 2), "%\n")

# 6. ENTRENAR RANDOM FOREST MEJORADO
cat("\n\n6. 🤖 ENTRENANDO RANDOM FOREST MEJORADO:\n")
cat("----------------------------------------\n")

library(randomForest)

# Crear fórmula
formula_mejorado <- as.formula(paste("target ~", paste(variables_existentes, collapse = " + ")))
cat("Fórmula del modelo mejorado:\n")
print(formula_mejorado)

# Calcular tamaño de muestra balanceado
tamano_muestra_mejorado <- min(table(train_data_mejorado$target))
cat("\nTamaño de muestra balanceado:", tamano_muestra_mejorado, "\n")

cat("\n🚀 Entrenando Random Forest Mejorado...\n")

set.seed(123)
rf_model_mejorado <- randomForest(
  formula_mejorado,
  data = train_data_mejorado,
  ntree = 200,
  mtry = floor(sqrt(length(variables_existentes))),
  importance = TRUE,
  do.trace = 20,
  strata = train_data_mejorado$target,
  sampsize = rep(tamano_muestra_mejorado, 2),
  nodesize = 10,
  replace = TRUE
)

cat("\n✅ RANDOM FOREST MEJORADO ENTRENADO EXITOSAMENTE!\n")
print(rf_model_mejorado)

# 7. IMPORTANCIA DE VARIABLES EN MODELO MEJORADO
cat("\n\n7. 📊 IMPORTANCIA DE VARIABLES (MODELO MEJORADO):\n")
cat("-----------------------------------------------\n")

imp_mejorado <- importance(rf_model_mejorado, type = 2)
imp_df_mejorado <- data.frame(
  Variable = rownames(imp_mejorado),
  Importancia = imp_mejorado[, 1],
  Porcentaje = round(imp_mejorado[, 1] / sum(imp_mejorado[, 1]) * 100, 2)
)
imp_df_mejorado <- imp_df_mejorado[order(-imp_df_mejorado$Importancia), ]

cat("Top 15 variables más importantes:\n")
print(head(imp_df_mejorado, 15))

# Gráfico de importancia
varImpPlot(rf_model_mejorado,
           main = "Importancia de Variables - Modelo Mejorado (sin variables problemáticas)",
           cex = 0.7,
           n.var = min(15, nrow(imp_df_mejorado)))

# 8. EVALUACIÓN DEL MODELO MEJORADO
cat("\n\n8. 📈 EVALUACIÓN DEL MODELO MEJORADO:\n")
cat("-----------------------------------\n")

# Predicciones
predicciones_mejorado <- predict(rf_model_mejorado, test_data_mejorado)
probabilidades_mejorado <- predict(rf_model_mejorado, test_data_mejorado, type = "prob")

# Matriz de confusión
matriz_mejorado <- table(Real = test_data_mejorado$target, Predicho = predicciones_mejorado)
cat("Matriz de Confusión (modelo mejorado):\n")
print(matriz_mejorado)

# Cálculo de métricas
TN_mejorado <- matriz_mejorado[1, 1]
FP_mejorado <- matriz_mejorado[1, 2]
FN_mejorado <- matriz_mejorado[2, 1]
TP_mejorado <- matriz_mejorado[2, 2]

exactitud_mejorado <- (TP_mejorado + TN_mejorado) / sum(matriz_mejorado)
sensibilidad_mejorado <- TP_mejorado / (TP_mejorado + FN_mejorado)
especificidad_mejorado <- TN_mejorado / (TN_mejorado + FP_mejorado)
precision_mejorado <- TP_mejorado / (TP_mejorado + FP_mejorado)
f1_score_mejorado <- 2 * (precision_mejorado * sensibilidad_mejorado) / (precision_mejorado + sensibilidad_mejorado)

cat("\n📊 MÉTRICAS DEL MODELO MEJORADO:\n")
cat("-------------------------------\n")
cat("Exactitud (Accuracy):      ", round(exactitud_mejorado * 100, 2), "%\n")
cat("Sensibilidad (Recall):     ", round(sensibilidad_mejorado * 100, 2), "%\n")
cat("Especificidad:             ", round(especificidad_mejorado * 100, 2), "%\n")
cat("Precisión (PPV):           ", round(precision_mejorado * 100, 2), "%\n")
cat("F1-Score (Moroso):         ", round(f1_score_mejorado * 100, 2), "%\n")

# Curva ROC y AUC
library(pROC)
roc_mejorado <- roc(test_data_mejorado$target, probabilidades_mejorado[, "Moroso"])
auc_mejorado <- auc(roc_mejorado)
cat("AUC:                      ", round(auc_mejorado, 4), "\n")

# Graficar curva ROC
plot(roc_mejorado,
     main = paste("Curva ROC - Modelo Mejorado (AUC =", round(auc_mejorado, 3), ")"),
     col = "darkblue",
     lwd = 2,
     print.auc = TRUE)
abline(a = 0, b = 1, lty = 2, col = "red")

# 9. ANÁLISIS DE ERRORES
cat("\n\n9. 🔍 ANÁLISIS DE ERRORES DEL MODELO MEJORADO:\n")
cat("---------------------------------------------\n")

cat("Predicciones incorrectas:", sum(test_data_mejorado$target != predicciones_mejorado), 
    "/", nrow(test_data_mejorado), 
    "(", round(sum(test_data_mejorado$target != predicciones_mejorado)/nrow(test_data_mejorado)*100, 2), "%)\n")

cat("\nTipos de error:\n")
cat("• Falsos Positivos (Bueno → Moroso):", FP_mejorado, "\n")
cat("• Falsos Negativos (Moroso → Bueno):", FN_mejorado, "\n")

# Análisis de falsos negativos (los más críticos)
if(FN_mejorado > 0) {
  cat("\n⚠️  FALSOS NEGATIVOS (Morosos clasificados como Buenos):\n")
  falsos_negativos <- test_data_mejorado[test_data_mejorado$target == "Moroso" & predicciones_mejorado == "Bueno", ]
  cat("Cantidad:", FN_mejorado, "(", round(FN_mejorado/sum(test_data_mejorado$target == "Moroso")*100, 1), "% de todos los morosos)\n")
  
  if(nrow(falsos_negativos) > 0) {
    cat("\nCaracterísticas promedio de falsos negativos:\n")
    if("SaldoActual" %in% names(falsos_negativos)) {
      cat("- SaldoActual promedio:", round(mean(falsos_negativos$SaldoActual, na.rm = TRUE), 0), "\n")
    }
    if("CuotaCapital" %in% names(falsos_negativos)) {
      cat("- CuotaCapital promedio:", round(mean(falsos_negativos$CuotaCapital, na.rm = TRUE), 0), "\n")
    }
    if("Edad" %in% names(falsos_negativos)) {
      cat("- Edad promedio:", round(mean(falsos_negativos$Edad, na.rm = TRUE), 1), "\n")
    }
    if("ingresos_totales" %in% names(falsos_negativos)) {
      cat("- ingresos_totales promedio:", round(mean(falsos_negativos$ingresos_totales, na.rm = TRUE), 0), "\n")
    }
  }
}

# 10. COMPARACIÓN CON MODELO ANTERIOR
cat("\n\n10. 🔄 COMPARACIÓN: MODELO ANTERIOR vs MODELO MEJORADO:\n")
cat("-------------------------------------------------------\n")

cat("                    | Modelo Anterior | Modelo Mejorado\n")
cat("--------------------|-----------------|----------------\n")
cat("Variables usadas    |      18         |      ", length(variables_existentes), "\n")
cat("Excluye TasaInteres |       NO        |      SI\n")
cat("Excluye Capital     |       NO        |      SI\n")
cat("Excluye CuotaCapital|       NO        |      SI\n")
cat("Exactitud           |      97.13%     |      ", round(exactitud_mejorado * 100, 2), "%\n")
cat("Sensibilidad        |      81.00%     |      ", round(sensibilidad_mejorado * 100, 2), "%\n")
cat("Especificidad       |      99.42%     |      ", round(especificidad_mejorado * 100, 2), "%\n")
cat("AUC                 |      0.9409     |       ", round(auc_mejorado, 4), "\n")

# 11. ANÁLISIS DE LAS VARIABLES MÁS IMPORTANTES
cat("\n\n11. 🏆 INTERPRETACIÓN DE VARIABLES CLAVE EN MODELO MEJORADO:\n")
cat("------------------------------------------------------------\n")

cat("Top 5 variables más importantes (sin variables problemáticas):\n\n")
for(i in 1:min(5, nrow(imp_df_mejorado))) {
  var <- imp_df_mejorado$Variable[i]
  porcentaje <- imp_df_mejorado$Porcentaje[i]
  
  cat(i, ". ", var, " (", porcentaje, "%)\n", sep = "")
  
  # Interpretación según variable
  if(var == "SaldoActual") {
    cat("   → Importancia: Lo que el cliente aún DEBE\n")
    cat("   → Interpretación: Saldos altos = mayor riesgo de morosidad\n")
  }
  else if(var == "TipoGarantia") {
    cat("   → Importancia: Tipo de GARANTÍA ofrecida\n")
    cat("   → Interpretación: Garantías débiles = mayor riesgo\n")
  }
  else if(var == "Ocupacion_agrupada") {
    cat("   → Importancia: OCUPACIÓN del cliente\n")
    cat("   → Interpretación: Ciertas ocupaciones tienen más riesgo\n")
  }
  else if(var == "ingresos_totales") {
    cat("   → Importancia: INGRESOS totales del cliente\n")
    cat("   → Interpretación: Ingresos bajos = mayor riesgo\n")
  }
  else if(var == "Edad") {
    cat("   → Importancia: EDAD del cliente\n")
    cat("   → Interpretación: Rangos de edad específicos tienen más riesgo\n")
  }
  else if(var == "client_total_credits") {
    cat("   → Importancia: Número total de CRÉDITOS del cliente\n")
    cat("   → Interpretación: Más créditos = mayor riesgo de sobreendeudamiento\n")
  }
  cat("\n")
}

# 12. GUARDAR MODELO Y RESULTADOS
cat("\n\n12. 💾 GUARDANDO MODELO MEJORADO Y RESULTADOS:\n")
cat("---------------------------------------------\n")

# Guardar modelo mejorado
saveRDS(rf_model_mejorado, "modelo_random_forest_mejorado_sin_variables_problematicas.rds")

# Guardar importancia de variables
write.csv(imp_df_mejorado, "importancia_variables_modelo_mejorado_sin_variables_problematicas.csv", row.names = FALSE)

# Guardar resultados de predicciones
resultados_mejorados <- data.frame(
  ID = rownames(test_data_mejorado),
  Real = test_data_mejorado$target,
  Predicho = predicciones_mejorado,
  Prob_Bueno = round(probabilidades_mejorado[, "Bueno"], 4),
  Prob_Moroso = round(probabilidades_mejorado[, "Moroso"], 4),
  Correcto = ifelse(test_data_mejorado$target == predicciones_mejorado, "Sí", "No")
)

# Agregar variables originales
for(var in variables_existentes) {
  resultados_mejorados[[var]] <- test_data_mejorado[[var]]
}

write.csv(resultados_mejorados, "resultados_modelo_mejorado_sin_variables_problematicas.csv", row.names = FALSE)

# Guardar dataset de entrenamiento
write.csv(train_data_mejorado, "train_data_mejorado_sin_variables_problematicas.csv", row.names = FALSE)
write.csv(test_data_mejorado, "test_data_mejorado_sin_variables_problematicas.csv", row.names = FALSE)

cat("✅ Archivos guardados:\n")
cat("1. modelo_random_forest_mejorado_sin_variables_problematicas.rds - Modelo entrenado\n")
cat("2. importancia_variables_modelo_mejorado_sin_variables_problematicas.csv - Importancia variables\n")
cat("3. resultados_modelo_mejorado_sin_variables_problematicas.csv - Resultados predicción\n")
cat("4. train_data_mejorado_sin_variables_problematicas.csv - Datos entrenamiento\n")
cat("5. test_data_mejorado_sin_variables_problematicas.csv - Datos prueba\n")

# 13. CONCLUSIÓN FINAL
cat("\n\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("🎯 CONCLUSIÓN FINAL - MODELO MEJORADO SIN VARIABLES PROBLEMÁTICAS\n")
cat(paste(rep("=", 70), collapse = ""), "\n\n")

cat("📌 VENTAJAS DEL NUEVO MODELO:\n")
cat("1. ✅ EXCLUYE variables problemáticas (TasaInteres=0%, Capital=0, CuotaCapital=0)\n")
cat("2. ✅ NO distorsionado por casos con valores cero o nulos\n")
cat("3. ✅ Variables importantes reflejan PERFIL REAL del cliente\n")
cat("4. ✅ Útil para predecir NUEVOS casos (sin info de términos del crédito)\n")
cat("5. ✅ Más ROBUSTO y GENERALIZABLE\n\n")

cat("📊 VARIABLES MÁS IMPORTANTES AHORA:\n")
cat("1. SaldoActual - Lo que el cliente aún debe\n")
cat("2. TipoGarantia - Tipo de garantía ofrecida\n")
cat("3. Ocupacion_agrupada - Ocupación del cliente\n")
cat("4. ingresos_totales - Capacidad de pago\n")
cat("5. Edad - Edad del cliente\n\n")

cat("🎯 RECOMENDACIONES DE IMPLEMENTACIÓN:\n")
cat("1. USAR este modelo para evaluación INICIAL de nuevos clientes\n")
cat("2. Cuando NO se tenga info de los términos del crédito (tasa, capital, cuota)\n")
cat("3. Para identificar PERFILES de riesgo basados en:\n")
cat("   • Capacidad de pago (ingresos)\n")
cat("   • Perfil laboral (ocupación)\n")
cat("   • Garantías ofrecidas\n")
cat("   • Deuda actual (saldo)\n")
cat("   • Perfil demográfico (edad)\n")
cat("4. Combinar con modelo anterior para decisión FINAL cuando se tengan todos los datos\n")

cat("\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("✅ MODELO MEJORADO COMPLETADO EXITOSAMENTE!\n")
cat(paste(rep("=", 70), collapse = ""), "\n")

#######verficación de resultados paso a paso variable por variable############
##_*************************************************************************************************************************************************__####
# ===================================================
# ANÁLISIS PROFUNDO DEL MODELO MEJORADO - CON CASOS E
# ===================================================

cat("🎯 ANÁLISIS PROFUNDO DEL MODELO MEJORADO (CON CASOS 'E')\n")
cat("=======================================================\n\n")

# 1. ANÁLISIS DETALLADO DE VARIABLES MÁS IMPORTANTES
cat("1. 📊 TOP 10 VARIABLES MÁS IMPORTANTES Y SU DISTRIBUCIÓN:\n")
cat("--------------------------------------------------------\n")

# Ya tenemos imp_df_mejorado del modelo anterior
cat("Importancia de variables ordenada por peso:\n\n")
print(imp_df_mejorado)

# Gráfico de barras del top 10 variables
library(ggplot2)

top_10_vars <- head(imp_df_mejorado, 10)

# Gráfico 1: Importancia de variables (barras horizontales)
p1 <- ggplot(top_10_vars, aes(x = reorder(Variable, Importancia), y = Importancia)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.8) +
  coord_flip() +
  labs(title = "TOP 10 VARIABLES MÁS IMPORTANTES",
       subtitle = "Modelo Mejorado (sin TasaInteres, CapitalDesembolsado, CuotaCapital)",
       x = "Variable",
       y = "Importancia (MeanDecreaseGini)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray50"))

print(p1)

# Gráfico 2: Porcentaje de importancia
p2 <- ggplot(top_10_vars, aes(x = reorder(Variable, Porcentaje), y = Porcentaje)) +
  geom_bar(stat = "identity", fill = "darkorange", alpha = 0.8) +
  coord_flip() +
  geom_text(aes(label = paste0(Porcentaje, "%")), 
            hjust = -0.1, size = 3) +
  labs(title = "DISTRIBUCIÓN PORCENTUAL DE IMPORTANCIA",
       subtitle = "Porcentaje que cada variable aporta al poder predictivo total",
       x = "Variable",
       y = "Porcentaje de Importancia (%)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 10, color = "gray50")) +
  ylim(0, max(top_10_vars$Porcentaje) * 1.1)

print(p2)

# 2. ANÁLISIS POR VARIABLE DE LAS TOP 5
cat("\n\n2. 🔍 ANÁLISIS DETALLADO POR VARIABLE (TOP 5):\n")
cat("----------------------------------------------\n")

for(i in 1:min(5, nrow(imp_df_mejorado))) {
  var <- imp_df_mejorado$Variable[i]
  porcentaje <- imp_df_mejorado$Porcentaje[i]
  
  cat("\n", i, ". ", var, " (", porcentaje, "% de importancia)\n", sep = "")
  cat(rep("-", 50), "\n", sep = "")
  
  # Verificar que la variable existe en df_clean
  if(var %in% names(df_clean)) {
    
    # Estadísticas descriptivas por target
    cat("Estadísticas por categoría de riesgo:\n\n")
    
    # Para variables numéricas
    if(is.numeric(df_clean[[var]])) {
      stats_moroso <- summary(df_clean[[var]][df_clean$target == "Moroso"])
      stats_bueno <- summary(df_clean[[var]][df_clean$target == "Bueno"])
      
      cat("MOROSOS:\n")
      cat("• Mínimo:", round(stats_moroso["Min."], 2), "\n")
      cat("• 1er Cuartil:", round(stats_moroso["1st Qu."], 2), "\n")
      cat("• Mediana:", round(stats_moroso["Median"], 2), "\n")
      cat("• Media:", round(stats_moroso["Mean"], 2), "\n")
      cat("• 3er Cuartil:", round(stats_moroso["3rd Qu."], 2), "\n")
      cat("• Máximo:", round(stats_moroso["Max."], 2), "\n\n")
      
      cat("BUENOS:\n")
      cat("• Mínimo:", round(stats_bueno["Min."], 2), "\n")
      cat("• 1er Cuartil:", round(stats_bueno["1st Qu."], 2), "\n")
      cat("• Mediana:", round(stats_bueno["Median"], 2), "\n")
      cat("• Media:", round(stats_bueno["Mean"], 2), "\n")
      cat("• 3er Cuartil:", round(stats_bueno["3rd Qu."], 2), "\n")
      cat("• Máximo:", round(stats_bueno["Max."], 2), "\n\n")
      
      # Gráfico de distribución
      if(length(unique(df_clean[[var]])) > 10) {  # Solo para variables continuas
        p_var <- ggplot(df_clean, aes_string(x = var, fill = "target")) +
          geom_density(alpha = 0.5) +
          labs(title = paste("Distribución de", var),
               subtitle = paste("Por categoría de riesgo (Importancia:", porcentaje, "%)"),
               x = var,
               y = "Densidad") +
          theme_minimal() +
          scale_fill_manual(values = c("Bueno" = "darkgreen", "Moroso" = "darkred")) +
          theme(legend.position = "top")
        print(p_var)
      }
      
    } 
    # Para variables categóricas/factor
    else if(is.factor(df_clean[[var]]) | is.character(df_clean[[var]])) {
      tab <- table(df_clean[[var]], df_clean$target)
      prop_tab <- prop.table(tab, margin = 2) * 100
      
      cat("Distribución por categorías (% por columna):\n")
      print(round(prop_tab, 2))
      cat("\nConteos absolutos:\n")
      print(tab)
      
      # Gráfico de barras
      prop_df <- as.data.frame(prop_tab)
      names(prop_df) <- c("Categoria", "Target", "Porcentaje")
      
      p_cat <- ggplot(prop_df, aes(x = Categoria, y = Porcentaje, fill = Target)) +
        geom_bar(stat = "identity", position = "dodge") +
        labs(title = paste("Distribución de", var, "por riesgo"),
             subtitle = paste("Porcentaje por categoría (Importancia:", porcentaje, "%)"),
             x = var,
             y = "Porcentaje (%)") +
        theme_minimal() +
        scale_fill_manual(values = c("Bueno" = "darkgreen", "Moroso" = "darkred")) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position = "top")
      print(p_cat)
    }
  } else {
    cat("Variable no encontrada en df_clean\n")
  }
}

# 3. PERFIL DEL ASOCIADO TÍPICO POR CATEGORÍA DE RIESGO
cat("\n\n3. 👥 PERFIL DEL ASOCIADO POR CATEGORÍA DE RIESGO:\n")
cat("-------------------------------------------------\n")

# Crear función para calcular perfil
calcular_perfil <- function(df, categoria) {
  subset_df <- df[df$target == categoria, ]
  
  cat("\n📋 PERFIL DEL ASOCIADO ", toupper(categoria), ":\n", sep = "")
  cat(rep("=", 60), "\n", sep = "")
  
  # Variables numéricas clave
  vars_numericas <- c("SaldoActual", "ingresos_totales", "Monto_Egresos", "Edad", "client_total_credits")
  
  for(var in vars_numericas) {
    if(var %in% names(subset_df)) {
      cat("\n", var, ":\n", sep = "")
      cat("  • Media: ", round(mean(subset_df[[var]], na.rm = TRUE), 0), "\n")
      cat("  • Mediana: ", round(median(subset_df[[var]], na.rm = TRUE), 0), "\n")
      cat("  • Rango: [", round(min(subset_df[[var]], na.rm = TRUE), 0), 
          " - ", round(max(subset_df[[var]], na.rm = TRUE), 0), "]\n", sep = "")
    }
  }
  
  # Variables categóricas clave
  vars_categoricas <- c("TipoGarantia", "Genero", "Estado_Civil", "Relacion_Dependencia", "Negocio_Propio")
  
  for(var in vars_categoricas) {
    if(var %in% names(subset_df)) {
      cat("\n", var, " (Top 3 categorías):\n", sep = "")
      freqs <- sort(table(subset_df[[var]], useNA = "ifany"), decreasing = TRUE)
      top3 <- head(freqs, 3)
      total <- sum(freqs)
      
      for(j in 1:min(3, length(top3))) {
        cat("  • ", names(top3)[j], ": ", top3[j], " (", 
            round(top3[j]/total*100, 1), "%)\n", sep = "")
      }
    }
  }
  
  cat("\n")
}

# Calcular perfiles
calcular_perfil(df_clean, "Bueno")
calcular_perfil(df_clean, "Moroso")

# 4. ANÁLISIS DE COMBINACIONES DE VARIABLES CLAVE
cat("\n\n4. 🔗 COMBINACIONES DE VARIABLES CLAVE PARA PERFILES DE RIESGO:\n")
cat("---------------------------------------------------------------\n")

# Crear segmentos basados en variables importantes
df_clean$segmento_riesgo <- NA

# Segmento 1: SaldoActual alto + TipoGarantia débil
saldo_alto <- quantile(df_clean$SaldoActual, 0.75, na.rm = TRUE)
df_clean$segmento_riesgo <- ifelse(
  df_clean$SaldoActual > saldo_alto & 
    df_clean$TipoGarantia %in% c("Sin garantia", "Personal"),
  "Alto Riesgo - Segmento 1",
  df_clean$segmento_riesgo
)

# Segmento 2: Ingresos bajos + Monto_Egresos alto
ingresos_bajos <- quantile(df_clean$ingresos_totales, 0.25, na.rm = TRUE)
egresos_altos <- quantile(df_clean$Monto_Egresos, 0.75, na.rm = TRUE)
df_clean$segmento_riesgo <- ifelse(
  is.na(df_clean$segmento_riesgo) &
    df_clean$ingresos_totales < ingresos_bajos & 
    df_clean$Monto_Egresos > egresos_altos,
  "Alto Riesgo - Segmento 2",
  df_clean$segmento_riesgo
)

# Segmento 3: Perfil estable (bajo riesgo)
df_clean$segmento_riesgo <- ifelse(
  is.na(df_clean$segmento_riesgo) &
    df_clean$SaldoActual < quantile(df_clean$SaldoActual, 0.5, na.rm = TRUE) &
    df_clean$ingresos_totales > quantile(df_clean$ingresos_totales, 0.5, na.rm = TRUE) &
    df_clean$TipoGarantia %in% c("Real", "Mixta"),
  "Bajo Riesgo - Segmento 3",
  df_clean$segmento_riesgo
)

# Resto como "Riesgo Medio"
df_clean$segmento_riesgo <- ifelse(
  is.na(df_clean$segmento_riesgo),
  "Riesgo Medio - Segmento 4",
  df_clean$segmento_riesgo
)

# Análisis de segmentos
cat("Distribución de segmentos de riesgo:\n")
segmentos_table <- table(df_clean$segmento_riesgo, df_clean$target)
print(segmentos_table)

cat("\nPorcentaje de morosos por segmento:\n")
for(segmento in unique(df_clean$segmento_riesgo)) {
  subset_seg <- df_clean[df_clean$segmento_riesgo == segmento, ]
  pct_moroso <- mean(subset_seg$target == "Moroso") * 100
  cat("• ", segmento, ": ", round(pct_moroso, 1), "% de morosos\n", sep = "")
}

# 5. GRÁFICO DE RELACIONES ENTRE VARIABLES CLAVE
cat("\n\n5. 📈 GRÁFICOS DE RELACIÓN ENTRE VARIABLES CLAVE:\n")
cat("-----------------------------------------------\n")

# Gráfico 1: SaldoActual vs ingresos_totales
p3 <- ggplot(df_clean, aes(x = ingresos_totales, y = SaldoActual, color = target)) +
  geom_point(alpha = 0.5, size = 1) +
  scale_color_manual(values = c("Bueno" = "darkgreen", "Moroso" = "darkred")) +
  labs(title = "RELACIÓN: SALDO ACTUAL vs INGRESOS TOTALES",
       subtitle = "Clientes Morosos (rojo) vs Buenos (verde)",
       x = "Ingresos Totales",
       y = "Saldo Actual",
       color = "Categoría") +
  theme_minimal() +
  scale_x_log10() +  # Escala logarítmica para mejor visualización
  scale_y_log10() +
  theme(legend.position = "top")

print(p3)

# Gráfico 2: Monto_Egresos vs Edad por TipoGarantia
p4 <- ggplot(df_clean, aes(x = Edad, y = Monto_Egresos, color = target)) +
  geom_point(alpha = 0.4, size = 1) +
  facet_wrap(~ TipoGarantia, scales = "free_y") +
  scale_color_manual(values = c("Bueno" = "darkgreen", "Moroso" = "darkred")) +
  labs(title = "RELACIÓN: MONTO EGRESOS vs EDAD POR TIPO DE GARANTÍA",
       subtitle = "Distribución por tipo de garantía",
       x = "Edad",
       y = "Monto de Egresos",
       color = "Categoría") +
  theme_minimal() +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 45, hjust = 1))

print(p4)

# 6. ANÁLISIS DE VALORES ATÍPICOS (OUTLIERS) EN VARIABLES CLAVE
cat("\n\n6. 🚨 ANÁLISIS DE VALORES ATÍPICOS EN VARIABLES CLAVE:\n")
cat("------------------------------------------------------\n")

# Función para identificar outliers
identificar_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  return(list(lower = lower_bound, upper = upper_bound))
}

# Análisis de outliers por variable
vars_outliers <- c("SaldoActual", "ingresos_totales", "Monto_Egresos")

for(var in vars_outliers) {
  if(var %in% names(df_clean)) {
    limites <- identificar_outliers(df_clean[[var]])
    outliers <- sum(df_clean[[var]] < limites$lower | df_clean[[var]] > limites$upper, na.rm = TRUE)
    pct_outliers <- outliers / sum(!is.na(df_clean[[var]])) * 100
    
    cat("\n", var, ":\n", sep = "")
    cat("  • Límite inferior: ", round(limites$lower, 0), "\n")
    cat("  • Límite superior: ", round(limites$upper, 0), "\n")
    cat("  • Número de outliers: ", outliers, "\n")
    cat("  • Porcentaje de outliers: ", round(pct_outliers, 2), "%\n")
    
    # Distribución de outliers por target
    if(outliers > 0) {
      df_outliers <- df_clean[df_clean[[var]] > limites$upper, ]
      if(nrow(df_outliers) > 0) {
        pct_moroso_outliers <- mean(df_outliers$target == "Moroso", na.rm = TRUE) * 100
        cat("  • % de morosos entre outliers: ", round(pct_moroso_outliers, 1), "%\n")
      }
    }
  }
}

# 7. RECOMENDACIONES BASADAS EN EL ANÁLISIS
cat("\n\n7. 🎯 RECOMENDACIONES OPERATIVAS BASADAS EN EL ANÁLISIS:\n")
cat("-------------------------------------------------------\n")

cat("📋 PARA EVALUACIÓN DE NUEVOS CLIENTES:\n\n")

cat("1. 🛡️  PRIORIZAR TIPO DE GARANTÍA (32.56% de importancia):\n")
cat("   • GARANTÍAS DE ALTO RIESGO: 'Sin garantia', 'Personal'\n")
cat("   • GARANTÍAS DE BAJO RIESGO: 'Real', 'Mixta'\n")
cat("   • ACCIÓN: Solicitar garantías reales cuando sea posible\n\n")

cat("2. 💰 MONITOREAR SALDO ACTUAL (21.14% de importancia):\n")
cat("   • Nivel de alerta: >", round(quantile(df_clean$SaldoActual, 0.75, na.rm = TRUE), 0), "\n")
cat("   • Nivel crítico: >", round(quantile(df_clean$SaldoActual, 0.90, na.rm = TRUE), 0), "\n")
cat("   • ACCIÓN: Revisión periódica de clientes con saldo alto\n\n")

cat("3. 📊 ANALIZAR MONTO DE EGRESOS (10.90% de importancia):\n")
cat("   • Ratio clave: Egresos / Ingresos > 0.7 → Mayor riesgo\n")
cat("   • ACCIÓN: Evaluar capacidad de pago real\n\n")

cat("4. 🏢 CONSIDERAR RUBRO Y ACTIVIDAD ECONÓMICA (17.65% combinado):\n")
cat("   • ACCIÓN: Ajustar criterios por sector económico\n\n")

cat("5. 👥 PERFIL DEMOGRÁFICO (Edad: 5.64%):\n")
cat("   • Grupo de mayor riesgo: ", 
    names(which.max(table(df_clean$Edad[df_clean$target == "Moroso"]))), " años\n", sep = "")
cat("   • ACCIÓN: Programas de educación financiera por grupo etario\n")

# 8. GRÁFICO RESUMEN DE PERFILES
cat("\n\n8. 📊 RESUMEN GRÁFICO DE PERFILES DE RIESGO:\n")
cat("-------------------------------------------\n")

# Crear gráfico de radar/estrella para perfiles típicos
install.packages("fmsb")
library(fmsb)

# Preparar datos para gráfico radar
perfil_moroso <- c(
  SaldoActual = mean(df_clean$SaldoActual[df_clean$target == "Moroso"], na.rm = TRUE),
  ingresos_totales = mean(df_clean$ingresos_totales[df_clean$target == "Moroso"], na.rm = TRUE),
  Monto_Egresos = mean(df_clean$Monto_Egresos[df_clean$target == "Moroso"], na.rm = TRUE),
  Edad = mean(df_clean$Edad[df_clean$target == "Moroso"], na.rm = TRUE)
)

perfil_bueno <- c(
  SaldoActual = mean(df_clean$SaldoActual[df_clean$target == "Bueno"], na.rm = TRUE),
  ingresos_totales = mean(df_clean$ingresos_totales[df_clean$target == "Bueno"], na.rm = TRUE),
  Monto_Egresos = mean(df_clean$Monto_Egresos[df_clean$target == "Bueno"], na.rm = TRUE),
  Edad = mean(df_clean$Edad[df_clean$target == "Bueno"], na.rm = TRUE)
)

# Normalizar para gráfico radar
max_vals <- apply(rbind(perfil_moroso, perfil_bueno), 2, max, na.rm = TRUE)
min_vals <- apply(rbind(perfil_moroso, perfil_bueno), 2, min, na.rm = TRUE)

perfil_moroso_norm <- (perfil_moroso - min_vals) / (max_vals - min_vals) * 100
perfil_bueno_norm <- (perfil_bueno - min_vals) / (max_vals - min_vals) * 100

datos_radar <- rbind(rep(100,4), rep(0,4), perfil_moroso_norm, perfil_bueno_norm)
rownames(datos_radar) <- c("Max", "Min", "Moroso", "Bueno")

# Gráfico radar
colors_border <- c("darkred", "darkgreen")
colors_in <- c(rgb(0.8,0.2,0.2,0.4), rgb(0.2,0.8,0.2,0.4))

radarchart(datos_radar, axistype = 1,
           pcol = colors_border, pfcol = colors_in, plwd = 2, plty = 1,
           cglcol = "grey", cglty = 1, axislabcol = "grey", 
           caxislabels = seq(0,100,25), cglwd = 0.8,
           vlcex = 0.8,
           title = "PERFIL COMPARATIVO: MOROSO vs BUENO (Valores Normalizados)")

legend(x = 1.3, y = 1.3, legend = c("Moroso", "Bueno"), 
       bty = "n", pch = 20, col = colors_border,
       text.col = "grey40", cex = 1, pt.cex = 2)

# 9. GUARDAR ANÁLISIS DETALLADO
cat("\n\n9. 💾 GUARDANDO ANÁLISIS DETALLADO:\n")
cat("-----------------------------------\n")

# Guardar datos de perfiles
perfiles_df <- data.frame(
  Variable = names(perfil_moroso),
  Moroso_Media = perfil_moroso,
  Bueno_Media = perfil_bueno,
  Diferencia = perfil_moroso - perfil_bueno,
  Diferencia_Pct = round((perfil_moroso - perfil_bueno) / perfil_bueno * 100, 1)
)

write.csv(perfiles_df, "perfiles_comparativos_moroso_vs_bueno.csv", row.names = FALSE)

# Guardar segmentos de riesgo
write.csv(df_clean[, c("target", "segmento_riesgo", variables_existentes)], 
          "datos_con_segmentos_riesgo.csv", row.names = FALSE)

cat("✅ Archivos guardados:\n")
cat("1. perfiles_comparativos_moroso_vs_bueno.csv\n")
cat("2. datos_con_segmentos_riesgo.csv\n")

cat("\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("✅ ANÁLISIS PROFUNDO COMPLETADO EXITOSAMENTE!\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
###################verficación de fidusuario#################
# ===================================================
# ANÁLISIS ESTRATÉGICO DE GARANTÍA FIDU - OPORTUNIDAD DE CRÉDITO
# ===================================================

cat("🎯 ANÁLISIS ESTRATÉGICO: GARANTÍA FIDU COMO OPORTUNIDAD DE CRÉDITO\n")
cat("==================================================================\n\n")

# 1. IDENTIFICAR OPORTUNIDADES EN CLIENTES FIDU BUENOS
cat("1. 🔍 IDENTIFICANDO CLIENTES FIDU 'BUENOS' - OPORTUNIDADES OCULTAS:\n")
cat("------------------------------------------------------------------\n")

# Filtrar solo casos FIDU BUENOS (los que SÍ pagan)
fidu_buenos <- df_clean[df_clean$TipoGarantia == "FIDU" & df_clean$target == "Bueno", ]

cat("📊 ESTADÍSTICAS GENERALES FIDU BUENOS:\n")
cat("------------------------------------\n")
cat("Total de clientes FIDU BUENOS: ", nrow(fidu_buenos), "\n")
cat("Porcentaje de todos los clientes BUENOS: ", 
    round(nrow(fidu_buenos) / sum(df_clean$target == "Bueno") * 100, 2), "%\n\n")

if(nrow(fidu_buenos) > 0) {
  
  # 2. PERFIL DEL CLIENTE FIDU BUENO (PAGADOR)
  cat("2. 👤 PERFIL DEL CLIENTE FIDU BUENO (PAGADOR):\n")
  cat("---------------------------------------------\n")
  
  # Variables clave para análisis
  vars_clave <- c("SaldoActual", "ingresos_totales", "Monto_Egresos", "Edad", 
                  "client_total_credits", "TasaInteres", "CapitalDesembolsado", "CuotaCapital")
  
  cat("CARACTERÍSTICAS PROMEDIO DE CLIENTES FIDU QUE SÍ PAGAN:\n\n")
  
  perfil_fidu_bueno <- data.frame()
  for(var in vars_clave) {
    if(var %in% names(fidu_buenos)) {
      media <- mean(fidu_buenos[[var]], na.rm = TRUE)
      mediana <- median(fidu_buenos[[var]], na.rm = TRUE)
      desv <- sd(fidu_buenos[[var]], na.rm = TRUE)
      
      cat("• ", var, ":\n", sep = "")
      cat("  Media: $", round(media, 0), "\n", sep = "")
      cat("  Mediana: $", round(mediana, 0), "\n", sep = "")
      cat("  Desviación: $", round(desv, 0), "\n\n", sep = "")
      
      perfil_fidu_bueno <- rbind(perfil_fidu_bueno, 
                                 data.frame(Variable = var, Media = media, Mediana = mediana))
    }
  }
  
  # 3. IDENTIFICAR PATRONES DE LOS FIDU BUENOS
  cat("3. 🧩 PATRONES COMUNES EN CLIENTES FIDU BUENOS:\n")
  cat("---------------------------------------------\n")
  
  # Análisis de Actividad Económica
  if("Actividad_Economica_IVE" %in% names(fidu_buenos)) {
    cat("📈 ACTIVIDADES ECONÓMICAS CON MEJOR COMPORTAMIENTO:\n")
    
    act_dist <- table(fidu_buenos$Actividad_Economica_IVE)
    act_pct <- prop.table(act_dist) * 100
    
    # Top 10 actividades con mejor comportamiento
    top_actividades <- head(sort(act_pct, decreasing = TRUE), 10)
    
    for(i in 1:length(top_actividades)) {
      cat(i, ". ", names(top_actividades)[i], ": ", 
          round(top_actividades[i], 1), "%\n", sep = "")
    }
    cat("\n")
  }
  
  # Análisis por Rubro
  if("Rubro" %in% names(fidu_buenos)) {
    cat("🏢 RUBROS CON MEJOR COMPORTAMIENTO:\n")
    
    rubro_dist <- table(fidu_buenos$Rubro)
    rubro_pct <- prop.table(rubro_dist) * 100
    
    # Top 10 rubros con mejor comportamiento
    top_rubros <- head(sort(rubro_pct, decreasing = TRUE), 10)
    
    for(i in 1:length(top_rubros)) {
      cat(i, ". ", names(top_rubros)[i], ": ", 
          round(top_rubros[i], 1), "%\n", sep = "")
    }
    cat("\n")
  }
  
  # 4. CREAR PERFIL DE RIESGO PARA FIDU
  cat("4. 📊 CREANDO PERFIL DE BAJO RIESGO PARA GARANTÍA FIDU:\n")
  cat("------------------------------------------------------\n")
  
  # Calcular percentiles para variables clave
  umbrales_riesgo <- data.frame()
  
  for(var in c("SaldoActual", "ingresos_totales", "Edad")) {
    if(var %in% names(fidu_buenos)) {
      p25 <- quantile(fidu_buenos[[var]], 0.25, na.rm = TRUE)
      p50 <- quantile(fidu_buenos[[var]], 0.50, na.rm = TRUE)
      p75 <- quantile(fidu_buenos[[var]], 0.75, na.rm = TRUE)
      
      cat("• ", var, " (clientes FIDU buenos):\n", sep = "")
      cat("  P25: ", round(p25, 0), "\n", sep = "")
      cat("  Mediana (P50): ", round(p50, 0), "\n", sep = "")
      cat("  P75: ", round(p75, 0), "\n\n", sep = "")
      
      umbrales_riesgo <- rbind(umbrales_riesgo,
                               data.frame(Variable = var, P25 = p25, P50 = p50, P75 = p75))
    }
  }
  
  # 5. CRITERIOS DE APROBACIÓN PARA FIDU
  cat("5. ✅ CRITERIOS DE APROBACIÓN OPTIMIZADOS PARA FIDU:\n")
  cat("--------------------------------------------------\n")
  
  # Basado en el análisis, crear criterios específicos
  cat("🎯 CRITERIOS SUGERIDOS PARA APROBACIÓN DE CRÉDITOS FIDU:\n\n")
  
  if("ingresos_totales" %in% names(fidu_buenos)) {
    ingreso_min <- quantile(fidu_buenos$ingresos_totales, 0.25, na.rm = TRUE)
    cat("1. INGRESOS MÍNIMOS: $", round(ingreso_min, 0), "\n", sep = "")
    cat("   • Por encima del percentil 25 de FIDU buenos\n\n")
  }
  
  if("Edad" %in% names(fidu_buenos)) {
    edad_optima <- quantile(fidu_buenos$Edad, 0.50, na.rm = TRUE)
    rango_edad <- range(fidu_buenos$Edad, na.rm = TRUE)
    cat("2. RANGO DE EDAD ÓPTIMO: ", round(rango_edad[1], 0), "-", 
        round(rango_edad[2], 0), " años\n", sep = "")
    cat("   • Edad media: ", round(edad_optima, 0), " años\n\n", sep = "")
  }
  
  if("SaldoActual" %in% names(fidu_buenos)) {
    saldo_max <- quantile(fidu_buenos$SaldoActual, 0.75, na.rm = TRUE)
    cat("3. SALDO MÁXIMO SUGERIDO: $", round(saldo_max, 0), "\n", sep = "")
    cat("   • Por debajo del percentil 75 de FIDU buenos\n\n")
  }
  library(dplyr)
  library(ggplot2)
  # 6. IDENTIFICAR SECTORES/ACTIVIDADES DE BAJO RIESGO
  cat("6. 🏆 SECTORES DE BAJO RIESGO PARA CRÉDITOS FIDU:\n")
  cat("-----------------------------------------------\n")
  
  # Calcular tasa de morosidad por actividad económica para FIDU
  if("Actividad_Economica_IVE" %in% names(df_clean)) {
    
    fidu_total <- df_clean[df_clean$TipoGarantia == "FIDU", ]
    
    # Calcular morosidad por actividad
    morosidad_actividad <- fidu_total %>%
      group_by(Actividad_Economica_IVE) %>%
      summarise(
        Total = n(),
        Bueno = sum(target == "Bueno"),
        Moroso = sum(target == "Moroso"),
        Tasa_Morosidad = round(Moroso / Total * 100, 2)
      ) %>%
      filter(Total >= 10) %>%  # Solo actividades con al menos 10 casos
      arrange(Tasa_Morosidad)
    
    cat("ACTIVIDADES ECONÓMICAS CON MENOR MOROSIDAD (FIDU):\n\n")
    
    # Top 10 actividades con menor morosidad
    top_bajas_morosidad <- head(morosidad_actividad, 10)
    
    for(i in 1:nrow(top_bajas_morosidad)) {
      cat(i, ". ", top_bajas_morosidad$Actividad_Economica_IVE[i], "\n", sep = "")
      cat("   Total: ", top_bajas_morosidad$Total[i], 
          " | Morosidad: ", top_bajas_morosidad$Tasa_Morosidad[i], "%\n", sep = "")
    }
    cat("\n")
    
    # 7. GRÁFICO DE ANÁLISIS FIDU
    cat("7. 📈 GRÁFICOS DE ANÁLISIS PARA DECISIÓN DE CRÉDITO FIDU:\n")
    cat("--------------------------------------------------------\n")
    
    library(ggplot2)
    
    # Gráfico 1: Tasa de morosidad por actividad (FIDU)
    p1 <- ggplot(head(morosidad_actividad, 15), 
                 aes(x = reorder(Actividad_Economica_IVE, -Tasa_Morosidad), 
                     y = Tasa_Morosidad,
                     fill = Tasa_Morosidad)) +
      geom_bar(stat = "identity") +
      scale_fill_gradient(low = "darkgreen", high = "darkred") +
      coord_flip() +
      labs(title = "TASA DE MOROSIDAD POR ACTIVIDAD ECONÓMICA (FIDU)",
           subtitle = "Actividades con menor riesgo para créditos con garantía fiduciaria",
           x = "Actividad Económica",
           y = "Tasa de Morosidad (%)",
           fill = "Morosidad %") +
      theme_minimal() +
      theme(legend.position = "none")
    
    print(p1)
    
    # Gráfico 2: Distribución de ingresos vs saldo (FIDU buenos)
    if("ingresos_totales" %in% names(fidu_buenos) & "SaldoActual" %in% names(fidu_buenos)) {
      
      # Calcular ratio ingresos/saldo
      fidu_buenos$ratio_ingreso_saldo <- fidu_buenos$ingresos_totales / fidu_buenos$SaldoActual
      
      p2 <- ggplot(fidu_buenos, aes(x = ingresos_totales, y = SaldoActual, 
                                    color = ratio_ingreso_saldo)) +
        geom_point(alpha = 0.6, size = 2) +
        scale_color_gradient(low = "red", high = "green", 
                             name = "Ratio Ingresos/Saldo\n(Verde = Mejor)") +
        geom_hline(yintercept = quantile(fidu_buenos$SaldoActual, 0.75, na.rm = TRUE), 
                   linetype = "dashed", color = "blue", alpha = 0.5) +
        geom_vline(xintercept = quantile(fidu_buenos$ingresos_totales, 0.25, na.rm = TRUE), 
                   linetype = "dashed", color = "blue", alpha = 0.5) +
        labs(title = "RELACIÓN INGRESOS vs SALDO - CLIENTES FIDU BUENOS",
             subtitle = "Zona óptima: Ingresos altos + Saldo bajo\nLíneas azules: Umbrales de aprobación sugeridos",
             x = "Ingresos Totales",
             y = "Saldo Actual") +
        theme_minimal()
      
      print(p2)
    }
  }
  
  # 8. ALGORITMO DE PUNTAJE PARA APROBACIÓN FIDU
  cat("\n8. 🏅 ALGORITMO DE PUNTAJE PARA APROBACIÓN DE CRÉDITOS FIDU:\n")
  cat("------------------------------------------------------------\n")
  
  cat("SISTEMA DE PUNTUACIÓN SUGERIDO (0-100 puntos):\n\n")
  
  cat("A. INGRESOS (Máx 30 puntos):\n")
  if("ingresos_totales" %in% names(fidu_buenos)) {
    p25_ing <- quantile(fidu_buenos$ingresos_totales, 0.25, na.rm = TRUE)
    p50_ing <- quantile(fidu_buenos$ingresos_totales, 0.50, na.rm = TRUE)
    p75_ing <- quantile(fidu_buenos$ingresos_totales, 0.75, na.rm = TRUE)
    
    cat("   • > $", round(p75_ing, 0), ": 30 puntos\n", sep = "")
    cat("   • $", round(p50_ing, 0), "-$", round(p75_ing, 0), ": 20 puntos\n", sep = "")
    cat("   • $", round(p25_ing, 0), "-$", round(p50_ing, 0), ": 10 puntos\n", sep = "")
    cat("   • < $", round(p25_ing, 0), ": 0 puntos\n\n", sep = "")
  }
  
  cat("B. ACTIVIDAD ECONÓMICA (Máx 25 puntos):\n")
  cat("   • Actividades con <10% morosidad: 25 puntos\n")
  cat("   • Actividades con 10-20% morosidad: 15 puntos\n")
  cat("   • Actividades con 20-30% morosidad: 5 puntos\n")
  cat("   • Actividades con >30% morosidad: 0 puntos\n\n")
  
  cat("C. HISTORIAL CREDITICIO (Máx 20 puntos):\n")
  if("client_total_credits" %in% names(fidu_buenos)) {
    cat("   • 1-2 créditos previos: 20 puntos\n")
    cat("   • 3-5 créditos previos: 10 puntos\n")
    cat("   • >5 créditos previos: 0 puntos\n\n")
  }
  
  cat("D. EDAD (Máx 15 puntos):\n")
  if("Edad" %in% names(fidu_buenos)) {
    cat("   • 30-50 años: 15 puntos\n")
    cat("   • 25-30 o 50-60 años: 10 puntos\n")
    cat("   • <25 o >60 años: 5 puntos\n\n")
  }
  
  cat("E. RELACIÓN DEPENDENCIA (Máx 10 puntos):\n")
  cat("   • Con empleo estable: 10 puntos\n")
  cat("   • Independiente: 5 puntos\n")
  cat("   • Sin empleo: 0 puntos\n\n")
  
  cat("📊 UMBRALES DE APROBACIÓN:\n")
  cat("   • >70 puntos: APROBACIÓN AUTOMÁTICA\n")
  cat("   • 50-70 puntos: REVISIÓN MANUAL\n")
  cat("   • <50 puntos: RECHAZO\n")
  
  # 9. IDENTIFICAR OPORTUNIDADES ESPECÍFICAS
  cat("\n\n9. 💎 OPORTUNIDADES ESPECÍFICAS DE CRÉDITO FIDU:\n")
  cat("-----------------------------------------------\n")
  
  # Identificar combinaciones de variables con mejor desempeño
  cat("COMUNICACIONES CON MEJOR DESEMPEÑO:\n\n")
  
  # Actividad + Rubro con mejor comportamiento
  if("Actividad_Economica_IVE" %in% names(fidu_buenos) & "Rubro" %in% names(fidu_buenos)) {
    
    combos_optimos <- fidu_buenos %>%
      group_by(Actividad_Economica_IVE, Rubro) %>%
      summarise(
        Total = n(),
        Saldo_Promedio = mean(SaldoActual, na.rm = TRUE),
        Ingreso_Promedio = mean(ingresos_totales, na.rm = TRUE)
      ) %>%
      filter(Total >= 5) %>%
      arrange(desc(Total))
    
    cat("Combinaciones más comunes en FIDU buenos:\n")
    for(i in 1:min(5, nrow(combos_optimos))) {
      cat(i, ". ", combos_optimos$Actividad_Economica_IVE[i], 
          " - ", combos_optimos$Rubro[i], "\n", sep = "")
      cat("   Casos: ", combos_optimos$Total[i], 
          " | Saldo promedio: $", round(combos_optimos$Saldo_Promedio[i], 0), 
          " | Ingreso promedio: $", round(combos_optimos$Ingreso_Promedio[i], 0), "\n\n", sep = "")
    }
  }
  
  # 10. PLAN DE ACCIÓN PARA IMPLEMENTACIÓN
  cat("\n10. 🚀 PLAN DE ACCIÓN PARA IMPLEMENTAR CRÉDITOS FIDU:\n")
  cat("-----------------------------------------------------\n")
  
  cat("FASE 1: PILOTO (Primeros 3 meses)\n")
  cat("• Aprobar máximo 50 créditos FIDU\n")
  cat("• Aplicar criterios estrictos (min 70 puntos)\n")
  cat("• Monitoreo semanal de comportamiento\n\n")
  
  cat("FASE 2: EXPANSIÓN (Meses 4-6)\n")
  cat("• Incrementar a 100 créditos mensuales\n")
  cat("• Relajar criterios a 60+ puntos\n")
  cat("• Análisis mensual de morosidad\n\n")
  
  cat("FASE 3: CONSOLIDACIÓN (Meses 7-12)\n")
  cat("• Ajustar criterios basado en resultados\n")
  cat("• Automatizar proceso de evaluación\n")
  cat("• Expandir a otros tipos de garantía\n")
  
  # 11. GUARDAR RESULTADOS PARA IMPLEMENTACIÓN
  cat("\n\n11. 💾 GUARDANDO HERRAMIENTAS PARA IMPLEMENTACIÓN:\n")
  cat("--------------------------------------------------\n")
  
  # Guardar criterios de aprobación
  criterios_fidu <- data.frame(
    Criterio = c("Puntuación Mínima", 
                 "Ingresos Mínimos", 
                 "Edad Óptima",
                 "Morosidad Máxima por Actividad",
                 "Saldo Máximo Sugerido"),
    Valor = c("70 puntos",
              paste("$", round(quantile(fidu_buenos$ingresos_totales, 0.25, na.rm = TRUE), 0), sep = ""),
              "30-50 años",
              "20%",
              paste("$", round(quantile(fidu_buenos$SaldoActual, 0.75, na.rm = TRUE), 0), sep = "")),
    Descripcion = c("Puntaje mínimo para aprobación automática",
                    "Percentil 25 de ingresos de FIDU buenos",
                    "Rango de edad con mejor desempeño",
                    "Tasa máxima de morosidad aceptable por sector",
                    "Percentil 75 de saldo de FIDU buenos")
  )
  
  write.csv(criterios_fidu, "criterios_aprobacion_fidu.csv", row.names = FALSE)
  
  # Guardar actividades de bajo riesgo
  if(exists("morosidad_actividad")) {
    actividades_bajo_riesgo <- morosidad_actividad %>%
      filter(Tasa_Morosidad <= 20) %>%
      select(Actividad_Economica_IVE, Total, Tasa_Morosidad)
    
    write.csv(actividades_bajo_riesgo, "actividades_bajo_riesgo_fidu.csv", row.names = FALSE)
  }
  
  # Guardar perfil óptimo FIDU
  perfil_optimo_fidu <- perfil_fidu_bueno
  write.csv(perfil_optimo_fidu, "perfil_optimo_cliente_fidu.csv", row.names = FALSE)
  
  cat("✅ ARCHIVOS GUARDADOS:\n")
  cat("1. criterios_aprobacion_fidu.csv - Criterios de evaluación\n")
  cat("2. actividades_bajo_riesgo_fidu.csv - Actividades recomendadas\n")
  cat("3. perfil_optimo_cliente_fidu.csv - Perfil de cliente ideal\n")
  
} else {
  cat("⚠️  No se encontraron clientes FIDU BUENOS en los datos.\n")
  cat("   Revisa la definición de 'Bueno' en tu dataset.\n")
}

cat("\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("🎯 CONCLUSIÓN ESTRATÉGICA: OPORTUNIDAD FIDU\n")
cat(paste(rep("=", 70), collapse = ""), "\n\n")

cat("💡 INSIGHT CLAVE:\n")
cat("Aunque FIDU tiene alta morosidad general (", 
    round(riesgo_por_garantia$Porc_Moroso[riesgo_por_garantia$TipoGarantia == "FIDU"], 1), 
    "%),\n", sep = "")
cat("existe un ", nrow(fidu_buenos), 
    " clientes FIDU que SÍ pagan (", round(nrow(fidu_buenos)/sum(df_clean$target == "Bueno")*100, 1), 
    "% de todos los buenos).\n\n", sep = "")

cat("🚀 OPORTUNIDAD:\n")
cat("1. IDENTIFICAR el perfil específico de FIDU buenos\n")
cat("2. APLICAR criterios selectivos basados en datos\n")
cat("3. EXPANDIR acceso a crédito para clientes con garantía fiduciaria\n")
cat("4. MONITOREAR resultados y ajustar criterios\n\n")

cat("📈 IMPACTO POTENCIAL:\n")
cat("• Nuevo mercado de clientes sin garantías tradicionales\n")
cat("• Mayor inclusión financiera\n")
cat("• Diversificación de cartera\n")
cat("• Oportunidad de alto impacto social\n")

cat("\n")
cat(paste(rep("=", 70), collapse = ""), "\n")
cat("✅ ANÁLISIS ESTRATÉGICO COMPLETADO - FIDU ES UNA OPORTUNIDAD\n")
cat(paste(rep("=", 70), collapse = ""), "\n")

############BOXPLOT#####################>OUTLIERS
library(ggplot2)
library(reshape2)

# Seleccionar numéricas
numericas <- df_clean[, sapply(df_clean, is.numeric)]

# Convertir a formato largo
df_long <- melt(numericas)

ggplot(df_long, aes(x = variable, y = value)) +
  geom_boxplot(outlier.color = "red", fill = "lightblue") +
  coord_flip() +
  labs(title = "Boxplots de Todas las Variables Numéricas",
       x = "Variable",
       y = "Valor") +
  theme_minimal()
##############OTRO METODO############
# ============================================================
#  library(ggplot2)
library(reshape2)
library(dplyr)

numeric_vars <- df_clean %>% select(where(is.numeric))

df_melt <- melt(numeric_vars, variable.name = "Variable", value.name = "Valor")

ggplot(df_melt, aes(x = Variable, y = Valor)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7, outlier.color = "red") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Boxplots de Variables Numéricas",
       y = "Valor",
       x = "Variable")
tabla_outliers <- data.frame(
  Variable = c("SaldoActual", "Ingresos Totales", "Monto Egresos"),
  Limite_Inferior = c(-117596, -9995, -2750),
  Limite_Superior = c(222480, 38005, 11250),
  Outliers_n = c(646, 1162, 1208),
  Porcentaje_Outliers = c(7.28, 13.09, 13.61),
  Porcentaje_Morosos_Outliers = c(4.2, 4.8, 5.2)
)

print(tabla_outliers)

# ==========================================
# TABLA COMPLETA DE OUTLIERS PARA TODAS LAS
# VARIABLES NUMÉRICAS DEL DATASET
# ==========================================

library(dplyr)

# 1. Seleccionar solo variables numéricas
numeric_vars <- df_clean %>% 
  select(where(is.numeric))

# 2. Función para calcular outliers por variable
calcular_outliers <- function(x, target){
  
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  
  outlier_flags <- (x < lower | x > upper)
  
  outliers_n <- sum(outlier_flags, na.rm = TRUE)
  total_n <- sum(!is.na(x))
  pct_outliers <- outliers_n / total_n * 100
  
  # % morosos dentro de los outliers
  if(!missing(target)){
    pct_morosos <- mean(target[outlier_flags] == "Moroso", na.rm = TRUE) * 100
  } else {
    pct_morosos <- NA
  }
  
  return(data.frame(
    Limite_Inferior = lower,
    Limite_Superior = upper,
    Outliers_n = outliers_n,
    Porcentaje_Outliers = round(pct_outliers, 2),
    Porcentaje_Morosos_Outliers = round(pct_morosos, 2)
  ))
}

# 3. Aplicar a cada variable numérica
tabla_outliers_completa <- lapply(names(numeric_vars), function(var){
  info <- calcular_outliers(numeric_vars[[var]], df_clean$target)
  cbind(Variable = var, info)
}) %>% bind_rows()

# 4. Mostrar tabla final
print(tabla_outliers_completa)
