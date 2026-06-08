# ==========================================
# DEFINIR RUTA DEL ARCHIVO

ruta <- "~/Desktop/unir/numeros.txt"

# ==========================================
# FUNCIÓN PARA LEER EL ARCHIVO

leer_numeros <- function(nombre_fichero) {
  
  # Verificar si el archivo existe
  if (!file.exists(nombre_fichero)) {
    stop("Error: El archivo no existe en la ruta indicada.")
  }
  
  # Leer los números (uno por línea)
  numeros <- scan(nombre_fichero, quiet = TRUE)
  
  return(numeros)
}

# ==========================================
# FUNCIÓN PARA CALCULAR ESTADÍSTICOS

calcular_estadisticos <- function(numeros) {
  
  media <- mean(numeros)
  mediana <- median(numeros)
  desviacion <- sd(numeros)
  
  return(list(media = media,
              mediana = mediana,
              desviacion = desviacion))
}

# ==========================================
# PROGRAMA PRINCIPAL
# ==========================================

# 1. Leer datos
numeros <- leer_numeros(ruta)

# 2. Calcular estadísticos
stats <- calcular_estadisticos(numeros)

# 3. Comprobar variabilidad
if (stats$desviacion > 10) {
  mensaje_variabilidad <- "Alta variabilidad en los datos"
  print(mensaje_variabilidad)
} else {
  mensaje_variabilidad <- "Variabilidad normal"
}

# 4. Calcular cuadrados con sapply()
cuadrados <- sapply(numeros, function(x) x^2)

# ==========================================
# ESCRIBIR RESULTADOS


# Ruta de salida (MISMA carpeta)
ruta_salida <- "~/Desktop/unir/resultados.txt"

fileConn <- file(ruta_salida, open = "wt")

writeLines("RESULTADOS DEL ANÁLISIS", fileConn)
writeLines("", fileConn)

writeLines(paste("Media:", round(stats$media, 2)), fileConn)
writeLines(paste("Mediana:", stats$mediana), fileConn)
writeLines(paste("Desviación estándar:", round(stats$desviacion, 2)), fileConn)
writeLines(mensaje_variabilidad, fileConn)

writeLines("", fileConn)

writeLines("Números al cuadrado:", fileConn)
writeLines(paste(cuadrados, collapse = ", "), fileConn)
writeLines("", fileConn)
writeLines("A partir del archivo de entrada con números enteros, se han calculado correctamente la media, mediana y desviación estándar utilizando funciones vectorizadas de R. Además, se ha evaluado la variabilidad de los datos mediante una estructura condicional y se ha identificado el nivel de dispersión. Por último, se ha aplicado la función sapply() para calcular de forma eficiente el cuadrado de cada valor del vector, generando así los resultados mostrados en este archivo", fileConn)

close(fileConn)

print("Proceso completado. Archivo resultados.txt generado en la carpeta unir.")
``