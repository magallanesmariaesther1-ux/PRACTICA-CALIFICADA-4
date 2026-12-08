# PRACTICA CALIFICADA 4
# Analisis de datos

# 1. Importar los datos
datos <- read.csv("datos/practica.csv", na.strings = "NA")

# 2. Revisar los datos
print(datos)
str(datos)
summary(datos)

# 3. Verificar los registros
cat("Registros recibidos:", nrow(datos), "\n")

# 4. Identificar datos completos
datos_completos <- na.omit(datos)

cat("Registros analizados:", nrow(datos_completos), "\n")
cat("Registros excluidos:", nrow(datos) - nrow(datos_completos), "\n")

# 5. Calcular promedios
promedio_horas <- mean(datos_completos$horas)
promedio_puntaje <- mean(datos_completos$puntaje)

# 6. Calcular desviacion estandar
desviacion_horas <- sd(datos_completos$horas)
desviacion_puntaje <- sd(datos_completos$puntaje)

cat("Promedio de horas:", promedio_horas, "\n")
cat("Promedio de puntaje:", promedio_puntaje, "\n")
cat("Desviacion de horas:", desviacion_horas, "\n")
cat("Desviacion de puntaje:", desviacion_puntaje, "\n")

# 7. Crear grafico de dispersion
plot(datos_completos$horas,
     datos_completos$puntaje,
     main = "Horas de estudio y puntaje",
     xlab = "Horas de estudio",
     ylab = "Puntaje",
     pch = 19)

# 8. Correlacion de Pearson
correlacion <- cor.test(datos_completos$horas,
                        datos_completos$puntaje,
                        method = "pearson")

print(correlacion)

# 9. Crear carpeta de resultados
dir.create("resultados", showWarnings = FALSE)

# 10. Guardar resumen estadistico
resumen <- data.frame(
  variable = c("Horas de estudio", "Puntaje"),
  promedio = c(promedio_horas, promedio_puntaje),
  desviacion_estandar = c(desviacion_horas, desviacion_puntaje)
)

write.csv(resumen, "resultados/resumen.csv", row.names = FALSE)

# 11. Guardar grafico
png("resultados/dispersion.png")
plot(datos_completos$horas,
     datos_completos$puntaje,
     main = "Horas de estudio y puntaje",
     xlab = "Horas de estudio",
     ylab = "Puntaje",
     pch = 19)
dev.off()

# 12. Guardar correlacion
capture.output(correlacion,
               file = "resultados/correlacion.txt")

# 13. Guardar informacion de la sesion
capture.output(sessionInfo(),
               file = "resultados/sesion.txt")

cat("Todos los resultados se guardaron correctamente.")
# Interpretacion de la correlacion
 valor_r <- unname(correlacion$estimate)
 valor_p <- correlacion$p.value
 interpretacion <- if (valor_p < 0.05 && valor_r > 0) {
   "Existe una relacion positiva y significativa entre las horas de estudio y el puntaje."
 } else {
   "No se encontro una relacion positiva estadisticamente significativa."
 }
 writeLines(c("INTERPRETACION DE LA CORRELACION", interpretacion), "resultados/interpretacion.txt")
