
# ==========================================
# PRACTICA CALIFICADA 4
# SISTEMATIZACION Y METODOS ESTADISTICOS
# ==========================================

# 1. IMPORTAR LOS DATOS
datos <- read.csv(
  "datos/practica.csv",
  na.strings = c("", "NA")
)

# 2. VERIFICAR LOS DATOS
stopifnot(
  all(c("id", "horas", "puntaje") %in% names(datos)),
  !anyDuplicated(datos$id),
  all(datos$horas >= 0, na.rm = TRUE),
  all(datos$puntaje >= 0 & datos$puntaje <= 20, na.rm = TRUE)
)

cat("Registros recibidos:", nrow(datos), "\n")

# 3. IDENTIFICAR DATOS COMPLETOS
datos_completos <- datos[complete.cases(datos[, c("horas", "puntaje")]), ]

cat("Registros analizados:", nrow(datos_completos), "\n")
cat("Registros excluidos:", nrow(datos) - nrow(datos_completos), "\n")

# 4. ESTADISTICA DESCRIPTIVA
media_horas <- mean(datos_completos$horas)
sd_horas <- sd(datos_completos$horas)

media_puntaje <- mean(datos_completos$puntaje)
sd_puntaje <- sd(datos_completos$puntaje)

resumen <- data.frame(
  variable = c("horas", "puntaje"),
  n = nrow(datos_completos),
  media = c(media_horas, media_puntaje),
  desviacion_estandar = c(sd_horas, sd_puntaje)
)

# 5. GRAFICO DE DISPERSION
if (!dir.exists("resultados")) {
  dir.create("resultados")
}

png("resultados/dispersion.png",
    width = 900, height = 650)

plot(
  datos_completos$horas,
  datos_completos$puntaje,
  main = "Horas de practica y puntaje",
  xlab = "Horas semanales de practica con R",
  ylab = "Puntaje de estadistica",
  pch = 19,
  col = "blue"
)

abline(
  lm(puntaje ~ horas, data = datos_completos),
  col = "red",
  lwd = 2
)

dev.off()

# 6. CORRELACION DE PEARSON
prueba <- cor.test(
  datos_completos$horas,
  datos_completos$puntaje,
  method = "pearson",
  alternative = "two.sided",
  conf.level = 0.95
)

# 7. GUARDAR RESULTADOS
write.csv(
  resumen,
  "resultados/resumen.csv",
  row.names = FALSE
)

resultado_texto <- capture.output(prueba)

writeLines(
  resultado_texto,
  "resultados/correlacion.txt"
)

writeLines(
  capture.output(sessionInfo()),
  "resultados/sesion.txt"
)

# 8. MOSTRAR RESULTADOS
print(resumen)
print(prueba)

cat("\nANALISIS FINALIZADO CORRECTAMENTE\n")
