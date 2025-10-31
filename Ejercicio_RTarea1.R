dir <- "C:\\Users\\Lorena\\R_proyectos"
setwd(dir)
# Matriz de datos da3240, del Bar?metro de octubre de 2009
anchos <- c(-9, 2, 2, -25, 1, -2, 1, -147, 1, 2)
nvar <- c('ccaa', 'prov', 'siteco', 'sitpol', 'sexo', 'edad')
d3240 <- read.fwf('DA3240', widths=anchos, col.names=nvar)
d3240[1:20,]; head(d3240) # La instrucci?n head saca por pantalla las primeras filas de la hoja de datos
names(d3240)
#---------------------------------------------------
# CONVERSI?N DE VARIABLES NUM?RICAS EN FACTORES
#---------------------------------------------------
b <- d3240
# Conversion de las variables en factores con bucle for
# (convertimos todas las variables excepto 'edad', que es la sexta y ?ltima)
for (i in 1:5) b[ , i] <- as.factor(b[ , i])
levels(b$siteco)
#---------------------------------------------
# MEDIDAS DE POSICI?N, DISPERSI?N Y FORMA
#---------------------------------------------
ed <- b$edad
ed <- ed[ed < 99]

#-------------------------------------------------------------------
# IMPORTACI?N DE DATOS DESDE FICHEROS DE SPSS (Ficheros .sav)
#-------------------------------------------------------------------
library(foreign)
# Si queremos que los factores nos aparezcan con su literal
d <- read.spss('3240.sav', to.data.frame=T)
d[1:20, 1:10]

#--------------
# Tarea 1
#--------------
ed2 <- ed
# Calcular la media inicial
media_ed2 <-mean(ed2)
cat("La media de ed2 es:", media_ed2, "\n")
print(paste("Media =", round(media_ed2, 2)))
# Asignar NA a las observaciones 31 a 50
ed2[31:50] <- NA
ed2[25:55]  # Muestra desde la observación 25 a la 55 para ver los NA
media_sin_na <- mean(ed2)
# Calcular la media SIN na.rm = TRUE (con NA)
cat("Media SIN na.rm = TRUE:", media_sin_na, "\n")
media_con_na <- mean(ed2, na.rm = TRUE)
# Calcular la media CON na.rm = TRUE (sin NA)
cat("Media CON na.rm = TRUE:", media_con_na, "\n")
# Diferencia entre ambas medias
diferencia <- media_con_na - media_sin_na
cat("Diferencia:", diferencia, "\n")
#--------------
# Tarea 1 - Error estándar
#--------------

# Fórmula del error estándar: SD / √n

# SIN na.rm = TRUE
sd_sin_na <- sd(ed2)                    # Desviación estándar con NA
n_total <- length(ed2)                  # Total de observaciones (incluye NA)
error_estandar_sin_na <- sd_sin_na / sqrt(n_total)

# CON na.rm = TRUE  
sd_con_na <- sd(ed2, na.rm = TRUE)      # Desviación estándar sin NA
n_validas <- sum(!is.na(ed2))           # Solo observaciones válidas
error_estandar_con_na <- sd_con_na / sqrt(n_validas)

# Mostrar resultados
cat("=== COMPARACIÓN ERROR ESTÁNDAR ===\n")
cat("Error estándar SIN na.rm = TRUE:", error_estandar_sin_na, "\n")
cat("Error estándar CON na.rm = TRUE:", error_estandar_con_na, "\n")
cat("Diferencia:", error_estandar_con_na - error_estandar_sin_na, "\n")
cat("N observaciones total:", n_total, "\n")
cat("N observaciones válidas:", n_validas, "\n")

#--------------
# Tarea 1 - Usando funciones base
#--------------

# Resumen estadístico completo
resumen_base <- summary(ed2)
cat("Resumen con summary():\n")
print(resumen_base)

# Crear nuestro propio numSummary
mi_numSummary <- function(x) {
  list(
    media = mean(x, na.rm = TRUE),
    desviacion = sd(x, na.rm = TRUE),
    n_validas = sum(!is.na(x)),
    n_na = sum(is.na(x)),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE),
    mediana = median(x, na.rm = TRUE)
  )
}

resultado_custom <- mi_numSummary(ed2)
cat("\n=== NUESTRO NUMSUMMARY PERSONALIZADO ===\n")
print(resultado_custom)



#--------------
# Tarea 2
#--------------


# i) Listar el nombre de las variables
cat("=== NOMBRES DE VARIABLES EN EL DATASET ===\n")
nombres_variables <- names(d)
print(nombres_variables)

# Mostrar también el número total de variables
cat("\nNúmero total de variables:", length(nombres_variables), "\n")

# Si quieres verlas de forma más organizada:
cat("\n=== LISTA ORGANIZADA ===\n")
for (i in 1:length(nombres_variables)) {
  cat(i, ":", nombres_variables[i], "\n")
}

#--------------
# Tarea 2 - ii) Frecuencias marginales
#--------------

# Cálculo de frecuencias marginales para las variables especificadas
frec_ccaa <- table(d$CCAA)
frec_p14 <- table(d$P14)
frec_recuerdo <- table(d$RECUERDO)
frec_estudios <- table(d$ESTUDIOS)
frec_p27 <- table(d$P27)

# 2. MOSTRAR tablas completas
cat("=== FRECUENCIAS MARGINALES ===\n")

cat("\n--- CCAA (Comunidades Autónomas) ---\n")
print(frec_ccaa)

cat("\n--- P14 (Gestión Gobierno PSOE) ---\n")
print(frec_p14)

cat("\n--- RECUERDO (Recuerdo de voto) ---\n")
print(frec_recuerdo)

cat("\n--- ESTUDIOS (Nivel de estudios) ---\n")
print(frec_estudios)

cat("\n--- P27 (Definición religiosa) ---\n")  # ← Y MOSTRARLA
print(frec_p27)

# 3. ACCEDER a elementos con notación vectorial
cat("\n=== NOTACIÓN VECTORIAL ===\n")

cat("\nPrimeras 5 CCAA:\n")
print(frec_ccaa[1:5])

cat("\nFrecuencias de P14 - primeros 3 niveles:\n")
print(frec_p14[1:3])

cat("\nFrecuencias de RECUERDO - primeros 4 niveles:\n")
print(frec_recuerdo[1:4])

cat("\nFrecuencias de ESTUDIOS - últimos 3 niveles:\n")
ultimos <- length(frec_estudios)
print(frec_estudios[(ultimos-2):ultimos])

cat("\nFrecuencias de P27 - todos los niveles:\n")  # ← Y ACCEDER A P27
print(frec_p27[])

#--------------
# Tarea 2 - iii) Cruces entre variables
#--------------

# a. Cruz CCAA y RECUERDO
cruce_ccaa_recuerdo <- table(d$CCAA, d$RECUERDO)
cat("=== CRUCE: CCAA x RECUERDO ===\n")
print(cruce_ccaa_recuerdo)

# b. Cruz RECUERDO y P27  
cruce_recuerdo_p27 <- table(d$RECUERDO, d$P27)
cat("\n=== CRUCE: RECUERDO x P27 ===\n")
print(cruce_recuerdo_p27)

# c. Cruz ESTUDIOS y P27  ← ESTE FALTABA
cruce_estudios_p27 <- table(d$ESTUDIOS, d$P27)
cat("\n=== CRUCE: ESTUDIOS x P27 ===\n")
print(cruce_estudios_p27)

#--------------
# Tarea 2 - iv) Porcentajes por filas y columnas
#--------------

# a. CCAA y RECUERDO
cruce_ccaa_recuerdo <- table(d$CCAA, d$RECUERDO)

cat("=== CCAA x RECUERDO - PORCENTAJES ===\n")
# Porcentajes por FILA (margin = 1)
prop_ccaa_recuerdo_fila <- prop.table(cruce_ccaa_recuerdo, 1) * 100
cat("\n--- Por FILA (% por CCAA) ---\n")
print(round(prop_ccaa_recuerdo_fila, 2))

# Porcentajes por COLUMNA (margin = 2)  
prop_ccaa_recuerdo_columna <- prop.table(cruce_ccaa_recuerdo, 2) * 100
cat("\n--- Por COLUMNA (% por RECUERDO) ---\n")
print(round(prop_ccaa_recuerdo_columna, 2))

# b. RECUERDO y P27
cruce_recuerdo_p27 <- table(d$RECUERDO, d$P27)

cat("\n=== RECUERDO x P27 - PORCENTAJES ===\n")
# Porcentajes por FILA
prop_recuerdo_p27_fila <- prop.table(cruce_recuerdo_p27, 1) * 100
cat("\n--- Por FILA (% por RECUERDO) ---\n")
print(round(prop_recuerdo_p27_fila, 2))

# Porcentajes por COLUMNA
prop_recuerdo_p27_columna <- prop.table(cruce_recuerdo_p27, 2) * 100
cat("\n--- Por COLUMNA (% por P27) ---\n")
print(round(prop_recuerdo_p27_columna, 2))

# c. ESTUDIOS y P27
cruce_estudios_p27 <- table(d$ESTUDIOS, d$P27)

cat("\n=== ESTUDIOS x P27 - PORCENTAJES ===\n")
# Porcentajes por FILA
prop_estudios_p27_fila <- prop.table(cruce_estudios_p27, 1) * 100
cat("\n--- Por FILA (% por ESTUDIOS) ---\n")
print(round(prop_estudios_p27_fila, 2))

# Porcentajes por COLUMNA
prop_estudios_p27_columna <- prop.table(cruce_estudios_p27, 2) * 100
cat("\n--- Por COLUMNA (% por P27) ---\n")
print(round(prop_estudios_p27_columna, 2))

#--------------
# Tarea 3
#--------------

# Renombrar la hoja de datos b como h
h <- b

# 2. SEGUNDO: Recodificar la variable edad según codificación CIS
h$edad_nueva <- NA

# Asignar valores de edad reales (aproximación basada en códigos típicos CIS)
h$edad_nueva[h$edad == 1] <- 18   # 18-19 años
h$edad_nueva[h$edad == 2] <- 22   # 20-24 años
h$edad_nueva[h$edad == 3] <- 27   # 25-29 años
h$edad_nueva[h$edad == 4] <- 32   # 30-34 años
h$edad_nueva[h$edad == 5] <- 37   # 35-39 años
h$edad_nueva[h$edad == 6] <- 42   # 40-44 años
h$edad_nueva[h$edad == 7] <- 47   # 45-49 años
h$edad_nueva[h$edad == 8] <- 52   # 50-54 años
h$edad_nueva[h$edad == 9] <- 57   # 55-59 años
h$edad_nueva[h$edad == 10] <- 62  # 60-64 años
h$edad_nueva[h$edad == 11] <- 67  # 65-69 años
# Para valores 98, 99 (NS/NC) los dejamos como NA
h$edad_nueva[h$edad %in% c(98, 99)] <- NA

# 3. TERCERO: Crear la variable por intervalos con la edad recodificada
h$intedad <- cut(h$edad_nueva,
                 breaks = c(18, 25, 35, 45, 55, 65, Inf),
                 labels = c("18-24", "25-34", "35-44", "45-54", "55-64", "65+"),
                 right = FALSE)

# 4. VERIFICAR
cat("=== VERIFICACIÓN ===\n")
cat("Tabla de intedad corregida:\n")
print(table(h$intedad, useNA = "always"))


# i. Cruz sitpol e intedad
cruce_sitpol_intedad <- table(h$sitpol, h$intedad)
cat("\n=== i. CRUCE: SITPOL x INTEDAD ===\n")
print(cruce_sitpol_intedad)

# ii. Cruz ccaa e intedad
cruce_ccaa_intedad <- table(h$ccaa, h$intedad)
cat("\n=== ii. CRUCE: CCAA x INTEDAD ===\n")
print(cruce_ccaa_intedad)

# iii. Cruz sexo e intedad
cruce_sexo_intedad <- table(h$sexo, h$intedad)
cat("\n=== iii. CRUCE: SEXO x INTEDAD ===\n")
print(cruce_sexo_intedad)

# iv. Porcentajes por filas para CCAA x INTEDAD
prop_ccaa_intedad_fila <- prop.table(cruce_ccaa_intedad, 1) * 100
cat("\n=== iv. PORCENTAJES POR FILA: CCAA x INTEDAD ===\n")
print(round(prop_ccaa_intedad_fila, 2))

# v. Porcentajes por columnas para SEXO x INTEDAD
prop_sexo_intedad_columna <- prop.table(cruce_sexo_intedad, 2) * 100
cat("\n=== v. PORCENTAJES POR COLUMNA: SEXO x INTEDAD ===\n")
print(round(prop_sexo_intedad_columna, 2))

# vi. Test Chi-cuadrado para CCAA x INTEDAD
test_chi <- chisq.test(cruce_ccaa_intedad)
cat("\n=== vi. TEST CHI-CUADRADO: CCAA x INTEDAD ===\n")
print(test_chi)

# Interpretación del test
cat("\nINTERPRETACIÓN:\n")
cat("p-value =", test_chi$p.value, "\n")
if(test_chi$p.value < 0.05) {
  cat("→ Existe relación significativa entre CCAA y grupos de edad (p < 0.05)\n")
} else {
  cat("→ NO existe relación significativa entre CCAA y grupos de edad (p >= 0.05)\n")
}
cat("¿Es razonable? Depende de si esperábamos diferencias de edad entre CCAA\n")
cat("• SÍ, es completamente razonable:\n")
cat("  - Diferentes CCAA tienen distintas estructuras demográficas\n")
cat("  - Algunas tienen poblaciones más jóvenes (ej: Madrid, Cataluña)\n")
cat("  - Otras tienen poblaciones más envejecidas (ej: Asturias, Galicia)\n")
cat("  - Factores migratorios, natalidad, etc. varían por territorio\n")

# vii Totales por sexo y situación política
cat("=== DISTRIBUCIÓN GENERAL SITPOL x SEXO ===\n")
tabla_general <- table(h$sitpol, h$sexo)
print(tabla_general)

# Porcentajes por sexo
cat("\n--- PORCENTAJES POR SEXO ---\n")
print(round(prop.table(tabla_general, 2) * 100, 1))