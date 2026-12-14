# =============================================================================
# Deserción escolar municipal en Colombia (2012-2016) - Modelo de datos panel
# deserción ~ conflicto armado + Familias en Acción + coca + embarazo adolescente
# Autor del script: Camilo (sobre la base final_base.csv de Juan)
# Correr desde la raíz del repo desercion_colombia
# =============================================================================

rm(list = ls())

# ---- 1. Librerías ------------------------------------------------------------
library(plm)
library(lmtest)
library(sandwich)
library(corrplot)

# ---- 2. Base -----------------------------------------------------------------
ruta <- "final_database_1/final_base.csv"
if (!file.exists(ruta)) ruta <- file.choose()

datos <- read.csv(ruta, fileEncoding = "UTF-8",
                  colClasses = c(cod_municipio = "character"),
                  na.strings = c("", "NA", "NaN"), strip.white = TRUE)
datos <- datos[order(datos$cod_municipio, datos$anio), ]

# Recomendación del README: los ceros de deserción en 2016 son datos no depurados -> NA
for (v in c("desercion", "desercion_secundaria", "desercion_media")) {
  datos[[v]][datos$anio == 2016 & !is.na(datos[[v]]) & datos[[v]] == 0] <- NA
}

# Rezago de Familias en Acción (para atenuar causalidad inversa / focalización)
datos <- datos[order(datos$cod_municipio, datos$anio), ]
datos$tasa_familias_accion_l1 <- ave(datos$tasa_familias_accion, datos$cod_municipio,
                                     FUN = function(x) c(NA, head(x, -1)))

# ---- 3. Variables del modelo y muestra ---------------------------------------
# Solo se exigen datos completos en las variables que entran al modelo
# (antes se exigían en TODAS, lo que borraba filas innecesariamente)
explicativas <- c("tasa_homicidios", "tasa_desplazamiento", "tasa_familias_accion",
                  "coca_ha", "tasa_fecundidad_15_19")
vars_modelo  <- c("cod_municipio", "anio", "desercion", explicativas)

muestra <- datos[complete.cases(datos[vars_modelo]), ]
cat("Filas totales:", nrow(datos), "| filas en la muestra:", nrow(muestra), "\n")
print(table(muestra$anio))

panel <- pdata.frame(muestra, index = c("cod_municipio", "anio"))
print(pdim(panel))

# ---- 4. Descriptivas -----------------------------------------------------------
print(summary(muestra[c("desercion", explicativas)]))

# Correlación entre variables del modelo (multicolinealidad)
mat_cor <- cor(muestra[c("desercion", explicativas)])
print(round(mat_cor, 2))
corrplot(mat_cor, method = "square", type = "upper", addCoef.col = "black",
         number.cex = 0.7, tl.col = "black", tl.cex = 0.8,
         col = colorRampPalette(c("darkblue", "#F7F7F7", "lightblue"))(200))

# Deserción promedio nacional por año (gráfica para el PDF)
prom_anio <- aggregate(desercion ~ anio, data = muestra, FUN = mean)
plot(prom_anio$anio, prom_anio$desercion, type = "b", pch = 19, lwd = 2,
     xlab = "Año", ylab = "Deserción promedio (%)",
     main = "Deserción escolar municipal promedio")

# ---- 5. Estimación de los modelos ----------------------------------------------
f <- desercion ~ tasa_homicidios + tasa_desplazamiento + tasa_familias_accion +
  coca_ha + tasa_fecundidad_15_19

pooled   <- plm(f, data = panel, model = "pooling")
fe_ind   <- plm(f, data = panel, model = "within", effect = "individual")
fe_2w    <- plm(f, data = panel, model = "within", effect = "twoways")
re_ind   <- plm(f, data = panel, model = "random", effect = "individual")
# Primeras diferencias: solo municipios con al menos 2 años (con 1 año no hay diferencia)
con2 <- names(which(table(muestra$cod_municipio) >= 2))
panel_fd <- pdata.frame(muestra[muestra$cod_municipio %in% con2, ], index = c("cod_municipio", "anio"))
fd       <- plm(f, data = panel_fd, model = "fd")

# ---- 6. Pruebas para escoger el modelo -----------------------------------------
# (a) F: ¿efectos fijos individuales vs MCO combinados?  H0: no hay efectos individuales
print(pFtest(fe_ind, pooled))
# (b) Breusch-Pagan (multiplicador de Lagrange): ¿efectos aleatorios vs MCO combinados?
print(plmtest(pooled, effect = "individual", type = "bp"))
# (c) Hausman: ¿efectos fijos vs aleatorios?  H0: EA consistente (efectos no correlacionados con X)
print(phtest(fe_ind, re_ind))
# Hausman robusto (por regresión auxiliar, válido con heterocedasticidad)
print(phtest(f, data = panel, method = "aux", vcov = function(x) vcovHC(x, method = "white1", type = "HC1")))
# (d) ¿Hacen falta efectos de año?  H0: no hay efectos temporales
print(pFtest(fe_2w, fe_ind))
print(plmtest(pooled, effect = "time", type = "bp"))

# ---- 7. Diagnóstico de los errores del modelo de efectos fijos -----------------
# Heterocedasticidad (Breusch-Pagan)
print(bptest(f, data = panel, studentize = TRUE))
# Autocorrelación serial (Wooldridge para EF)
print(pwartest(f, data = panel))
# Dependencia transversal (Pesaran CD)
print(pcdtest(fe_2w, test = "cd"))

# ---- 8. Errores robustos (cluster por municipio) -------------------------------
rob <- function(m) coeftest(m, vcov = vcovHC(m, method = "arellano", type = "HC1", cluster = "group"))
cat("\n=== MCO combinados (robusto) ===\n");          print(rob(pooled))
cat("\n=== Efectos fijos individuales (robusto) ===\n"); print(rob(fe_ind))
cat("\n=== Efectos fijos dos vías (robusto) ===\n");    print(rob(fe_2w))
cat("\n=== Efectos aleatorios (robusto) ===\n");       print(rob(re_ind))
cat("\n=== Primeras diferencias (robusto) ===\n");     print(rob(fd))

# Tabla resumen de coeficientes y p-valores (para el PDF)
tabla <- function(m, nombre) {
  ct <- rob(m)[explicativas, , drop = FALSE]
  estr <- ifelse(ct[, 4] < 0.01, "***", ifelse(ct[, 4] < 0.05, "**", ifelse(ct[, 4] < 0.1, "*", "")))
  setNames(data.frame(paste0(formatC(ct[, 1], format = "e", digits = 2), estr)), nombre)
}
resumen <- cbind(tabla(pooled, "MCO"), tabla(re_ind, "EA"), tabla(fe_ind, "EF ind."),
                 tabla(fe_2w, "EF dos vías"), tabla(fd, "Prim. dif."))
rownames(resumen) <- explicativas
print(resumen)

r2 <- sapply(list(MCO = pooled, EA = re_ind, EF_ind = fe_ind, EF_2w = fe_2w, PD = fd),
             function(m) round(summary(m)$r.squared["rsq"], 4))
print(r2)

# ---- 9. Robustez --------------------------------------------------------------
# (a) Familias en Acción rezagada un año (evita que la focalización se confunda con efecto)
f_l1 <- desercion ~ tasa_homicidios + tasa_desplazamiento + tasa_familias_accion_l1 +
  coca_ha + tasa_fecundidad_15_19
muestra_l1 <- datos[complete.cases(datos[c("cod_municipio", "anio", "desercion",
          setdiff(explicativas, "tasa_familias_accion"), "tasa_familias_accion_l1")]), ]
panel_l1 <- pdata.frame(muestra_l1, index = c("cod_municipio", "anio"))
fe_2w_l1 <- plm(f_l1, data = panel_l1, model = "within", effect = "twoways")
cat("\n=== EF dos vías con Familias en Acción rezagada ===\n"); print(rob(fe_2w_l1))

# (b) Otras variables dependientes: deserción secundaria y media
for (dep in c("desercion_secundaria", "desercion_media")) {
  fd_dep <- update(f, as.formula(paste(dep, "~ .")))
  mu <- datos[complete.cases(datos[c("cod_municipio", "anio", dep, explicativas)]), ]
  m  <- plm(fd_dep, data = pdata.frame(mu, index = c("cod_municipio", "anio")),
            model = "within", effect = "twoways")
  cat("\n=== EF dos vías -", dep, "(robusto) ===\n"); print(rob(m))
}

# (c) Panel balanceado: solo municipios con los 5 años
balanceados <- names(which(table(muestra$cod_municipio) == 5))
panel_bal <- pdata.frame(muestra[muestra$cod_municipio %in% balanceados, ],
                         index = c("cod_municipio", "anio"))
fe_2w_bal <- plm(f, data = panel_bal, model = "within", effect = "twoways")
cat("\n=== EF dos vías - panel balanceado (", length(balanceados), "municipios) ===\n")
print(rob(fe_2w_bal))

# ---- 10. Gráfica de coeficientes del modelo base ----------------
ct <- rob(fe_2w)[explicativas, ]
# Efecto de un aumento de una desviación estándar (within) de cada variable, en p.p. de deserción
sd_within <- sapply(explicativas, function(v) sd(Within(panel[[v]]), na.rm = TRUE))
efecto <- ct[, 1] * sd_within
ic     <- 1.96 * ct[, 2] * sd_within
etiquetas <- c("Homicidios", "Desplazamiento", "Familias en Acción", "Coca (ha)", "Fecundidad 15-19")
par(mar = c(5, 10, 3, 2))
plot(efecto, 1:5, xlim = range(c(efecto - ic, efecto + ic)), yaxt = "n", pch = 19,
     xlab = "Cambio en deserción (p.p.) ante +1 desv. est. within", ylab = "",
     main = "Efectos fijos de dos vías (IC 95 %, errores cluster)")
segments(efecto - ic, 1:5, efecto + ic, 1:5, lwd = 2)
abline(v = 0, lty = 2, col = "grey40")
axis(2, at = 1:5, labels = etiquetas, las = 1)
par(mar = c(5, 4, 4, 2))

# ---- 11. MODELO FINAL: rezagos, logaritmos y controles, errores cluster por municipio ----
# Por qué este modelo:
#  - Familias en Acción rezagada: en el mismo año el programa se focaliza donde la
#    deserción ya es alta (sesgo de selección); su efecto se ve al año siguiente.
#  - Logaritmos (log(1+x)) en homicidios, desplazamiento y coca: variables muy sesgadas
#    con valores extremos (ej. desplazamiento hasta ~50.000 por 100 mil hab.).
#  - Controles: informalidad (prop. régimen subsidiado) y PAE por estudiante.
#    Sedes con internet NO se incluye: 2014 es copia de 2013 (README) y al quitarlo se
#    pierde un año entero del panel, sin que la variable sea significativa.
#  - Errores agrupados por municipio (Arellano): robustos a heterocedasticidad y
#    autocorrelación, que son los problemas detectados. Con pocos años (T = 4) los errores
#    Driscoll-Kraay no son confiables (requieren T grande), por eso se usan solo como
#    comparación.
datos$ln_homicidios     <- log1p(datos$tasa_homicidios)
datos$ln_desplazamiento <- log1p(datos$tasa_desplazamiento)
datos$ln_coca           <- log1p(datos$coca_ha)
datos$ln_pae_est        <- log1p(datos$sgp_alimentacion_est)

f_final <- desercion ~ ln_homicidios + ln_desplazamiento + tasa_familias_accion_l1 +
  ln_coca + tasa_fecundidad_15_19 + prop_subsidiado + ln_pae_est
vars_final <- c("cod_municipio", "anio", all.vars(f_final))
muestra_f  <- datos[complete.cases(datos[vars_final]), ]
panel_f    <- pdata.frame(muestra_f, index = c("cod_municipio", "anio"))
print(pdim(panel_f))
print(table(muestra_f$anio))

# Pruebas de selección para esta especificación
pool_f <- plm(f_final, data = panel_f, model = "pooling")
fe1_f  <- plm(f_final, data = panel_f, model = "within", effect = "individual")
fe_f   <- plm(f_final, data = panel_f, model = "within", effect = "twoways")
print(pFtest(fe1_f, pool_f))                                   # EF vs MCO
print(plmtest(pool_f, effect = "individual", type = "bp"))     # EA vs MCO
print(phtest(f_final, data = panel_f, method = "aux",
             vcov = function(x) vcovHC(x, method = "white1", type = "HC1")))  # Hausman robusto
print(pFtest(fe_f, fe1_f))                                     # ¿efectos de año?
# Diagnóstico de errores
print(bptest(f_final, data = panel_f, studentize = TRUE))      # heterocedasticidad
print(pwartest(f_final, data = panel_f))                       # autocorrelación

# Estimación final: errores agrupados por municipio
cl_final <- coeftest(fe_f, vcov = vcovHC(fe_f, method = "arellano", type = "HC1", cluster = "group"))
print(cl_final)
# Comparación: errores Driscoll-Kraay (poco confiables con T pequeño)
print(coeftest(fe_f, vcov = vcovSCC(fe_f, type = "HC1", maxlag = 1)))

# R²: within (lo que explican las X dentro de cada municipio) y LSDV (incluye los efectos fijos)
lsdv_f <- lm(update(f_final, . ~ . + factor(cod_municipio) + factor(anio)), data = muestra_f)
cat("R2 within:", round(summary(fe_f)$r.squared["rsq"], 4),
    "| R2 con efectos fijos (LSDV):", round(summary(lsdv_f)$r.squared, 3),
    "| R2 ajustado LSDV:", round(summary(lsdv_f)$adj.r.squared, 3), "\n")

# Gráfica del modelo final (para el PDF): efecto de +1 desv. est. within, IC 95 %
vars_x   <- all.vars(f_final)[-1]
sd_w     <- sapply(vars_x, function(v) sd(Within(panel_f[[v]]), na.rm = TRUE))
efecto_f <- cl_final[vars_x, 1] * sd_w
ic_f     <- 1.96 * cl_final[vars_x, 2] * sd_w
etiq_f <- c("Homicidios (log)", "Desplazamiento (log)", "Familias en Acción (t-1)",
            "Coca (log)", "Fecundidad 15-19", "Informalidad (% subsidiado)",
            "PAE por estudiante (log)")
col_f <- ifelse(cl_final[vars_x, 4] < 0.10, "firebrick", "grey55")
par(mar = c(5, 13, 3, 2))
plot(efecto_f, seq_along(vars_x), xlim = range(c(efecto_f - ic_f, efecto_f + ic_f)),
     yaxt = "n", pch = 19, col = col_f,
     xlab = "Cambio en deserción (p.p.) ante +1 desv. est. within", ylab = "",
     main = "Modelo final: EF dos vías, errores cluster (IC 95 %)")
segments(efecto_f - ic_f, seq_along(vars_x), efecto_f + ic_f, seq_along(vars_x), lwd = 2, col = col_f)
abline(v = 0, lty = 2, col = "grey40")
axis(2, at = seq_along(vars_x), labels = etiq_f, las = 1)
legend("topright", legend = c("Significativo al 10 %", "No significativo"),
       col = c("firebrick", "grey55"), pch = 19, bty = "n", cex = 0.8)
par(mar = c(5, 4, 4, 2))
