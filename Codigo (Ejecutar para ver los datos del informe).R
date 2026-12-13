rm(list = ls())
graphics.off()

# Cargar librerías necesarias (instálalas con install.packages() si no las tienes)
library(car)
library(BSDA)
library(ggplot2)

datos <- read.csv2('car-data-Euros.csv')
precio <- datos$Selling_Price

año <- datos$Year
min.año <- min(año)
max.año <- max(año)


#####################################
###########------2------#############
#####################################

# la mediana es el corte
corte <- median(año)

# comprobación para determinar si ambos grupos tienen más de 30 datos
table(año < corte)   
table(año >= corte) 

# años separados en los dos grupos (año<2014 y año>=2014)
año_antiguos <- año[año < corte]
año_modernos <- año[año >= corte]

# precios separados en los dos grupos (año<2014 y año>=2014)
precio_antiguos <- precio[año < corte]
precio_modernos <- precio[año >= corte]

# calculo aleatorio de la muestra pequeña (20 datos)
# 2.1 y 2.2 Fijar semilla para que tus muestras aleatorias de 20 no cambien cada vez que ejecutes
set.seed(97)
# Extraer muestras pequeñas de tamaño 20 de cada grupo
muestra_peq_antiguos <- sample(precio_antiguos, 20)
muestra_peq_modernos <- sample(precio_modernos, 20)

# 2.3 Comprobar normalidad en muestras pequeñas (Test de Shapiro-Wilk) (lo presentamos posteriormente en el punto 3.1)
# Si p-value > 0.05 es Normal. Si p-value < 0.05 NO es Normal (habría que transformar con log10)
pvalor_norm_antiguos <- round(shapiro.test(muestra_peq_antiguos)$p.value, 3)
pvalor_norm_modernos <- round(shapiro.test(muestra_peq_modernos)$p.value, 3)

# 2.4 Comprobar homogeneidad de varianzas en muestras pequeñas (Test de Levene) (lo presentamos posteriormente en el punto 3.2)
# Si p-value > 0.05 las varianzas son iguales (homogéneas)
precios_peq <- c(muestra_peq_antiguos, muestra_peq_modernos)
grupos_peq <- factor(c(rep("Antiguo", 20), rep("Moderno", 20)))
pvalor_levene <- round(leveneTest(precios_peq ~ grupos_peq)$"Pr(>F)"[1], 3)

# Separacion de datos en grupos (este codigo pone la etiqueta de antiguo o moderno en funcion del año del coche y crea una variable nueva)
datos$Grupo <- ifelse(datos$Year < corte, "Antiguo", "Moderno")
datos$Grupo <- as.factor(datos$Grupo)

# vamos a definir 3 gamas en funcion del precio (económica, media, alta) para estudiar las hipotesis 3, 4, 5
# Definición de las 3 gamas
# Calcular los cortes para dividir los precios en 3 partes iguales (terciles)
cortes <- quantile(precio, probs = c(0.33, 0.66))

# Crear la columna de gamas en la tabla
datos$Gama <- cut(precio, 
                  breaks = c(-Inf, cortes[1], cortes[2], Inf), 
                  labels = c("Económica", "Media", "Alta"))

# 2.5 HIPÓTESIS
# Hipotesis 1: comprobar si el precio medio de venta de los coches antiguos es diferente (o superior/inferior) al precio medio de los coches modernos.
media.antiguos <- round(mean(precio[datos$Grupo == "Antiguo"]), 2)
media.modernos <- round(mean(precio[datos$Grupo == "Moderno"]), 2) # el precio de los antiguos es mas bajo que el de los modernos por lo que se puede afirmar que de media son más baratos

# Hipótesis 2: Comprobar si la mediana del precio de los coches antiguos es diferente a la de los modernos
mediana.antiguos <- round(median(precio[datos$Grupo == "Antiguo"]), 2)
mediana.modernos <- round(median(precio[datos$Grupo == "Moderno"]), 2) # La mediana de los coches antiguos es inferior a la de los modernos, lo que confirma que el valor central del precio es más elevado en los vehículos más recientes.

# Hipótesis 3: Comprobar si existe diferencia en la proporción de coches de Gama Económica entre antiguos y modernos (para ello se va a hacer una tabla)
tabla.gamas <- table(datos$Grupo, datos$Gama)
round(prop.table(tabla.gamas, margin = 1), 2) # Se observa en la tabla que la proporción de coches baratos (Gama Económica) es ligeramente mayor en el grupo de vehículos antiguos (37.9%) en comparación con los modernos (30.3%).

# Hipótesis 4: Comprobar si existe diferencia en la proporción de coches de Gama Media entre antiguos y modernos (para ello se va a hacer una tabla)
# Se observa en la tabla que se aprecia una diferencia notable; casi la mitad de los coches antiguos pertenecen a la gama media (49.1%), mientras que en los vehículos modernos este porcentaje se reduce de forma importante hasta el 25.4%.

# Hipótesis 5: Comprobar si existe diferencia en la proporción de coches de Gama Alta entre antiguos y modernos (para ello se va a hacer una tabla)
# Se observa en la tabla que los coches de gama alta tienen una presencia mucho mayor en el grupo de vehículos modernos (44.3%) frente a los antiguos, donde apenas alcanzan el 12.9%.


#####################################
###########------3------#############
#####################################

# --- PUNTO 3.1: Normalidad de los datos (muestras pequeñas) ---
# FIGURA 1: Histogramas de las muestras pequeñas con curva Normal
par(mfrow = c(1, 2)) # Pone los dos gráficos uno al lado del otro

hist(muestra_peq_antiguos, freq = FALSE, main = "Antiguos (muestra pequeña)", xlab = "Precio (€)", col = "lightgray")
curve(dnorm(x, mean = mean(muestra_peq_antiguos), sd = sd(muestra_peq_antiguos)), add = TRUE, col = "red", lwd = 2)

hist(muestra_peq_modernos, freq = FALSE, main = "Modernos (muestra pequeña)", xlab = "Precio (€)", col = "lightgray")
curve(dnorm(x, mean = mean(muestra_peq_modernos), sd = sd(muestra_peq_modernos)), add = TRUE, col = "red", lwd = 2)

par(mfrow = c(1, 1)) # Restaura la vista normal

# FIGURA 2: Diagramas Q-Q de las muestras pequeñas
par(mfrow = c(1, 2))

qqPlot(muestra_peq_antiguos, main = "Q-Q Antiguos")
qqPlot(muestra_peq_modernos, main = "Q-Q Modernos")

par(mfrow = c(1, 1))


# ==============================================================================
# PUNTO 3.3.1: INTERVALOS DE CONFIANZA PARA MEDIAS POBLACIONALES (Tablas 3-4 y Fig. 3)
# ==============================================================================

# --- Muestras GRANDES (z.test según el PDF, Tabla 3) ---
media_gra_ant <- round(mean(precio_antiguos), 2)
ic_media_gra_ant_inf <- round(z.test(precio_antiguos, sigma.x = sd(precio_antiguos))$conf.int[1], 2)
ic_media_gra_ant_sup <- round(z.test(precio_antiguos, sigma.x = sd(precio_antiguos))$conf.int[2], 2)

media_gra_mod <- round(mean(precio_modernos), 2)
ic_media_gra_mod_inf <- round(z.test(precio_modernos, sigma.x = sd(precio_modernos))$conf.int[1], 2)
ic_media_gra_mod_sup <- round(z.test(precio_modernos, sigma.x = sd(precio_modernos))$conf.int[2], 2)

# --- Muestras PEQUEÑAS (t.test según el PDF, Tabla 4) ---
media_peq_ant <- round(mean(muestra_peq_antiguos), 2)
ic_media_peq_ant_inf <- round(t.test(muestra_peq_antiguos)$conf.int[1], 2)
ic_media_peq_ant_sup <- round(t.test(muestra_peq_antiguos)$conf.int[2], 2)

media_peq_mod <- round(mean(muestra_peq_modernos), 2)
ic_media_peq_mod_inf <- round(t.test(muestra_peq_modernos)$conf.int[1], 2)
ic_media_peq_mod_sup <- round(t.test(muestra_peq_modernos)$conf.int[2], 2)

# --- FIGURA 3 (Pág. 12 del PDF): Gráfico de medias con barras de error (95%) ---
vec_medias <- c(media_gra_ant, media_gra_mod, media_peq_ant, media_peq_mod)
vec_media_inf <- c(ic_media_gra_ant_inf, ic_media_gra_mod_inf, ic_media_peq_ant_inf, ic_media_peq_mod_inf)
vec_media_sup <- c(ic_media_gra_ant_sup, ic_media_gra_mod_sup, ic_media_peq_ant_sup, ic_media_peq_mod_sup)
etiquetas_x <- c("Antiguos\n(Grande)", "Modernos\n(Grande)", "Antiguos\n(Peq. n=20)", "Modernos\n(Peq. n=20)")

plot(1:4, vec_medias, xlim = c(0.4, 4.4), ylim = c(min(vec_media_inf) - 1000, max(vec_media_sup) + 1000), xaxt = "n",
     pch = 19, col = "blue", xlab = "Grupo y muestra", ylab = "Precio medio (€)",
     main = "IC 95% para la media poblacional")
axis(1, at = 1:4, labels = etiquetas_x)
arrows(1:4, vec_media_inf, 1:4, vec_media_sup, length = 0.08, angle = 90, code = 3, lwd = 2, col = "blue")
text(1:4, vec_medias, labels = vec_medias, pos = 2, cex = 0.85, col = "black")
text(1:4, vec_media_inf, labels = vec_media_inf, pos = 1, cex = 0.85, col = "blue")
text(1:4, vec_media_sup, labels = vec_media_sup, pos = 3, cex = 0.85, col = "red")


# ==============================================================================
# PUNTO 3.3.2: IC PARA LA DIFERENCIA DE MEDIAS POBLACIONALES (Tabla 5 y Fig. 4)
# ==============================================================================
# Diferencia planteada: Modernos - Antiguos

# --- 1. Variables para rellenar la TABLA 5 (Pág. 13 del PDF) ---
# Muestras GRANDES (z.test)
dif_medias_gra <- round(mean(precio_modernos) - mean(precio_antiguos), 2)
test_dif_gra <- z.test(x = precio_modernos, y = precio_antiguos,
                       sigma.x = sd(precio_modernos), sigma.y = sd(precio_antiguos))
ic_dif_gra_inf <- round(test_dif_gra$conf.int[1], 2)
ic_dif_gra_sup <- round(test_dif_gra$conf.int[2], 2)

# Muestras PEQUEÑAS (t.test con var.equal = TRUE porque pasaron el test de Levene en 3.2)
dif_medias_peq <- round(mean(muestra_peq_modernos) - mean(muestra_peq_antiguos), 2)
test_dif_peq <- t.test(x = muestra_peq_modernos, y = muestra_peq_antiguos, var.equal = TRUE)
ic_dif_peq_inf <- round(test_dif_peq$conf.int[1], 2)
ic_dif_peq_sup <- round(test_dif_peq$conf.int[2], 2)

# --- 2. FIGURA 4 (Pág. 13 del PDF): IC 95% para la diferencia de medias ---
vec_dif_medias <- c(dif_medias_gra, dif_medias_peq)
vec_dif_inf <- c(ic_dif_gra_inf, ic_dif_peq_inf)
vec_dif_sup <- c(ic_dif_gra_sup, ic_dif_peq_sup)

plot(1:2, vec_dif_medias, xlim = c(0.5, 2.5), ylim = c(min(c(vec_dif_inf, 0)) - 1000, max(vec_dif_sup) + 1000), xaxt = "n",
     pch = 19, col = "darkred", xlab = "Tamaño de muestras", ylab = "Diferencia de medias (€)",
     main = "IC 95% para la diferencia de medias (Modernos - Antiguos)")
axis(1, at = 1:2, labels = c("Muestras grandes", "Muestras pequeñas"))
arrows(1:2, vec_dif_inf, 1:2, vec_dif_sup, length = 0.08, angle = 90, code = 3, lwd = 2, col = "darkred")
abline(h = 0, lty = 2, col = "gray") # Línea de referencia en 0
text(1:2, vec_dif_medias, labels = vec_dif_medias, pos = 2, cex = 0.85, col = "black")
text(1:2, vec_dif_inf, labels = vec_dif_inf, pos = 1, cex = 0.85, col = "blue")
text(1:2, vec_dif_sup, labels = vec_dif_sup, pos = 3, cex = 0.85, col = "red")


# ==============================================================================
# PUNTO 3.3.3: IC PARA PROPORCIONES - MUESTRAS GRANDES (Tabla 6 y Figura 5)
# ==============================================================================
# Nota: En tabla.gamas las filas son ("Antiguo", "Moderno") y las columnas ("Económica", "Media", "Alta")
n_gra_ant <- length(precio_antiguos) # 116
n_gra_mod <- length(precio_modernos) # 185

# --- 1. Variables para rellenar la TABLA 6 (Pág. 14 del PDF) ---
# GAMA ECONÓMICA
p_econ_ant <- round(tabla.gamas["Antiguo", "Económica"] / n_gra_ant, 2)
ic_econ_ant_inf <- round(prop.test(tabla.gamas["Antiguo", "Económica"], n_gra_ant, correct = FALSE)$conf.int[1], 2)
ic_econ_ant_sup <- round(prop.test(tabla.gamas["Antiguo", "Económica"], n_gra_ant, correct = FALSE)$conf.int[2], 2)

p_econ_mod <- round(tabla.gamas["Moderno", "Económica"] / n_gra_mod, 2)
ic_econ_mod_inf <- round(prop.test(tabla.gamas["Moderno", "Económica"], n_gra_mod, correct = FALSE)$conf.int[1], 2)
ic_econ_mod_sup <- round(prop.test(tabla.gamas["Moderno", "Económica"], n_gra_mod, correct = FALSE)$conf.int[2], 2)

# GAMA MEDIA
p_med_ant <- round(tabla.gamas["Antiguo", "Media"] / n_gra_ant, 2)
ic_med_ant_inf <- round(prop.test(tabla.gamas["Antiguo", "Media"], n_gra_ant, correct = FALSE)$conf.int[1], 2)
ic_med_ant_sup <- round(prop.test(tabla.gamas["Antiguo", "Media"], n_gra_ant, correct = FALSE)$conf.int[2], 2)

p_med_mod <- round(tabla.gamas["Moderno", "Media"] / n_gra_mod, 2)
ic_med_mod_inf <- round(prop.test(tabla.gamas["Moderno", "Media"], n_gra_mod, correct = FALSE)$conf.int[1], 2)
ic_med_mod_sup <- round(prop.test(tabla.gamas["Moderno", "Media"], n_gra_mod, correct = FALSE)$conf.int[2], 2)

# GAMA ALTA
p_alt_ant <- round(tabla.gamas["Antiguo", "Alta"] / n_gra_ant, 2)
ic_alt_ant_inf <- round(prop.test(tabla.gamas["Antiguo", "Alta"], n_gra_ant, correct = FALSE)$conf.int[1], 2)
ic_alt_ant_sup <- round(prop.test(tabla.gamas["Antiguo", "Alta"], n_gra_ant, correct = FALSE)$conf.int[2], 2)

p_alt_mod <- round(tabla.gamas["Moderno", "Alta"] / n_gra_mod, 2)
ic_alt_mod_inf <- round(prop.test(tabla.gamas["Moderno", "Alta"], n_gra_mod, correct = FALSE)$conf.int[1], 2)
ic_alt_mod_sup <- round(prop.test(tabla.gamas["Moderno", "Alta"], n_gra_mod, correct = FALSE)$conf.int[2], 2)

# --- 2. FIGURA 5 (Pág. 15 del PDF): IC 95% para las proporciones ---
vec_props <- c(p_econ_ant, p_econ_mod, p_med_ant, p_med_mod, p_alt_ant, p_alt_mod)
vec_prop_inf <- c(ic_econ_ant_inf, ic_econ_mod_inf, ic_med_ant_inf, ic_med_mod_inf, ic_alt_ant_inf, ic_alt_mod_inf)
vec_prop_sup <- c(ic_econ_ant_sup, ic_econ_mod_sup, ic_med_ant_sup, ic_med_mod_sup, ic_alt_ant_sup, ic_alt_mod_sup)
etiquetas_prop <- c("Econ.\n(Ant)", "Econ.\n(Mod)", "Media\n(Ant)", "Media\n(Mod)", "Alta\n(Ant)", "Alta\n(Mod)")

plot(1:6, vec_props, xlim = c(0.4, 6.4), ylim = c(-0.05, 1.05), xaxt = "n", pch = 19, col = "purple",
     xlab = "Gama y grupo", ylab = "Proporción poblacional",
     main = "IC 95% para las proporciones por gama (muestras grandes)")
axis(1, at = 1:6, labels = etiquetas_prop)
arrows(1:6, vec_prop_inf, 1:6, vec_prop_sup, length = 0.08, angle = 90, code = 3, lwd = 2, col = "purple")
text(1:6, vec_props, labels = vec_props, pos = 2, cex = 0.85, col = "black")
text(1:6, vec_prop_inf, labels = vec_prop_inf, pos = 1, cex = 0.85, col = "blue")
text(1:6, vec_prop_sup, labels = vec_prop_sup, pos = 3, cex = 0.85, col = "red")


# ==============================================================================
# PUNTO 3.3.4: IC PARA LA DIFERENCIA DE PROPORCIONES (Tabla 7 y Figura 6)
# ==============================================================================
# Diferencia planteada: Modernos - Antiguos

# --- 1. Variables para rellenar la TABLA 7 (Pág. 16 del PDF) ---
# GAMA ECONÓMICA
dif_p_econ <- round((tabla.gamas["Moderno", "Económica"] / n_gra_mod) - (tabla.gamas["Antiguo", "Económica"] / n_gra_ant), 2)
test_dif_p_econ <- prop.test(x = c(tabla.gamas["Moderno", "Económica"], tabla.gamas["Antiguo", "Económica"]),
                             n = c(n_gra_mod, n_gra_ant), correct = FALSE)
ic_dif_p_econ_inf <- round(test_dif_p_econ$conf.int[1], 2)
ic_dif_p_econ_sup <- round(test_dif_p_econ$conf.int[2], 2)

# GAMA MEDIA
dif_p_med <- round((tabla.gamas["Moderno", "Media"] / n_gra_mod) - (tabla.gamas["Antiguo", "Media"] / n_gra_ant), 2)
test_dif_p_med <- prop.test(x = c(tabla.gamas["Moderno", "Media"], tabla.gamas["Antiguo", "Media"]),
                            n = c(n_gra_mod, n_gra_ant), correct = FALSE)
ic_dif_p_med_inf <- round(test_dif_p_med$conf.int[1], 2)
ic_dif_p_med_sup <- round(test_dif_p_med$conf.int[2], 2)

# GAMA ALTA
dif_p_alt <- round((tabla.gamas["Moderno", "Alta"] / n_gra_mod) - (tabla.gamas["Antiguo", "Alta"] / n_gra_ant), 2)
test_dif_p_alt <- prop.test(x = c(tabla.gamas["Moderno", "Alta"], tabla.gamas["Antiguo", "Alta"]),
                            n = c(n_gra_mod, n_gra_ant), correct = FALSE)
ic_dif_p_alt_inf <- round(test_dif_p_alt$conf.int[1], 2)
ic_dif_p_alt_sup <- round(test_dif_p_alt$conf.int[2], 2)

# --- 2. FIGURA 6 (Pág. 16 del PDF): IC 95% para la diferencia de proporciones ---
vec_dif_p <- c(dif_p_econ, dif_p_med, dif_p_alt)
vec_dif_p_inf <- c(ic_dif_p_econ_inf, ic_dif_p_med_inf, ic_dif_p_alt_inf)
vec_dif_p_sup <- c(ic_dif_p_econ_sup, ic_dif_p_med_sup, ic_dif_p_alt_sup)

plot(1:3, vec_dif_p, xlim = c(0.5, 3.4), ylim = c(min(c(vec_dif_p_inf, 0)) - 0.1, max(vec_dif_p_sup) + 0.1), xaxt = "n",
     pch = 19, col = "darkorange3", xlab = "Gama de precio", ylab = "Diferencia de proporciones",
     main = "IC 95% para diferencia de proporciones (Modernos - Antiguos)")
axis(1, at = 1:3, labels = c("Gama Económica", "Gama Media", "Gama Alta"))
arrows(1:3, vec_dif_p_inf, 1:3, vec_dif_p_sup, length = 0.08, angle = 90, code = 3, lwd = 2, col = "darkorange3")
abline(h = 0, lty = 2, col = "gray")
text(1:3, vec_dif_p, labels = vec_dif_p, pos = 2, cex = 0.85, col = "black")
text(1:3, vec_dif_p_inf, labels = vec_dif_p_inf, pos = 1, cex = 0.85, col = "blue")
text(1:3, vec_dif_p_sup, labels = vec_dif_p_sup, pos = 3, cex = 0.85, col = "red")

# ==============================================================================
# PUNTO 3.4.1: CONTRASTE DE HIPÓTESIS SOBRE DIFERENCIA DE MEDIAS (Tabla 8)
# ==============================================================================
# H0: mu_Modernos = mu_Antiguos  vs  HA: mu_Modernos > mu_Antiguos (unilateral derecha)

# Muestras GRANDES (Z-test unilateral)
contraste_media_gra <- z.test(x = precio_modernos, y = precio_antiguos,
                              sigma.x = sd(precio_modernos), sigma.y = sd(precio_antiguos),
                              alternative = "greater")
Zo_media_gra <- round(contraste_media_gra$statistic, 2)
pvalor_media_gra <- round(contraste_media_gra$p.value, 5)
reg_acept_media_gra <- c(-Inf, round(qnorm(0.95), 2)) # (-Inf, 1.64)

# Muestras PEQUEÑAS (t-test unilateral con var.equal = TRUE tras pasar Levene)
contraste_media_peq <- t.test(x = muestra_peq_modernos, y = muestra_peq_antiguos,
                              var.equal = TRUE, alternative = "greater")
to_media_peq <- round(contraste_media_peq$statistic, 2)
pvalor_media_peq <- round(contraste_media_peq$p.value, 3)
reg_acept_media_peq <- c(-Inf, round(qt(0.95, df = 38), 2)) # (-Inf, 1.69)


# ==============================================================================
# PUNTO 3.4.2: CONTRASTE NO PARAMÉTRICO SOBRE MEDIANAS (Tabla 9)
# ==============================================================================
# H0: M_Modernos = M_Antiguos  vs  HA: M_Modernos > M_Antiguos (Mann-Whitney-Wilcoxon)

# Medianas muestrales de las muestras pequeñas (las grandes ya las tienes en mediana.antiguos y mediana.modernos)
mediana_peq_ant <- round(median(muestra_peq_antiguos), 2)
mediana_peq_mod <- round(median(muestra_peq_modernos), 2)

# Muestras GRANDES
contraste_mediana_gra <- wilcox.test(x = precio_modernos, y = precio_antiguos,
                                     alternative = "greater", correct = FALSE)
Uo_mediana_gra <- round(contraste_mediana_gra$statistic, 2)
pvalor_mediana_gra <- round(contraste_mediana_gra$p.value, 7)
Zo_mediana_gra <- round(qnorm(1 - contraste_mediana_gra$p.value), 2) # Estadístico Z aproximado
reg_acept_mediana <- c(-Inf, round(qnorm(0.95), 2)) # (-Inf, 1.64)

# Muestras PEQUEÑAS
contraste_mediana_peq <- wilcox.test(x = muestra_peq_modernos, y = muestra_peq_antiguos,
                                     alternative = "greater", correct = FALSE)
Uo_mediana_peq <- round(contraste_mediana_peq$statistic, 2)
pvalor_mediana_peq <- round(contraste_mediana_peq$p.value, 3)
Zo_mediana_peq <- round(qnorm(1 - contraste_mediana_peq$p.value), 2)


# ==============================================================================
# PUNTO 3.4.3: CONTRASTES DE HIPÓTESIS SOBRE DIFERENCIA DE PROPORCIONES (Tabla 10)
# ==============================================================================
# Nota del PDF (Pág. 17): Si p-valor > 0.05 (caso Gama Económica), HA debe plantearse bilateral ("two.sided")
# y la región de aceptación es (-1.96, +1.96). Si p-valor < 0.05 (Media y Alta), unilateral.

# 1. GAMA ECONÓMICA -> Bilateral (p > 0.05: no hay diferencia significativa)
contraste_p_econ <- prop.test(x = c(tabla.gamas["Moderno", "Económica"], tabla.gamas["Antiguo", "Económica"]),
                              n = c(n_gra_mod, n_gra_ant), alternative = "two.sided", correct = FALSE)
pvalor_p_econ <- contraste_p_econ$p.value
Zo_p_econ <- round(sign(dif_p_econ) * sqrt(contraste_p_econ$statistic), 2) # -1.37
reg_acept_p_econ <- c(round(qnorm(0.025), 2), round(qnorm(0.975), 2)) # (-1.96, +1.96)

# 2. GAMA MEDIA -> Unilateral izquierda (Modernos < Antiguos)
contraste_p_med <- prop.test(x = c(tabla.gamas["Moderno", "Media"], tabla.gamas["Antiguo", "Media"]),
                             n = c(n_gra_mod, n_gra_ant), alternative = "less", correct = FALSE)
pvalor_p_med <- contraste_p_med$p.value
Zo_p_med <- round(sign(dif_p_med) * sqrt(contraste_p_med$statistic), 2) # -4.22
reg_acept_p_med <- c(round(qnorm(0.05), 2), Inf) # (-1.64, +Inf)

# 3. GAMA ALTA -> Unilateral derecha (Modernos > Antiguos)
contraste_p_alt <- prop.test(x = c(tabla.gamas["Moderno", "Alta"], tabla.gamas["Antiguo", "Alta"]),
                             n = c(n_gra_mod, n_gra_ant), alternative = "greater", correct = FALSE)
pvalor_p_alt <- contraste_p_alt$p.value
Zo_p_alt <- round(sign(dif_p_alt) * sqrt(contraste_p_alt$statistic), 2) # +5.67
reg_acept_p_alt <- c(-Inf, round(qnorm(0.95), 2)) # (-Inf, +1.64)

# ==================================================================
# (TRABAJO EN GRUPO): REGRESIÓN LINEAL E INTERVALOS DE PREDICCIÓN
# ==================================================================
# Ajuste del modelo lineal entre las dos variables del estudio: Selling_Price ~ Year
modelo_reg <- lm(Selling_Price ~ Year, data = datos)
summary(modelo_reg)

# Valores posibles de la variable predictora (Year)
valores_year <- data.frame(
  Year = seq(min(datos$Year), max(datos$Year), length.out = 200)
)

# Cálculo de los límites de los intervalos de predicción al 95% para cada valor de Year
pred_int <- predict(modelo_reg, newdata = valores_year, interval = "prediction", level = 0.95)
datos_pred <- cbind(valores_year, as.data.frame(pred_int))

# FIGURA 7: Diagrama de dispersión, recta de regresión e intervalos de predicción (95%)
fig_regresion <- ggplot(datos, aes(x = Year, y = Selling_Price)) +
  geom_point(alpha = 0.6, color = "gray30") +
  geom_smooth(method = "lm", se = FALSE, color = "blue", linewidth = 1) +
  geom_line(data = datos_pred, aes(x = Year, y = lwr), color = "red", linetype = "dashed", linewidth = 0.9) +
  geom_line(data = datos_pred, aes(x = Year, y = upr), color = "red", linetype = "dashed", linewidth = 0.9) +
  labs(
    title = "Diagrama de dispersión, recta de regresión e intervalos de predicción (95%)",
    x = "Año de fabricación (Year)",
    y = "Precio de venta (€)"
  ) +
  theme_minimal()

print(fig_regresion)