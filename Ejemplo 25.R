# ==========================================================================
# Electroforesis de ADN
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Analizar la migración de fragmentos de ADN en un gel de agarosa
# ==========================================================================


# Instalar y cargar librerías necesarias  
if (!require(ggplot2)) install.packages("ggplot2", dependencies = TRUE)  
library(ggplot2)  

# Datos del problema  
fragmentos <- c("Fragmento A", "Fragmento B", "Fragmento C", "Fragmento D")  
tamanos <- c(500, 1000, 2000, 5000)  # en pares de bases (pb)  
distancias <- c(4.5, 3.5, 2.5, 1.5)  # en cm  

# Crear un data frame con los datos  
datos <- data.frame(  
  Fragmento = fragmentos,  
  Tamano = tamanos,  
  Distancia = distancias  
)  

tema_publicacion <- function(base_size = 12) {
  theme_classic(base_size = base_size) +
    theme(
      plot.background     = element_rect(fill = "white", color = NA),
      panel.background    = element_rect(fill = "white", color = "#1A1A1A", linewidth = 0.7),
      panel.grid.major    = element_line(color = "gray84", linetype = "dotted", linewidth = 0.45),
      panel.grid.minor    = element_blank(),
      axis.line           = element_blank(),
      axis.ticks          = element_line(color = "#1A1A1A", linewidth = 0.5),
      axis.text           = element_text(color = "#1A1A1A", size = base_size - 1.5),
      axis.title          = element_text(color = "#1A1A1A", face = "bold", size = base_size - 0.5),
      plot.title          = element_text(color = "#1A1A1A", face = "bold", size = base_size + 1.5,
                                         hjust = 0.5, margin = margin(b = 4)),
      plot.subtitle       = element_text(color = "#4A4A4A", size = base_size - 1.5,
                                         hjust = 0.5, margin = margin(b = 10)),
      plot.title.position = "plot",
      legend.background   = element_rect(fill = "white", color = NA),
      legend.key          = element_rect(fill = "white", color = NA),
      legend.title        = element_text(color = "#1A1A1A", face = "bold", size = base_size - 1.5),
      legend.text         = element_text(color = "#1A1A1A", size = base_size - 2),
      legend.position     = "top",
      plot.margin         = margin(12, 16, 12, 12)
    )
}

r2_cal <- summary(lm(log10(Tamano) ~ Distancia, data = datos))$r.squared

# 1. Gráfica de calibración (log(Tamaño) vs. Distancia Migrada)  
p <- ggplot(datos, aes(x = Distancia, y = log10(Tamano))) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#E63946", linewidth = 1.2) +
  geom_point(shape = 21, size = 3.8, fill = "#FF6B00", color = "#1A1A1A", stroke = 0.85) +
  geom_text(aes(label = paste0(Fragmento, " (", Tamano, " pb)")),
            nudge_x = 0.12, nudge_y = 0.03, hjust = 0,
            color = "#1A1A1A", fontface = "bold", size = 3.3) +
  scale_x_continuous(limits = c(1.2, 5.75)) +
  scale_y_continuous(expand = expansion(mult = c(0.14, 0.14))) +
  labs(
    title = "Gráfica de Calibración para Electroforesis de ADN",
    subtitle = bquote("Gel de agarosa - ajuste lineal (" * italic(R)^2 == .(sprintf("%.4f", r2_cal)) * ")"),
    x = "Distancia migrada (cm)",
    y = expression(bold(log[10]) * bold("(Tamaño del fragmento, pb)"))
  ) +
  tema_publicacion()

# Mostrar gráfico
print(p)

# Guardar el gráfico
ggsave("ejemplo_25_adn.png", plot = p, width = 8, height = 6, dpi = 300, bg = "white")


# --------------------------------------------------------------------------
# Interpretación: Gráfica de Calibración para Electroforesis de ADN
# --------------------------------------------------------------------------
# - Eje X: Distancia migrada en el gel de agarosa, en centímetros (cm). Se mide
#   desde el pozo de siembra hasta donde llegó cada banda de ADN.
# - Eje Y: Log10 del tamaño del fragmento. Es el logaritmo en base 10 del tamaño
#   en pares de bases (pb), por lo que es adimensional: un logaritmo no tiene
#   unidades. Un valor de 3,7 equivale a unos 5000 pb y un valor de 2,7 a unos
#   500 pb.
# - Lo que se aprecia: cuatro puntos que bajan de izquierda a derecha: el
#   Fragmento A (500 pb) migró 4,5 cm, el B (1000 pb) 3,5 cm, el C (2000 pb)
#   2,5 cm y el D (5000 pb) solo 1,5 cm. La línea recta del gráfico es la recta
#   de regresión ajustada con estos cuatro puntos, y tiene pendiente negativa.
# - Qué significa: en un gel de agarosa los fragmentos pequeños de ADN se mueven
#   más rápido y llegan más lejos, mientras que los grandes avanzan poco. Por
#   eso la recta permite estimar el tamaño en pares de bases de un fragmento
#   desconocido a partir de lo que migró: el script lo hace para una banda
#   a 3,0 cm.

# 2. Ecuación de la recta de calibración (regresión lineal)  
modelo <- lm(log10(Tamano) ~ Distancia, data = datos)  
coeficientes <- coef(modelo)  
cat("Ecuación de la recta de calibración:\n")  
cat("log10(Tamaño) =", round(coeficientes[1], 2), "+", round(coeficientes[2], 2), "* Distancia\n\n")  

# 3. Predicción del tamaño de un fragmento desconocido  
distancia_desconocida <- 3.0  # en cm  
log_tamano_predicho <- coeficientes[1] + coeficientes[2] * distancia_desconocida  
tamano_predicho <- 10^log_tamano_predicho  
cat("Tamaño estimado para un fragmento que migra", distancia_desconocida, "cm:", round(tamano_predicho, 2), "pb\n\n")  

# 4. Análisis de resultados  
cat("Análisis de resultados:\n")  
cat("Los fragmentos de ADN migran distancias diferentes debido a su tamaño.\n")  
cat("Los fragmentos más pequeños (menos pares de bases) migran más lejos en el gel,\n")  
cat("mientras que los fragmentos más grandes (más pares de bases) migran menos.\n")  


# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - En electroforesis de ADN, la distancia migrada (cm) depende del tamaño: los
#   fragmentos pequeños migran más lejos que los grandes.
# - Graficar el logaritmo del tamaño contra la distancia da una recta de
#   calibración: el eje Y es adimensional porque un logaritmo no tiene
#   unidades, y los tamaños se expresan en pares de bases (pb).
# - Con la ecuación de esa recta se estima el tamaño (pb) de un fragmento
#   desconocido midiendo solo cuánto migró en el gel.
# - La calibración de este ejemplo usa solo cuatro fragmentos, así que es una
#   recta aproximada para aprender el método, no una calibración de laboratorio.
