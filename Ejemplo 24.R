# ==========================================================================
# Electroforesis de Proteínas (SDS-PAGE)
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Analizar la migración de proteínas en un gel de poliacrilamida
# ==========================================================================


# Instalar y cargar librerías necesarias  
if (!require(ggplot2)) install.packages("ggplot2", dependencies = TRUE)  
library(ggplot2)  

# Datos del problema  
proteinas <- c("Albúmina", "Citocromo C", "Mioglobina")  
peso_molecular <- c(66, 12, 17)  # en kDa  
distancia_migrada <- c(2.5, 6.0, 5.0)  # en cm  

# Crear un data frame con los datos  
datos <- data.frame(  
  Proteina = proteinas,  
  Peso_Molecular = peso_molecular,  
  Distancia = distancia_migrada  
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

r2_cal <- summary(lm(log10(Peso_Molecular) ~ Distancia, data = datos))$r.squared

# 1. Gráfica de calibración (log(Peso Molecular) vs. Distancia Migrada)  
p <- ggplot(datos, aes(x = Distancia, y = log10(Peso_Molecular))) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#FF1493", linewidth = 1.2) +
  geom_point(shape = 21, size = 3.8, fill = "#8E7CC3", color = "#1A1A1A", stroke = 0.85) +
  geom_text(aes(label = paste0(Proteina, " (", Peso_Molecular, " kDa)")),
            nudge_x = 0.14, nudge_y = 0.025, hjust = 0,
            color = "#1A1A1A", fontface = "bold", size = 3.3) +
  scale_x_continuous(limits = c(2.2, 7.5)) +
  scale_y_continuous(expand = expansion(mult = c(0.14, 0.14))) +
  labs(
    title = "Gráfica de Calibración para Electroforesis SDS-PAGE",
    subtitle = bquote("Ajuste lineal de" ~ log[10] * "(Peso molecular) frente a distancia migrada (" * italic(R)^2 == .(sprintf("%.4f", r2_cal)) * ")"),
    x = "Distancia migrada (cm)",
    y = expression(bold(log[10]) * bold("(Peso molecular, kDa)"))
  ) +
  tema_publicacion()

# Mostrar gráfico
print(p)

# Guardar el gráfico
ggsave("ejemplo_24_sds_page.png", plot = p, width = 8, height = 6, dpi = 300, bg = "white")


# --------------------------------------------------------------------------
# Interpretación: Gráfica de Calibración para Electroforesis SDS-PAGE
# --------------------------------------------------------------------------
# - Eje X: Distancia migrada en el gel, en centímetros (cm). Se mide desde el
#   punto de siembra hasta donde llegó cada banda de proteína.
# - Eje Y: Log10 del peso molecular. Es el logaritmo en base 10 del peso
#   molecular (los datos están en kilodaltons, kDa), por lo que es adimensional:
#   un logaritmo no tiene unidades. Un valor de 1,8 equivale a unos 66 kDa y un
#   valor de 1,1 a unos 12 kDa.
# - Lo que se aprecia: tres puntos que bajan de izquierda a derecha: la
#   Albúmina (66 kDa) migró solo 2,5 cm, la Mioglobina (17 kDa) migró 5,0 cm y
#   el Citocromo C (12 kDa) llegó más lejos, 6,0 cm. La línea recta del gráfico
#   es la recta de regresión ajustada con estos tres puntos, y tiene pendiente
#   negativa.
# - Qué significa: en SDS-PAGE las proteínas pequeñas atraviesan mejor los poros
#   del gel y migran más lejos, mientras que las grandes se quedan atrás. Por
#   eso la recta permite estimar el peso molecular de una proteína desconocida
#   a partir de lo que migra: el script lo hace para una banda a 4,2 cm.

# 2. Ecuación de la recta de calibración (regresión lineal)  
modelo <- lm(log10(Peso_Molecular) ~ Distancia, data = datos)  
coeficientes <- coef(modelo)  
cat("Ecuación de la recta de calibración:\n")  
cat("log10(Peso Molecular) =", round(coeficientes[1], 2), "+", round(coeficientes[2], 2), "* Distancia\n\n")  

# 3. Predicción del peso molecular para una proteína desconocida  
distancia_desconocida <- 4.2  # en cm  
log_peso_predicho <- coeficientes[1] + coeficientes[2] * distancia_desconocida  
peso_predicho <- 10^log_peso_predicho  
cat("Peso molecular estimado para una proteína que migra", distancia_desconocida, "cm:", round(peso_predicho, 2), "kDa\n\n")  

# 4. Análisis de resultados  
cat("Análisis de resultados:\n")  
cat("Las proteínas migran distancias diferentes debido a su tamaño molecular.\n")  
cat("Las proteínas más pequeñas (menor peso molecular) migran más lejos en el gel,\n")  
cat("mientras que las proteínas más grandes (mayor peso molecular) migran menos.\n")  


# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - En SDS-PAGE, la distancia migrada (cm) depende del tamaño: las proteínas
#   pequeñas migran más lejos que las grandes.
# - Graficar el logaritmo del peso molecular contra la distancia da una recta
#   de calibración: el eje Y es adimensional porque un logaritmo no tiene
#   unidades, y los pesos se expresan en kDa.
# - Con la ecuación de esa recta se estima el peso molecular (kDa) de una
#   proteína desconocida midiendo solo cuánto migró en el gel.
# - La calibración de este ejemplo usa solo tres proteínas, así que es una
#   recta aproximada para aprender el método, no una calibración de laboratorio.
