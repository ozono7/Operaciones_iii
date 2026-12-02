# ==========================================================================
# Extracción Líquido-Líquido
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Extracción de yodo de una solución acuosa usando tetracloruro de carbono (CCl₄)
# ==========================================================================


# Instalar y cargar librerías necesarias  
if (!require(ggplot2)) install.packages("ggplot2", dependencies = TRUE)  
library(ggplot2)  

# Datos del problema  
concentracion_inicial <- 0.8  # g/L de yodo en la fase acuosa  
volumen_acuoso <- 200         # mL de solución acuosa  
volumen_organico <- 50        # mL de tetracloruro de carbono (CCl₄)  
K <- 85                       # Relación de distribución (C_orgánico / C_acuoso)  

# Función para calcular la concentración en ambas fases  
calcular_concentraciones <- function(C_inicial, V_acuoso, V_organico, K) {  
  # Masa total de yodo en la fase acuosa inicial  
  masa_total <- C_inicial * V_acuoso / 1000  # Convertir mL a L  
  
  # Concentración en la fase acuosa después de la extracción  
  C_acuoso_final <- masa_total / (V_acuoso / 1000 + V_organico / 1000 * K)  
  
  # Concentración en la fase orgánica después de la extracción  
  C_organico_final <- K * C_acuoso_final  
  
  return(list(C_acuoso = C_acuoso_final, C_organico = C_organico_final))  
}  

# Aplicar la función  
resultados <- calcular_concentraciones(concentracion_inicial, volumen_acuoso, volumen_organico, K)  
C_acuoso_final <- resultados$C_acuoso  
C_organico_final <- resultados$C_organico  

# Calcular la eficiencia de extracción  
eficiencia <- (C_organico_final * volumen_organico / 1000) / (concentracion_inicial * volumen_acuoso / 1000) * 100  

# Crear un data frame para graficar  
datos <- data.frame(  
  Fase = c("Acuosa", "Orgánica"),  
  Concentracion = c(C_acuoso_final, C_organico_final)  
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
      legend.position     = "none",
      plot.margin         = margin(12, 16, 12, 12)
    )
}

# Gráfico de barras  
p <- ggplot(datos, aes(x = Fase, y = Concentracion, fill = Fase)) +
  geom_col(color = "#1A1A1A", width = 0.52, linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.4f g/L", Concentracion)), vjust = -0.45,
            color = "#1A1A1A", fontface = "bold", size = 3.6) +
  scale_fill_manual(values = c("Acuosa" = "#8E7CC3", "Orgánica" = "#FF1493")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "Concentración de Yodo después de la Extracción",
    subtitle = bquote("Extracción con" ~ CCl[4] ~ "|" ~ italic(C)[0] == .(concentracion_inicial) ~ "g/L |" ~ italic(K) == .(K) ~ "| Eficiencia =" ~ .(sprintf("%.2f", eficiencia)) * "%"),
    x = "Fase",
    y = expression(bold("Concentración, ") * bolditalic(C) * bold(" (g/L)"))
  ) +
  tema_publicacion()

# Mostrar gráfico
print(p)

# Guardar el gráfico
ggsave("ejemplo_09_yodo.png", plot = p, width = 8, height = 6, dpi = 300, bg = "white")


# --------------------------------------------------------------------------
# Interpretación: Concentración de Yodo después de la Extracción
# --------------------------------------------------------------------------
# - Eje X: Fase. No es un eje numérico: son dos categorías, la fase acuosa
#   (agua) y la fase orgánica (tetracloruro de carbono, CCl4). Cada barra es
#   una fase.
# - Eje Y: Concentración de yodo, en gramos por litro (g/L). La altura de cada
#   barra es la concentración que queda en esa fase tras la extracción.
# - Lo que se aprecia: la barra de la fase orgánica es muchísimo más alta que
#   la de la fase acuosa, que queda casi en cero. Casi todo el yodo se fue al
#   tetracloruro de carbono.
# - Qué significa: el tetracloruro de carbono extrae el yodo con mucha fuerza,
#   porque la relación de distribución K = 85 indica que, en equilibrio, la
#   concentración en la fase orgánica es 85 veces la de la fase acuosa. Con un
#   K tan grande, una sola extracción deja el agua prácticamente sin yodo, y la
#   eficiencia de extracción (en %) queda muy cerca del 100 %.

# Mostrar resultados en la consola  
cat("Concentración en la fase acuosa después de la extracción:", round(C_acuoso_final, 4), "g/L\n")  
cat("Concentración en la fase orgánica después de la extracción:", round(C_organico_final, 4), "g/L\n")  
cat("Eficiencia de extracción:", round(eficiencia, 2), "%\n")  

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - En una extracción líquido-líquido el soluto se reparte entre dos fases que
#   no se mezclan, y la relación de distribución K dice cuántas veces más
#   concentrado queda en una fase que en la otra (K es adimensional).
# - Cuando K es muy grande (aquí K = 85), casi todo el soluto pasa a la fase
#   orgánica en una sola extracción y la fase acuosa queda casi vacía.
# - Un gráfico de barras permite comparar de un vistazo la concentración final
#   en cada fase, en g/L, y la eficiencia de extracción (en %) resume el
#   resultado en un solo número.

