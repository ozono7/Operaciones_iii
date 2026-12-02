# ==========================================================================
# Simulación de Cromatografía de Intercambio Iónico
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Separar y analizar dos proteínas (Quimasa y Lactoperoxidasa)
# ==========================================================================


# Instalar y cargar librerías necesarias  
if (!require(ggplot2)) install.packages("ggplot2", dependencies = TRUE)  
library(ggplot2)  

# Parámetros de la columna cromatográfica  
L <- 30  # Longitud de la columna (cm)  
d <- 1.2  # Diámetro de la columna (cm)  

# Volúmenes de las fases: el volumen geométrico de la columna es
# V_columna = pi * (d/2)^2 * L = 33,93 mL, y las dos fases tienen que caber
# en él: V_m + V_s = V_columna. Los valores del archivo (50 mL y 15 mL)
# sumaban 65 mL, más que la columna. Se conservan su relación de fases
# (V_m / V_s = 50 / 15) y se escalan a la columna: V_m = 26,10 mL y
# V_s = 7,83 mL. La porosidad total es V_m / V_columna = 0,77.
V_columna <- pi * (d / 2)^2 * L  # Volumen geométrico de la columna (mL)
V_m <- V_columna * 10 / 13  # Volumen de la fase móvil (mL)
V_s <- V_columna * 3 / 13  # Volumen de la fase estacionaria (mL)

# Tiempo muerto de la columna: lo que tarda en salir un compuesto no retenido.
# Es un dato del problema (1 min): no se puede deducir de V_m, porque para
# eso haría falta el caudal de fase móvil, que el archivo no indica. Por la
# relación estándar t_M = V_m / F, ese dato equivale a un caudal
# F = V_m / t_M = 26,10 mL/min.
t_M <- 1  # Tiempo muerto (min)
caudal <- V_m / t_M  # Caudal de fase móvil que corresponde a t_M (mL/min)

# Datos de las proteínas  
tR_Quimasa <- 8  # Tiempo de retención de la Quimasa (min)  
W_Quimasa <- 1.2  # Ancho de pico de la Quimasa (min)  
tR_Lactoperoxidasa <- 11  # Tiempo de retención de la Lactoperoxidasa (min)  
W_Lactoperoxidasa <- 1.8  # Ancho de pico de la Lactoperoxidasa (min)  

# Cálculos  
# 1. Factor de retención (k) para cada proteína  
# El factor de retención es k = (t_R - t_M) / t_M, con t_M el tiempo muerto.
k_Quimasa <- (tR_Quimasa - t_M) / t_M  
k_Lactoperoxidasa <- (tR_Lactoperoxidasa - t_M) / t_M  

# 2. Resolución (R) entre las dos proteínas  
R <- 2 * (tR_Lactoperoxidasa - tR_Quimasa) / (W_Quimasa + W_Lactoperoxidasa)  

# 3. Número de platos teóricos (N) para cada proteína  
N_Quimasa <- 16 * (tR_Quimasa / W_Quimasa)^2  
N_Lactoperoxidasa <- 16 * (tR_Lactoperoxidasa / W_Lactoperoxidasa)^2  

# 4. Altura equivalente a un plato teórico (HETP) para cada proteína  
HETP_Quimasa <- L / N_Quimasa  
HETP_Lactoperoxidasa <- L / N_Lactoperoxidasa  

# Mostrar resultados en la consola  
cat("----------------------------------------\n")  
cat("Resultados de la simulación cromatográfica\n")  
cat("----------------------------------------\n")  
cat("Volumen geométrico de la columna:", round(V_columna, 2), "mL\n")
cat("Volumen de la fase móvil (V_m):", round(V_m, 2), "mL\n")
cat("Volumen de la fase estacionaria (V_s):", round(V_s, 2), "mL\n")
cat("Caudal de fase móvil (V_m / t_M):", round(caudal, 2), "mL/min\n\n")
cat("Factor de retención (k) para la Quimasa:", round(k_Quimasa, 2), "\n")  
cat("Factor de retención (k) para la Lactoperoxidasa:", round(k_Lactoperoxidasa, 2), "\n\n")  
cat("Resolución (R) entre las dos proteínas:", round(R, 2), "\n")  
cat("Nota: Una resolución > 1.5 indica una buena separación.\n\n")  
cat("Número de platos teóricos (N) para la Quimasa:", round(N_Quimasa, 2), "\n")  
cat("Número de platos teóricos (N) para la Lactoperoxidasa:", round(N_Lactoperoxidasa, 2), "\n\n")  
cat("Altura equivalente a un plato teórico (HETP) para la Quimasa:", round(HETP_Quimasa, 2), "cm\n")  
cat("Altura equivalente a un plato teórico (HETP) para la Lactoperoxidasa:", round(HETP_Lactoperoxidasa, 2), "cm\n\n")  

# Simulación de los picos cromatográficos  
tiempo <- seq(0, 20, by = 0.1)  # Tiempo en minutos  
intensidad_Quimasa <- dnorm(tiempo, mean = tR_Quimasa, sd = W_Quimasa / 4)  
intensidad_Lactoperoxidasa <- dnorm(tiempo, mean = tR_Lactoperoxidasa, sd = W_Lactoperoxidasa / 4)  

# Crear un data frame para graficar  
datos <- data.frame(  
  Tiempo = tiempo,  
  Quimasa = intensidad_Quimasa,  
  Lactoperoxidasa = intensidad_Lactoperoxidasa  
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

# Graficar los picos cromatográficos  
p <- ggplot(datos, aes(x = Tiempo)) +
  geom_area(aes(y = Quimasa), fill = "#8E7CC3", alpha = 0.25) +
  geom_area(aes(y = Lactoperoxidasa), fill = "#FF6B00", alpha = 0.22) +
  geom_line(aes(y = Quimasa, color = "Quimasa"), linewidth = 1.3) +
  geom_line(aes(y = Lactoperoxidasa, color = "Lactoperoxidasa"), linewidth = 1.3) +
  scale_color_manual(values = c("Quimasa" = "#5E4396", "Lactoperoxidasa" = "#FF6B00")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Picos Cromatográficos de Quimasa y Lactoperoxidasa",
    subtitle = bquote("Cromatografía de intercambio iónico |" ~ italic(R) == .(sprintf("%.2f", R)) ~ "(buena separación," ~ italic(R) > 1.5 * ")"),
    x = expression(bold("Tiempo de elución, ") * bolditalic(t) * bold(" (min)")),
    y = "Intensidad relativa",
    color = NULL
  ) +
  tema_publicacion()

# Mostrar gráfico
print(p)

# Guardar el gráfico
ggsave("ejemplo_23_quimasa_lactoperoxidasa.png", plot = p, width = 8, height = 6, dpi = 300, bg = "white")

# --------------------------------------------------------------------------
# Interpretación: Picos Cromatográficos de Quimasa y Lactoperoxidasa
# --------------------------------------------------------------------------
# - Eje X: Tiempo, en minutos (min). La Quimasa sale a los 8 min y la
#   Lactoperoxidasa a los 11 min.
# - Eje Y: Intensidad. La unidad no está especificada en el archivo: es un
#   valor relativo de altura del pico, calculado con la función de densidad
#   normal (dnorm), que solo sirve para comparar los picos entre sí, no es una
#   señal medida en unidades físicas.
# - Lo que se aprecia: dos picos en forma de campana bien separados. El pico de
#   la Quimasa es más alto y estrecho (ancho de 1,2 min) y el de la
#   Lactoperoxidasa es más bajo y ancho (ancho de 1,8 min). Entre sus máximos
#   hay 3 minutos y las bases apenas se tocan.
# - Qué significa: la separación es buena. Con los datos del archivo, la
#   resolución es R = 2,0, por encima de 1,5, que es el valor que el propio
#   script indica como buena separación. La Lactoperoxidasa se retiene más
#   (sale después) que la Quimasa en esta columna de intercambio iónico.

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - En un cromatograma, cada pico es un compuesto: su posición en el eje del
#   tiempo (min) es su tiempo de retención y su ancho (min) dice qué tan
#   disperso sale de la columna.
# - La resolución R es adimensional y compara la distancia entre dos picos con
#   sus anchos: con R = 2,0 (mayor que 1,5) la separación de Quimasa y
#   Lactoperoxidasa es buena.
# - El número de platos teóricos N (adimensional) y la altura equivalente HETP
#   (en cm) miden la eficiencia de la columna: más platos y menor HETP
#   significan picos más estrechos y mejor separación.
# - Los volúmenes de las fases caben en la columna: V_m + V_s = V_columna
#   (volumen geométrico pi por (d/2)^2 por L). El tiempo muerto es
#   t_M = V_m / F: como el archivo no da el caudal, t_M = 1 min es un dato
#   del problema y el caudal que le corresponde es V_m / t_M = 26,10 mL/min.
# - La intensidad del eje Y es un valor relativo sin unidad especificada en el
#   archivo: sirve para comparar los picos, no es una concentración medida.
