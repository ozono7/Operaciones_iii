# ==========================================================================
# Carta psicrométrica en R
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Cálculo y graficación de propiedades psicrométricas del aire húmedo con R.
# ==========================================================================


# Cargar librerías
library(psychrolib)  # Para cálculos psicrométricos
library(ggplot2)     # Para crear gráficos

# Establecer el sistema de unidades
SetUnitSystem("SI")  # Usar unidades del Sistema Internacional (SI)

# ---------------------- Paso 1: Obtener las humedades absolutas inicial y final ----------------------

# Datos de entrada
Tdb1 <- 20  # Temperatura de bulbo seco inicial en °C
HR1 <- 0.30  # Humedad relativa inicial (30%)
Tdb2 <- 25  # Temperatura de bulbo seco final en °C
HR2 <- 0.60  # Humedad relativa final (60%)
P_atm <- 101325  # Presión atmosférica en Pa

# Obtener humedad absoluta inicial y final (kg vapor/kg aire seco)
W1 <- GetHumRatioFromRelHum(Tdb1, HR1, P_atm)  # Humedad absoluta inicial
W2 <- GetHumRatioFromRelHum(Tdb2, HR2, P_atm)  # Humedad absoluta final

# Convertir de kg/kg a g/kg
W1_g <- W1 * 1000  # Humedad absoluta inicial en g/kg
W2_g <- W2 * 1000  # Humedad absoluta final en g/kg

cat("Humedad absoluta inicial (W1):", W1_g, "g/kg\n")
cat("Humedad absoluta final (W2):", W2_g, "g/kg\n")

# ---------------------- Paso 2: Calcular la cantidad de agua agregada ----------------------

# Caudal volumétrico de aire
Q_aire <- 5000  # m³/h

# Densidad del aire a temperatura media (~1.2 kg/m³)
densidad_aire <- 1.2  # kg/m³

# Flujo másico de aire
m_aire <- Q_aire * densidad_aire  # kg/h

# Agua agregada (kg/h)
agua_agregada <- m_aire * (W2 - W1)  # Cantidad de agua agregada al aire

cat("Flujo de agua agregada:", agua_agregada, "kg/h\n")

# ---------------------- Paso 3: Calcular la energía térmica requerida ----------------------

# Calcular entalpía inicial y final (kJ/kg)
h1 <- 1.006 * Tdb1 + W1 * (2501 + 1.86 * Tdb1)  # Entalpía inicial
h2 <- 1.006 * Tdb2 + W2 * (2501 + 1.86 * Tdb2)  # Entalpía final

# Energía térmica requerida (kJ/h)
Q_total_kJ <- m_aire * (h2 - h1)  # Energía térmica en kJ/h

# Convertir a kW
Q_total_kW <- Q_total_kJ / 3600  # Energía térmica en kW

cat("Energía térmica requerida:", Q_total_kW, "kW\n")

# ---------------------- Paso 4: Graficar los resultados ----------------------

# Generar datos para el diagrama psicrométrico
Tdb_seq <- seq(-10, 50, by = 1)  # Rango de temperaturas de bulbo seco

# Curva de saturación (100% HR)
HR_values <- seq(0.1, 1, by = 0.1)  # Valores de humedad relativa
df_hr <- expand.grid(Tdb = Tdb_seq, HR = HR_values)  # Dataframe para almacenar los datos
df_hr$W <- mapply(function(T, HR) GetHumRatioFromRelHum(T, HR, P_atm), df_hr$Tdb, df_hr$HR) * 1000  # Humedad absoluta en g/kg
df_saturacion <- subset(df_hr, HR == 1)  # Curva de saturación (HR = 100%)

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
      legend.position     = "right",
      plot.margin         = margin(12, 16, 12, 12)
    )
}

paleta_hr <- colorRampPalette(c("#C5B4E3", "#8E7CC3", "#5E4396", "#FF6B00", "#E63946"))(length(HR_values))

# Crear gráfico
p <- ggplot() +
  # Líneas de humedad relativa
  geom_line(data = df_hr, aes(x = Tdb, y = W, group = HR, color = factor(HR * 100)), linewidth = 0.75) +
  
  # Curva de saturación
  geom_line(data = df_saturacion, aes(x = Tdb, y = W), color = "#5E4396", linewidth = 1.4) +
  
  # Proceso de humidificación
  geom_segment(aes(x = Tdb1, y = W1_g, xend = Tdb2, yend = W2_g),
               arrow = arrow(length = unit(0.28, "cm"), type = "closed"),
               color = "#1A1A1A", linewidth = 1.05) +
  
  # Puntos inicial y final
  geom_point(aes(x = Tdb1, y = W1_g), shape = 21, fill = "#8E7CC3", color = "#1A1A1A", size = 4, stroke = 0.8) +
  geom_point(aes(x = Tdb2, y = W2_g), shape = 21, fill = "#E63946", color = "#1A1A1A", size = 4, stroke = 0.8) +
  
  # Etiquetas
  geom_text(aes(x = Tdb1, y = W1_g, label = "Inicio"), vjust = 1.8, hjust = 0.7,
            color = "#5E4396", fontface = "bold", size = 3.8) +
  geom_text(aes(x = Tdb2, y = W2_g, label = "Final"), vjust = -1.2, hjust = 0.3,
            color = "#E63946", fontface = "bold", size = 3.8) +
  
  # Paleta y estilos del gráfico
  scale_color_manual(values = paleta_hr) +
  labs(
    title = "Proceso de Humidificación en el Diagrama Psicrométrico",
    subtitle = bquote("De" ~ .(Tdb1) * degree * "C (30% HR) a" ~ .(Tdb2) * degree * "C (60% HR) |" ~ italic(P)[atm] == "101.3 kPa"),
    x = expression(bold("Temperatura de bulbo seco, ") * bolditalic(T)[bold("bs")] * bold(" (" * degree * "C)")),
    y = expression(bold("Humedad absoluta, ") * bolditalic(W) * bold(" (g vapor / kg aire seco)")),
    color = "HR (%)"
  ) +
  tema_publicacion()

# Mostrar gráfico
print(p)

# Guardar el gráfico
ggsave("ejemplo_06_carta_psicrometrica.png", plot = p, width = 8, height = 6, dpi = 300, bg = "white")

# --------------------------------------------------------------------------
# Interpretación: Proceso de Humidificación en el Diagrama Psicrométrico
# --------------------------------------------------------------------------
# - Eje X: Temperatura de bulbo seco, en grados Celsius (°C). Es la temperatura
#   del aire medida con un termómetro común; va de -10 °C a 50 °C.
# - Eje Y: Humedad absoluta, en gramos de vapor de agua por kilogramo de aire
#   seco (g/kg). Indica cuánta agua lleva cada kilogramo de aire seco.
# - Color (leyenda): Humedad relativa, en porcentaje (%). Es adimensional: es
#   el cociente entre la humedad que tiene el aire y la máxima que podría
#   tener a esa temperatura. La curva azul gruesa de arriba es la saturación
#   (100 % de humedad relativa): por encima de ella el aire ya no admite más
#   vapor y el agua se condensaría.
# - Lo que se aprecia: una flecha negra va del punto azul "Inicio" (20 °C y
#   30 % de humedad relativa) al punto rojo "Final" (25 °C y 60 % de humedad
#   relativa). La flecha sube y avanza hacia la derecha, cruzando líneas de
#   humedad relativa cada vez mayores.
# - Qué significa: el aire se calienta y a la vez se le agrega agua: aumenta
#   su temperatura y su humedad absoluta al mismo tiempo. Por eso el proceso
#   necesita energía térmica (el script calcula cuántos kW) y un aporte de
#   agua (cuántos kg/h).

# --------------------------------------------------------------------------
# Qué aprendimos
# --------------------------------------------------------------------------
# - La carta psicrométrica relaciona temperatura, humedad absoluta y humedad
#   relativa del aire húmedo: con dos de estas propiedades se ubica un punto
#   y se leen las demás.
# - La humedad absoluta se expresa en g de vapor/kg de aire seco, y la humedad
#   relativa es un porcentaje adimensional (0-100 %).
# - Humidificar el aire es calentarlo y agregarle agua a la vez: la flecha del
#   proceso sube (más humedad) y avanza a la derecha (más temperatura).
# - Para dimensionar el proceso hay que calcular cuánta agua se agrega (kg/h)
#   y cuánta energía térmica se necesita (kW).
# - Un gráfico claro y bien presentado se lee por sus ejes: primero se
#   identifican las variables y sus unidades, y después el patrón.

