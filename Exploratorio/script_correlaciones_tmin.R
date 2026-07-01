# =============================================================================
# Exploración de correlaciones: sst y acidez vs. variables tmin
# Paquete: GGally (extensión de ggplot2)
# Datos: tmin.csv
# =============================================================================

# --- 0. Paquetes ---------------------------------------------------------------
library(GGally)
library(ggplot2)
library(dplyr)

# --- 1. Rutas ------------------------------------------------------------------
DIR_SCRIPT <- "c:/Repositorios/citrus/Exploratorio"
DIR_DATOS  <- "c:/Repositorios/citrus"

# --- 2. Carga de datos ---------------------------------------------------------
ruta_csv <- file.path(DIR_DATOS, "tmin.csv")

df <- read.csv2(ruta_csv,
                sep       = ";",
                dec       = ".",
                header    = TRUE,
                encoding  = "UTF-8",
                check.names = FALSE)   # preserva nombres con guiones

# Vista rápida
cat("Dimensiones:", nrow(df), "filas x", ncol(df), "columnas\n")
cat("Variables disponibles:\n")
print(names(df))

# --- 2. Selección de columnas --------------------------------------------------
# Variables tmin: todas las columnas cuyo nombre empieza con "tmin"
vars_tmin <- names(df)[startsWith(names(df), "tmin")]
cat("\nVariables tmin encontradas:", length(vars_tmin), "\n")
print(vars_tmin)

# Convertir a numérico (por si quedaron como chr)
df <- df %>%
  mutate(across(all_of(c("sst", "acidez", vars_tmin)), as.numeric))

# --- 3. Paleta y tema común ----------------------------------------------------
tema_base <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13, hjust = 0.5),
    plot.subtitle    = element_text(size = 10,  hjust = 0.5, color = "grey40"),
    strip.text       = element_text(size = 8,   face = "bold"),
    axis.text        = element_text(size = 7),
    panel.grid.minor = element_blank()
  )

# Función para etiquetar la correlación en el panel superior
upper_cor <- function(data, mapping, method = "pearson", ...) {
  x <- eval_data_col(data, mapping$x)
  y <- eval_data_col(data, mapping$y)
  r <- cor(x, y, use = "complete.obs", method = method)
  ggally_text(
    label   = sprintf("r = %.2f", r),
    mapping = aes(),
    xP = 0.5, yP = 0.5,
    size  = 3.5,
    color = ifelse(abs(r) >= 0.6, "#c0392b",
            ifelse(abs(r) >= 0.3, "#e67e22", "#2c3e50"))
  ) +
    theme_void()
}

# =============================================================================
# BLOQUE A — sst vs. variables tmin
# =============================================================================
cat("\n--- Generando gráfico: sst vs. tmin ---\n")

df_sst <- df %>% select(sst, all_of(vars_tmin))

gg_sst <- ggpairs(
  data         = df_sst,
  columns      = 1:ncol(df_sst),
  columnLabels = c("sst", vars_tmin),
  title        = "Correlaciones: SST vs. temperaturas mínimas (tmin)",
  # Panel inferior: scatterplot con línea de regresión lineal e IC
  lower = list(
    continuous = wrap("smooth",
                      method    = "lm",
                      se        = TRUE,
                      color     = "#2980b9",
                      fill      = "#aed6f1",
                      alpha     = 0.25,
                      linewidth = 0.8)
  ),
  # Panel superior: coeficiente de Pearson coloreado
  upper = list(
    continuous = upper_cor
  ),
  # Diagonal: densidad
  diag = list(
    continuous = wrap("densityDiag",
                      fill  = "#2980b9",
                      alpha = 0.35,
                      color = "#1a5276")
  ),
  progress = FALSE
) +
  tema_base +
  labs(subtitle = "Panel inferior: regresión lineal (IC 95%)  |  Panel superior: r de Pearson")

print(gg_sst)

# Guardar PNG
ggsave(
  filename = file.path(DIR_SCRIPT, "correlaciones_sst_tmin.png"),
  plot   = gg_sst,
  width  = 14, height = 12, dpi = 150, bg = "white"
)
cat("✔ Guardado: Exploratorio/correlaciones_sst_tmin.png\n")

# =============================================================================
# BLOQUE B — acidez vs. variables tmin
# =============================================================================
cat("\n--- Generando gráfico: acidez vs. tmin ---\n")

df_acidez <- df %>% select(acidez, all_of(vars_tmin))

gg_acidez <- ggpairs(
  data         = df_acidez,
  columns      = 1:ncol(df_acidez),
  columnLabels = c("acidez", vars_tmin),
  title        = "Correlaciones: Acidez vs. temperaturas mínimas (tmin)",
  lower = list(
    continuous = wrap("smooth",
                      method    = "lm",
                      se        = TRUE,
                      color     = "#8e44ad",
                      fill      = "#d7bde2",
                      alpha     = 0.25,
                      linewidth = 0.8)
  ),
  upper = list(
    continuous = upper_cor
  ),
  diag = list(
    continuous = wrap("densityDiag",
                      fill  = "#8e44ad",
                      alpha = 0.35,
                      color = "#6c3483")
  ),
  progress = FALSE
) +
  tema_base +
  labs(subtitle = "Panel inferior: regresión lineal (IC 95%)  |  Panel superior: r de Pearson")

print(gg_acidez)

# Guardar PNG
ggsave(
  filename = file.path(DIR_SCRIPT, "correlaciones_acidez_tmin.png"),
  plot   = gg_acidez,
  width  = 14, height = 12, dpi = 150, bg = "white"
)
cat("✔ Guardado: Exploratorio/correlaciones_acidez_tmin.png\n")

# =============================================================================
# BLOQUE C — Tabla resumen de correlaciones (r de Pearson)
# =============================================================================
cat("\n--- Tabla resumen de correlaciones (Pearson) ---\n")

resumen <- data.frame(
  variable_tmin = vars_tmin,
  r_sst    = sapply(vars_tmin, function(v)
               round(cor(df$sst,    df[[v]], use = "complete.obs"), 3)),
  r_acidez = sapply(vars_tmin, function(v)
               round(cor(df$acidez, df[[v]], use = "complete.obs"), 3)),
  row.names = NULL
)

resumen <- resumen %>%
  mutate(
    sig_sst    = ifelse(abs(r_sst)    >= 0.6, "***",
                 ifelse(abs(r_sst)    >= 0.4, "**",
                 ifelse(abs(r_sst)    >= 0.2, "*", ""))),
    sig_acidez = ifelse(abs(r_acidez) >= 0.6, "***",
                 ifelse(abs(r_acidez) >= 0.4, "**",
                 ifelse(abs(r_acidez) >= 0.2, "*", "")))
  ) %>%
  arrange(desc(abs(r_sst)))

print(resumen, row.names = FALSE)

cat("\nReferencia: |r| >= 0.6 = alta (***), >= 0.4 = moderada (**), >= 0.2 = débil (*)\n")
