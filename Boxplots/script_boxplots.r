#Scaterplots
library(ggplot2)
library(dplyr)
library(grid)

base_theme <- theme_minimal() +
  theme(
    axis.line = element_line(color = "black", size = 0.8),
    axis.ticks = element_line(color = "black", size = 0.8),
    axis.text = element_text(color = "black")
  )

#possible_paths <- c("Boxplots/ensayo_pi.csv", "boxplots/ensayo_pi.csv", "ensayo_pi.csv")
#found <- possible_paths[file.exists(possible_paths)]
#if (length(found) == 0) {
  stop(paste0("No se encontró 'ensayo_pi.csv' en ninguna de las rutas esperadas: ", paste(possible_paths, collapse = ", ")))
}
#datos_path <- found[1]
#message(paste0("Leyendo datos desde: ", datos_path))
#
datos <- read.csv(file = "C:/Repositorios/citrus/Boxplots/ensayo_pi.csv", header=TRUE, sep=";", dec = ".")
# Filtrar solo los portainjertos relevantes: 75AB y troyer
datos <- datos %>%
  filter(pi %in% c("75AB", "troyer"))
datos

datos <- datos %>%
  mutate(
    pp_ja_f = factor(pp_ja, levels = sort(unique(pp_ja))),
    pp_em_f = factor(pp_em, levels = sort(unique(pp_em))),
    tmax_f = factor(tmax, levels = sort(unique(tmax))),
    tmin_f = factor(tmin, levels = sort(unique(tmin)))
  )
datos %>% plot

#Tabla con promedios por portainjerto
resumen <- datos %>%
  group_by(pi, fecha) %>%
  summarise(
    across(c(jugo, ratio, sst, acidez),
        list (mean = ~mean(.x, na.rm = TRUE), 
        sd = ~sd(.x, na.rm = TRUE))),
    pp_mean = mean(pp_ja, na.rm = TRUE),
    pp_mean_em = mean(pp_em, na.rm = TRUE),
    tmax_mean = mean(tmax, na.rm = TRUE),
    tmin_mean = mean(tmin, na.rm = TRUE)
  )
print(resumen)
write.table(resumen, file = "C://Repositorios/citrus/Boxplots/resumen.csv", row.names = FALSE, sep = ";", dec = ".", col.names = TRUE)


###BOXPLOTS DE SST####
##Boxplot de SST por precipitación y portainjerto — boxplots desfasados por `pi`

sst_pp_ja_plot <- ggplot(datos, aes(x=pp_ja_f, y=sst, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.3), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1.5, shape=18) +
  labs(title="SST por pp_ja y portainjerto (boxplot)", x="pp_ja", y="SST") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

sst_pp_em_plot <- ggplot(datos, aes(x=pp_em_f, y=sst, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.3), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1, shape=18) +
  labs(title="SST por pp_em y portainjerto (boxplot)", x="pp_em", y="SST") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Boxplot con x = tmax
sst_tmax_plot <- ggplot(datos, aes(x=factor(tmax), y=sst, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.3), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1, shape=18) +
  labs(title="SST por tmax y portainjerto (boxplot)", x="tmax", y="SST") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Boxplot con x = tmin
sst_tmin_plot <- ggplot(datos, aes(x=factor(tmin), y=sst, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.3), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1, shape=18) +
  labs(title="SST por tmin y portainjerto (boxplot)", x="tmin", y="SST") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(sst_pp_ja_plot)
print(sst_pp_em_plot)
print(sst_tmax_plot)
print(sst_tmin_plot)

# Combinar los cuatro gráficos en una cuadrícula 2x2
if (!requireNamespace("gridExtra", quietly = TRUE)) {
  install.packages("gridExtra", repos = "https://cloud.r-project.org")
}
library(gridExtra)
combined_sst <- arrangeGrob(
  sst_pp_ja_plot,
  sst_pp_em_plot,
  sst_tmax_plot,
  sst_tmin_plot,
  ncol = 2,
  top = grid::textGrob("SST: pp (superior) y tmax/tmin (inferior)", gp = grid::gpar(fontsize = 14, fontface = "bold"))
)
ggsave("C://Repositorios/citrus/Boxplots/sst_combined.png", combined_sst, width = 14, height = 12, dpi = 300)

### SCATTER PLOTS SST CONTINUALES ###
sst_pp_em_scatter <- ggplot(datos, aes(x = pp_em, y = sst, color = pi)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE, aes(group = pi), linetype = "dashed") +
  labs(title = "SST vs pp_em por portainjerto (scatter)", x = "pp_em", y = "SST") +
  base_theme

sst_tmax_scatter <- ggplot(datos, aes(x = tmax, y = sst, color = pi)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE, aes(group = pi), linetype = "dashed") +
  labs(title = "SST vs tmax por portainjerto (scatter)", x = "tmax", y = "SST") +
  base_theme

sst_tmin_scatter <- ggplot(datos, aes(x = tmin, y = sst, color = pi)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE, aes(group = pi), linetype = "dashed") +
  labs(title = "SST vs tmin por portainjerto (scatter)", x = "tmin", y = "SST") +
  base_theme

combined_sst_scatter <- arrangeGrob(
  sst_pp_em_scatter,
  sst_tmax_scatter,
  sst_tmin_scatter,
  ncol = 1,
  top = grid::textGrob("SST: dispersion vs pp_em, tmax y tmin", gp = grid::gpar(fontsize = 14, fontface = "bold"))
)
ggsave("C://Repositorios/citrus/Boxplots/sst_scatter_combined.png", combined_sst_scatter, width = 10, height = 15, dpi = 300)

### PLOTS DE ACIDEZ #
# Acidez vs pp_ja (continuo)
acidez_pp_ja_plot <- ggplot(datos, aes(x=factor(pp_ja), y=acidez, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.8), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1, shape=18) +
  labs(title="Acidez por pp_ja y portainjerto (boxplot)", x="pp_ja", y="Acidez") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Acidez vs pp_em (continuo)
acidez_pp_em_plot <- ggplot(datos, aes(x=factor(pp_em), y=acidez, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.8), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1, shape=18) +
  labs(title="Acidez por pp_em y portainjerto (boxplot)", x="pp_em", y="Acidez") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Acidez vs tmax (boxplot)
acidez_tmax_plot <- ggplot(datos, aes(x=factor(tmax), y=acidez, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.8), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1, shape=18) +
  labs(title = "Acidez por tmax y portainjerto (boxplot)", x = "tmax", y = "Acidez") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Acidez vs tmin (boxplot)
acidez_tmin_plot <- ggplot(datos, aes(x=factor(tmin), y=acidez, fill=pi)) +
  geom_boxplot(position=position_dodge(width=0.8), width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", position=position_dodge(width=0.3), color="black", size=1, shape=18) +
  labs(title = "Acidez por tmin y portainjerto (boxplot)", x = "tmin", y = "Acidez") +
  base_theme +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Combinar los cuatro gráficos en una cuadrícula 2x2 (pp arriba, tmax/tmin abajo)
combined_acidez <- arrangeGrob(
  acidez_pp_ja_plot,
  acidez_pp_em_plot,
  acidez_tmax_plot,
  acidez_tmin_plot,
  ncol = 2,
  top = grid::textGrob("Acidez: pp (superior) y tmax/tmin (inferior)", gp = grid::gpar(fontsize = 14, fontface = "bold"))
)
ggsave("C://Repositorios/citrus/Boxplots/acidez_combined.png", combined_acidez, width = 14, height = 12, dpi = 300)

### SCATTER PLOTS ACIDEZ CONTINUALES ###
acidez_pp_em_scatter <- ggplot(datos, aes(x = pp_em, y = acidez, color = pi)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE, aes(group = pi), linetype = "dashed") +
  labs(title = "Acidez vs pp_em por portainjerto (scatter)", x = "pp_em", y = "Acidez") +
  base_theme

acidez_tmax_scatter <- ggplot(datos, aes(x = tmax, y = acidez, color = pi)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE, aes(group = pi), linetype = "dashed") +
  labs(title = "Acidez vs tmax por portainjerto (scatter)", x = "tmax", y = "Acidez") +
  base_theme

acidez_tmin_scatter <- ggplot(datos, aes(x = tmin, y = acidez, color = pi)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE, aes(group = pi), linetype = "dashed") +
  labs(title = "Acidez vs tmin por portainjerto (scatter)", x = "tmin", y = "Acidez") +
  base_theme

combined_acidez_scatter <- arrangeGrob(
  acidez_pp_em_scatter,
  acidez_tmax_scatter,
  acidez_tmin_scatter,
  ncol = 1,
  top = grid::textGrob("Acidez: dispersion vs pp_em, tmax y tmin", gp = grid::gpar(fontsize = 14, fontface = "bold"))
)
ggsave("C://Repositorios/citrus/Boxplots/acidez_scatter_combined.png", combined_acidez_scatter, width = 10, height = 15, dpi = 300)

### RESUMEN (+SE) CON RECTA DE REGRESION ###
plot_summary_with_regression <- function(data, predictor, response, x_label, y_label, filename) {
  summary_df <- data %>%
    group_by(pi, predictor_value = .data[[predictor]]) %>%
    summarise(
      mean_value = mean(.data[[response]], na.rm = TRUE),
      se = sd(.data[[response]], na.rm = TRUE) / sqrt(n()),
      .groups = "drop"
    )

  p <- ggplot(data, aes_string(x = predictor, y = response, color = "pi")) +
    geom_point(alpha = 0.35, size = 2) +
    geom_smooth(method = "lm", se = FALSE, aes(group = pi), linetype = "dashed") +
    geom_errorbar(
      data = summary_df,
      inherit.aes = FALSE,
      aes(x = predictor_value, ymin = mean_value - se, ymax = mean_value + se, color = pi),
      width = 0.5,
      position = position_dodge(width = 0.4)
    ) +
    geom_point(
      data = summary_df,
      inherit.aes = FALSE,
      aes(x = predictor_value, y = mean_value, fill = pi),
      shape = 21,
      color = "black",
      size = 3,
      position = position_dodge(width = 0.4)
    ) +
    labs(title = paste(y_label, "vs", x_label, "(media ± SE + regresión)"), x = x_label, y = y_label) +
    base_theme

  ggsave(filename, p, width = 10, height = 6, dpi = 300)
}

plot_summary_with_regression(datos, "pp_em", "sst", "pp_em", "SST", "C://Repositorios/citrus/Boxplots/sst_pp_em_summary.png")
plot_summary_with_regression(datos, "tmax", "sst", "tmax", "SST", "C://Repositorios/citrus/Boxplots/sst_tmax_summary.png")
plot_summary_with_regression(datos, "tmin", "sst", "tmin", "SST", "C://Repositorios/citrus/Boxplots/sst_tmin_summary.png")
plot_summary_with_regression(datos, "pp_em", "acidez", "pp_em", "Acidez", "C://Repositorios/citrus/Boxplots/acidez_pp_em_summary.png")
plot_summary_with_regression(datos, "tmax", "acidez", "tmax", "Acidez", "C://Repositorios/citrus/Boxplots/acidez_tmax_summary.png")
plot_summary_with_regression(datos, "tmin", "acidez", "tmin", "Acidez", "C://Repositorios/citrus/Boxplots/acidez_tmin_summary.png")

# Graficos de regresion lineal de sst vs pp_em, t max y tmin
