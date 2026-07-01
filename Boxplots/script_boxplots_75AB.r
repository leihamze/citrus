#Scaterplots
library(ggplot2)
library(dplyr)
library(grid)

datos <- read.csv(file = "C://Repositorios/citrus/Boxplots/ensayo_pi.csv", header=TRUE, sep=";", dec = ".") %>%
filter (pi == "75AB")

datos

#Tabla con promedios por portainjerto
resumen <- datos %>%
  group_by(fecha) %>%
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
write.table(resumen, file = "C://Repositorios/citrus/Boxplots_75AB/resumen_75AB.csv", row.names = FALSE, sep = ";", dec = ".", col.names = TRUE)

###BOXPLOTS####
###BOXPLOTS DE SST####
##Boxplot de SST por precipitación y portainjerto — boxplots desfasados por `pi`

sst_pp_ja_plot <- ggplot(datos, aes(x=factor(pp_ja), y=sst)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title="SST por pp_ja 75AB (boxplot)", x="pp_ja", y="SST") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

sst_pp_em_plot <- ggplot(datos, aes(x=factor(pp_em), y=sst)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title="SST por pp_em 75AB (boxplot)", x="pp_em", y="SST") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Boxplot con x = tmax
sst_tmax_plot <- ggplot(datos, aes(x=factor(tmax), y=sst)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title="SST por tmax (boxplot)", x="tmax", y="SST") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Boxplot con x = tmin
sst_tmin_plot <- ggplot(datos, aes(x=factor(tmin), y=sst)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title="SST por tmin (boxplot)", x="tmin", y = "SST") +
  theme_minimal() +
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
ggsave("C://Repositorios/citrus/Boxplots_75AB/sst_combined.png", combined_sst, width = 14, height = 12, dpi = 300)

### PLOTS DE ACIDEZ #
# Acidez vs pp_ja (continuo)
acidez_pp_ja_plot <- ggplot(datos, aes(x=factor(pp_ja), y=acidez)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title="Acidez por pp_ja (boxplot)", x="pp_ja", y="Acidez") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Acidez vs pp_em (continuo)
acidez_pp_em_plot <- ggplot(datos, aes(x=factor(pp_em), y=acidez)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title="Acidez por pp_em (boxplot)", x="pp_em", y="Acidez") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Acidez vs tmax (boxplot)
acidez_tmax_plot <- ggplot(datos, aes(x=factor(tmax), y=acidez)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title = "Acidez por tmax (boxplot)", x = "tmax", y = "Acidez") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Acidez vs tmin (boxplot)
acidez_tmin_plot <- ggplot(datos, aes(x=factor(tmin), y=acidez)) +
  geom_boxplot(width=0.7, alpha=0.8, outlier.size=1) +
  stat_summary(fun=mean, geom="point", color="black", size=1, shape=18) +
  labs(title = "Acidez por tmin (boxplot)", x = "tmin", y = "Acidez") +
  theme_minimal() +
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
ggsave("C://Repositorios/citrus/Boxplots_75AB/acidez_combined.png", combined_acidez, width = 14, height = 12, dpi = 300)

#### SCATERPLOTS ####
# Acidez vs pp_ja (continuo)
acidez_pp_ja_scatter <- ggplot(resumen, aes(x=factor(pp_ja), y=acidez)) +
  geom_point(size=2, alpha=0.6)
print(acidez_pp_ja_scatter)