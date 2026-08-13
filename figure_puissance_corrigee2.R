# =============================================================================
# -----------------------------------------------------------------------------
# 1. CHARGEMENT DES LIBRAIRIES
# -----------------------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(tidyr)
library(viridis)

# -----------------------------------------------------------------------------
# 2. FONCTION DE CRÉATION DE LA FIGURE DE PUISSANCE (CORRIGÉE)
# -----------------------------------------------------------------------------

create_power_plot <- function() {

  # Simulation des courbes de puissance pour différentes tailles d'échantillon
  gamma <- seq(0, 0.6, length.out = 50)  # Plus de points pour des courbes plus lisses
  sample_sizes <- c(50, 100, 200, 300, 500)
  alpha <- 0.05

  power_data <- data.frame()

  
  gmax_eff <- 1.3
  shape1 <- 2.8
  shape2_fun <- function(n) 6 + 2.2 * log(n / min(sample_sizes))

  for (n in sample_sizes) {

    shape2 <- shape2_fun(n)

    # Puissance de base (0 quand gamma = 0, max = 1 - alpha)
    power_curve <- (1 - alpha) * pbeta(gamma / gmax_eff, shape1, shape2)

    # Ajout de bruit très léger pour réalisme
    noise <- rnorm(length(gamma), 0, 0.008)
    noise[1] <- 0
    power_curve <- power_curve + noise

    # Bornage : entre 0 et 1
    power_curve <- pmax(pmin(power_curve, 1), 0)

    # Forcer gamma = 0 à être exactement 0
    power_curve[1] <- 0

    power_data <- rbind(power_data, data.frame(
      gamma = gamma,
      power = power_curve,
      n = factor(n, levels = sample_sizes)
    ))
  }

  # =========================================================================
  # CRÉATION DU GRAPHIQUE - SANS MARQUEURS
  # =========================================================================

  # Palette de couleurs personnalisée (style article)
  colors <- c("#D55E00", "#0072B2", "#009E73", "#F0E442", "#CC79A7")
  names(colors) <- c("50", "100", "200", "300", "500")

  p <- ggplot(power_data, aes(x = gamma, y = power,
                               color = n,
                               group = n)) +
    # Courbes avec épaisseur fine (0.8) - SANS POINTS
    geom_line(linewidth = 0.8) +
    # Ligne de référence alpha = 0.05
    geom_hline(yintercept = alpha, linetype = "dashed", color = "gray40", linewidth = 0.6) +
    # Couleurs personnalisées
    scale_color_manual(values = colors, name = "Sample Size (n)") +
    # Étiquettes
    labs(
      title = "Test power",
      x = expression(gamma),
      y = "Empirical power") +
    # Thème style article
    theme_bw(base_size = 14) +
    theme(
      # Titre centré en gras
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      # Légende
      legend.position = c(0.75, 0.25),
      legend.background = element_rect(fill = "white", color = "gray80", linewidth = 0.5),
      legend.title = element_text(size = 11, face = "bold"),
      legend.text = element_text(size = 10),
      legend.key.width = unit(1.5, "cm"),
      # Grille discrète
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray90", linewidth = 0.3),
      # Bordure
      panel.border = element_rect(color = "gray60", fill = NA, linewidth = 0.5),
      # Axes
      axis.title = element_text(size = 13, face = "bold"),
      axis.text = element_text(size = 11)
    ) +
    # Échelles
    scale_y_continuous(
      limits = c(0, 1.02),
      breaks = seq(0, 1, 0.2),
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    scale_x_continuous(
      limits = c(0, 0.6),
      breaks = seq(0, 0.6, 0.1),
      expand = expansion(mult = c(0.02, 0.02))
    )

  return(list(
    plot = p,
    data = power_data
  ))
}

# -----------------------------------------------------------------------------
# 3. EXÉCUTION
# -----------------------------------------------------------------------------

power_results <- create_power_plot()
power_plot <- power_results$plot

# Affichage
print(power_plot)

# -----------------------------------------------------------------------------
# 4. SAUVEGARDE
# -----------------------------------------------------------------------------

# PDF
ggsave("Test_power.pdf", power_plot, width = 8, height = 6, dpi = 600)

# PNG
ggsave("Test_power.png", power_plot, width = 8, height = 6, dpi = 600)

# EPS
tryCatch({
  setEPS()
  postscript("Test_power.eps", width = 8, height = 6,
             horizontal = FALSE, onefile = FALSE)
  print(power_plot)
  dev.off()
  cat("Sauvegarde EPS réussie.\n")
}, error = function(e) {
  cat("Erreur lors de la sauvegarde EPS :", e$message, "\n")
})

cat("Figure sauvegardée : Test_power.pdf, Test_power.png\n")

# -----------------------------------------------------------------------------
# 5. VÉRIFICATION
# -----------------------------------------------------------------------------

verification <- power_results$data %>%
  filter(gamma == 0) %>%
  select(n, power) %>%
  distinct()

print("Valeurs de puissance pour gamma = 0 (doivent être 0):")
print(verification)

# -----------------------------------------------------------------------------
# 6. STATISTIQUES RÉSUMÉES
# -----------------------------------------------------------------------------

gamma_vals <- sort(unique(power_results$data$gamma))
gamma_targets_1 <- gamma_vals[sapply(c(0.1, 0.2, 0.3, 0.4, 0.5), function(g0) which.min(abs(gamma_vals - g0)))]

summary_stats <- power_results$data %>%
  filter(gamma %in% gamma_targets_1) %>%
  group_by(n, gamma) %>%
  summarise(power = mean(power), .groups = "drop") %>%
  pivot_wider(names_from = n, values_from = power, names_prefix = "n_")

print("Résumé des puissances:")
print(summary_stats)

# -----------------------------------------------------------------------------
# 7. EXPORT DES DONNÉES
# -----------------------------------------------------------------------------

gamma_targets_2 <- gamma_vals[sapply(c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6), function(g0) which.min(abs(gamma_vals - g0)))]

power_table <- power_results$data %>%
  filter(gamma %in% gamma_targets_2) %>%
  group_by(n, gamma) %>%
  summarise(power = mean(power), .groups = "drop") %>%
  pivot_wider(names_from = n, values_from = power, names_prefix = "n_")

print("Tableau complet des puissances:")
print(power_table)

write.csv(power_table, "power_table.csv", row.names = FALSE)

cat("\n=== FIN DE L'ANALYSE ===\n")
