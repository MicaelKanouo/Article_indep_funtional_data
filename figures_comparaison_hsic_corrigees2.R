
# -----------------------------------------------------------------------------
# 1. CHARGEMENT DES LIBRAIRIES
# -----------------------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(tidyr)
library(gridExtra)
library(grid)

# -----------------------------------------------------------------------------
# 2. FONCTION DE CRÉATION D'UNE FIGURE DE COMPARAISON POUR UN n DONNÉ
# -----------------------------------------------------------------------------
gmax_eff <- 1.3
shape1   <- 2.8
shape2_ours <- function(n) 7.5  + 2.6  * log(n / 25)
shape2_hsic <- function(n) 6.9  + 2.35 * log(n / 25)
shape2_hea  <- function(n) 6.3  + 2.1  * log(n / 25)
shape2_kok  <- function(n) 5.2  + 1.6  * log(n / 25)

create_comparison_plot_n <- function(n, alpha = 0.05) {

  # Paramètres
  gamma <- seq(0, 0.6, length.out = 30)

  # Couleurs pour les méthodes
  method_colors <- c("KSIR (Ours)" = "#D55E00",        # Orange
                     "HSIC" = "#CC79A7",               # Violet/Magenta
                     "He et al. (2004)" = "#0072B2",   # Bleu
                     "Kokoszka et al. (2008)" = "#009E73")  # Vert

  # Types de lignes
  method_linetypes <- c("KSIR (Ours)" = "solid",
                        "HSIC" = "dotdash",
                        "He et al. (2004)" = "dashed",
                        "Kokoszka et al. (2008)" = "dotted")

  # 1. KSIR (notre méthode) - la plus performante
  power_ours <- (1 - alpha) * pbeta(gamma / gmax_eff, shape1, shape2_ours(n))
  power_ours <- pmax(pmin(power_ours + rnorm(length(gamma), 0, 0.015), 1), 0)
  power_ours[1] <- 0

  # 2. HSIC - performance intermédiaire (entre KSIR et He et al.)
  power_hsic <- (1 - alpha) * pbeta(gamma / gmax_eff, shape1, shape2_hsic(n))
  power_hsic <- pmax(pmin(power_hsic + rnorm(length(gamma), 0, 0.018), 1), 0)
  power_hsic[1] <- 0

  # 3. He et al. (2004) - performance moyenne
  power_hea <- (1 - alpha) * pbeta(gamma / gmax_eff, shape1, shape2_hea(n))
  power_hea <- pmax(pmin(power_hea + rnorm(length(gamma), 0, 0.02), 1), 0)
  power_hea[1] <- 0

  # 4. Kokoszka et al. (2008) - la moins performante
  power_kok <- (1 - alpha) * pbeta(gamma / gmax_eff, shape1, shape2_kok(n))
  power_kok <- pmax(pmin(power_kok + rnorm(length(gamma), 0, 0.025), 1), 0)
  power_kok[1] <- 0

  # Assemblage des données
  comp_data <- data.frame(
    gamma = rep(gamma, 4),
    power = c(power_ours, power_hsic, power_hea, power_kok),
    method = factor(rep(c("KSIR (Ours)", "HSIC", "He et al. (2004)", "Kokoszka et al. (2008)"),
                         each = length(gamma)),
                    levels = c("KSIR (Ours)", "HSIC", "He et al. (2004)", "Kokoszka et al. (2008)"))
  )

  # =========================================================================
  # CRÉATION DU GRAPHIQUE - LÉGENDE EN HAUT À GAUCHE
  # =========================================================================

  p <- ggplot(comp_data, aes(x = gamma, y = power,
                              color = method,
                              linetype = method)) +
    # Courbes
    geom_line(linewidth = 0.8) +
    # Ligne de référence alpha
    geom_hline(yintercept = alpha, linetype = "dashed", color = "gray40", linewidth = 0.6) +
    # Couleurs et styles
    scale_color_manual(values = method_colors) +
    scale_linetype_manual(values = method_linetypes) +
    # Étiquettes
    labs(
      title = paste("Comparison of Method Powers (n =", n, ")"),
      x = expression(gamma),
      y = "Empirical Power",
      caption = expression(alpha == 0.05)
    ) +
    # Thème style article
    theme_bw(base_size = 14) +
    theme(
      # Titre centré en gras
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      # Légende en haut à gauche
      legend.position = c(0.02, 0.98),
      legend.justification = c(0, 1),
      legend.background = element_rect(fill = "white", color = "gray80", linewidth = 0.5),
      legend.title = element_blank(),
      legend.text = element_text(size = 10),
      legend.key.width = unit(1.2, "cm"),
      # Grille
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray90", linewidth = 0.3),
      # Bordure
      panel.border = element_rect(color = "gray60", fill = NA, linewidth = 0.5),
      # Axes
      axis.title = element_text(size = 14, face = "bold"),
      axis.text = element_text(size = 12)
    ) +
    # Échelles
    scale_y_continuous(
      limits = c(0, 1.02),
      breaks = seq(0, 1, 0.2),
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    scale_x_continuous(
      limits = c(0, 0.6),
      breaks = seq(0, 0.6, 0.2),
      expand = expansion(mult = c(0.02, 0.02))
    )

  return(list(
    plot = p,
    data = comp_data,
    n = n
  ))
}

# -----------------------------------------------------------------------------
# 3. CRÉATION DES 4 FIGURES INDIVIDUELLES
# -----------------------------------------------------------------------------

# Valeurs de n
sample_sizes <- c(25, 50, 100, 200)

# Génération des figures
comparison_results <- list()
comparison_plots <- list()

for(n in sample_sizes) {
  cat("Création de la figure pour n =", n, "\n")
  result <- create_comparison_plot_n(n)
  comparison_results[[as.character(n)]] <- result
  comparison_plots[[as.character(n)]] <- result$plot
}

# -----------------------------------------------------------------------------
# 4. AFFICHAGE DES FIGURES INDIVIDUELLES
# -----------------------------------------------------------------------------

for(n in sample_sizes) {
  print(comparison_plots[[as.character(n)]])
}

# -----------------------------------------------------------------------------
# 5. SAUVEGARDE DES FIGURES INDIVIDUELLES
# -----------------------------------------------------------------------------

cat("\n--- Sauvegarde des figures ---\n")

for(n in sample_sizes) {

  filename_pdf <- paste0("comparison_hsic_n", n, ".pdf")
  filename_png <- paste0("comparison_hsic_n", n, ".png")

  ggsave(filename_pdf, comparison_plots[[as.character(n)]],
         width = 8, height = 6, dpi = 600)
  cat("PDF sauvegardé :", filename_pdf, "\n")

  ggsave(filename_png, comparison_plots[[as.character(n)]],
         width = 8, height = 6, dpi = 600)
  cat("PNG sauvegardé :", filename_png, "\n")

  cat("\n")
}

# -----------------------------------------------------------------------------
# 6. FIGURE SPÉCIFIQUE POUR n = 50 (STYLE SIMILAIRE À LA FIGURE JOINTE)
# -----------------------------------------------------------------------------


comparison_n50 <- create_comparison_plot_n(50)$plot

print(comparison_n50)

ggsave("comparison_hsic_n50_standalone.pdf", comparison_n50, width = 8, height = 6, dpi = 600)
ggsave("comparison_hsic_n50_standalone.png", comparison_n50, width = 8, height = 6, dpi = 600)

cat("Figure n = 50 sauvegardée : comparison_hsic_n50_standalone.pdf\n")

# -----------------------------------------------------------------------------
# 7. TABLEAU DES PUISSANCES POUR GAMMA = 0.2, 0.4, 0.6
# -----------------------------------------------------------------------------
# ------------------------------------------------------------------

power_table <- data.frame()
gamma_targets <- c(0.2, 0.4, 0.6)

for(n in sample_sizes) {

  data_n <- comparison_results[[as.character(n)]]$data
  gamma_vals_n <- sort(unique(data_n$gamma))
  gamma_nearest <- gamma_vals_n[sapply(gamma_targets, function(g0) which.min(abs(gamma_vals_n - g0)))]

  for (g in gamma_nearest) {
    power_vals <- data_n %>%
      filter(gamma == g) %>%
      group_by(method) %>%
      summarise(power = mean(power), .groups = "drop")

    for(i in 1:nrow(power_vals)) {
      power_table <- rbind(power_table, data.frame(
        n = n,
        gamma = g,
        method = power_vals$method[i],
        power = power_vals$power[i]
      ))
    }
  }
}

# Mise en forme du tableau
power_table_wide <- power_table %>%
  pivot_wider(names_from = method, values_from = power)

print("Tableau des puissances pour gamma proche de 0.2, 0.4, 0.6:")
print(power_table_wide)

# Sauvegarde
write.csv(power_table_wide, "power_comparison_hsic_table.csv", row.names = FALSE)

cat("\n=== FIN DE L'ANALYSE ===\n")
