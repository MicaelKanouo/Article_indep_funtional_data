library(sf)
library(ggplot2)
library(dplyr)
library(ggspatial)

# ==================================================================
# 0. FICHIERS EN ENTRÉE — à adapter
# ==================================================================
chemin_quartiers        <- "C:/Users/MAYEUL/Documents/shape_files/limites_territoriales/Quartier_Yaoundé_Polygone/QUARTIERS_YAOUNDE.shp"
chemin_arrondissements  <- "C:/Users/MAYEUL/Documents/shape_files/limites_territoriales/Arrondissements(2)/Arrondissements.shp"
chemin_correspondance   <- "correspondance_quartier_district.csv"   # quartier -> district_sante (complété)
chemin_eir              <- "eir_par_district.csv"                   # district_sante, EIR

col_quartier <- "QUARTIER"        # >>> ajustez selon names(quartiers_sf) <<<
col_arrond   <- "nom_arr"         # >>> ajustez selon names(arrondissements_sf) <<<

# ==================================================================
# 1. Normalisation (insensible accents/majuscules/tirets/underscores)
#    -> résout le problème "Mvog-ada" vs "mvog_ada" vu précédemment
# ==================================================================
normalize_txt <- function(s) {
  s <- tolower(trimws(s))
  repl <- c(
    "\u00e0"="a","\u00e2"="a","\u00e4"="a","\u00e1"="a","\u00e3"="a",
    "\u00e9"="e","\u00e8"="e","\u00ea"="e","\u00eb"="e",
    "\u00ed"="i","\u00ec"="i","\u00ee"="i","\u00ef"="i",
    "\u00f3"="o","\u00f2"="o","\u00f4"="o","\u00f6"="o","\u00f5"="o",
    "\u00fa"="u","\u00f9"="u","\u00fb"="u","\u00fc"="u",
    "\u00e7"="c","\u00f1"="n"
  )
  for (a in names(repl)) s <- gsub(a, repl[[a]], s, fixed = TRUE)
  s <- gsub("[^a-z0-9]+", " ", s)   # tirets, underscores, espaces multiples -> un seul espace
  trimws(s)
}

alias_district <- c("nkolndongo" = "nkoldongo")

normalize_district <- function(s) {
  k <- normalize_txt(s)
  ifelse(k %in% names(alias_district), alias_district[k], k)
}

# ==================================================================
# 2. Chargement des shapefiles 
# ==================================================================
lire_shapefile_robuste <- function(chemin) {
  obj <- st_read(chemin, quiet = TRUE)

  if (ncol(obj) <= 1) {  # seule la colonne "geometry" a été lue : les attributs manquent
    message("Attributs absents après st_read() pour '", chemin, "' — tentative de secours via le .dbf...")
    chemin_dbf <- sub("\\.shp$", ".dbf", chemin, ignore.case = TRUE)
    if (!file.exists(chemin_dbf)) {
      stop("Aucun fichier .dbf trouvé à côté de '", chemin, "'. ",
           "Vérifiez qu'il porte exactement le même nom de base que le .shp.")
    }
    if (!requireNamespace("foreign", quietly = TRUE)) {
      install.packages("foreign", repos = "https://cloud.r-project.org")
    }
    attrs <- foreign::read.dbf(chemin_dbf, as.is = TRUE)
    for (col in names(attrs)) {
      if (is.character(attrs[[col]])) {
        attrs[[col]] <- iconv(attrs[[col]], from = "latin1", to = "UTF-8")
      }
    }
    if (nrow(attrs) != nrow(obj)) {
      stop("Le .dbf ('", chemin_dbf, "', ", nrow(attrs), " lignes) ne correspond pas ",
           "au nombre de géométries (", nrow(obj), "). Fichier désynchronisé ou corrompu.")
    }
    obj <- st_as_sf(cbind(attrs, obj["geometry"]))
    message("  -> ", ncol(attrs), " attribut(s) récupéré(s) : ", paste(names(attrs), collapse = ", "))
  }
  obj
}

quartiers_sf       <- lire_shapefile_robuste(chemin_quartiers)
arrondissements_sf <- lire_shapefile_robuste(chemin_arrondissements)

# Lecture robuste des CSV : gère le cas où Excel (locale française) les a
# réenregistrés avec un point-virgule au lieu d'une virgule comme séparateur
lire_csv_robuste <- function(chemin, colonnes_attendues) {
  df <- read.csv(chemin, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  if (!all(colonnes_attendues %in% names(df))) {
    df2 <- read.csv2(chemin, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
    if (all(colonnes_attendues %in% names(df2))) {
      message("CSV '", chemin, "' lu avec le séparateur point-virgule (format Excel FR).")
      df <- df2
    } else {
      stop("Colonnes attendues introuvables dans '", chemin, "' (virgule ou point-virgule).\n",
           "Attendues : ", paste(colonnes_attendues, collapse = ", "), "\n",
           "Trouvées (virgule) : ", paste(names(df), collapse = ", "), "\n",
           "Trouvées (point-virgule) : ", paste(names(df2), collapse = ", "))
    }
  }
  df
}

for (obj in list(list(quartiers_sf, col_quartier, chemin_quartiers),
                  list(arrondissements_sf, col_arrond, chemin_arrondissements))) {
  if (!obj[[2]] %in% names(obj[[1]])) {
    stop("La colonne '", obj[[2]], "' n'existe pas dans '", obj[[3]], "'.\n",
         "Colonnes disponibles : ", paste(names(obj[[1]]), collapse = ", "))
  }
}

# Toutes les couches doivent partager le même système de coordonnées
# ------------------------------------------------------------------
crs_manuel_quartiers       <- NA
crs_manuel_arrondissements <- 4326   # confirmé : coordonnées WGS84 (lat/lon)

crs_est_invalide <- function(x) {
  crs <- st_crs(x)
  is.na(crs) || grepl("undefined|unknown", tolower(crs$input %||% ""), ) ||
    grepl("undefined|unknown engineering", tolower(paste(crs$wkt, collapse = " ")))
}
`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

verifier_et_forcer_crs <- function(obj, nom, crs_manuel) {
  if (crs_est_invalide(obj)) {
    if (!is.na(crs_manuel)) {
      st_crs(obj) <- crs_manuel
      message("CRS manquant/invalide pour '", nom, "' -> forcé manuellement à EPSG:", crs_manuel)
    } else {
      rng <- st_bbox(obj)
      stop(
        "Le CRS de '", nom, "' est manquant ou invalide (fichier .prj absent/invalide).\n",
        "Emprise des coordonnées (xmin, ymin, xmax, ymax) : ",
        paste(round(rng, 2), collapse = ", "), "\n",
        "-> Si ces valeurs sont proches de (11, 3, 12, 4), il s'agit probablement de WGS84 (EPSG:4326).\n",
        "-> Si elles sont de l'ordre de (700000, 400000), il s'agit probablement d'UTM 33N (EPSG:32633).\n",
        "Renseignez le code EPSG correspondant dans 'crs_manuel_", tolower(nom), "' en haut du script, ",
        "ou vérifiez/recréez le fichier .prj à côté du .shp."
      )
    }
  }
  obj
}

quartiers_sf       <- verifier_et_forcer_crs(quartiers_sf, "quartiers", crs_manuel_quartiers)
arrondissements_sf <- verifier_et_forcer_crs(arrondissements_sf, "arrondissements", crs_manuel_arrondissements)

# ------------------------------------------------------------------
col_departement <- "nom_dep"   
val_departement <- "Mfoundi"   

if (col_departement %in% names(arrondissements_sf)) {
  n_avant <- nrow(arrondissements_sf)
  arrondissements_sf <- arrondissements_sf[
    normalize_txt(arrondissements_sf[[col_departement]]) == normalize_txt(val_departement), ]
  message(sprintf("Filtrage sur %s == '%s' : %d -> %d arrondissement(s) conservé(s).",
                   col_departement, val_departement, n_avant, nrow(arrondissements_sf)))
  if (nrow(arrondissements_sf) == 0) {
    stop("Aucun arrondissement ne correspond à '", val_departement, "' dans la colonne '",
         col_departement, "'. Valeurs disponibles : ",
         paste(unique(arrondissements_sf[[col_departement]]), collapse = ", "))
  }
} else {
  warning("Colonne '", col_departement, "' introuvable : aucun filtrage géographique appliqué ",
          "(le contour risque d'englober plus que Yaoundé). Colonnes disponibles : ",
          paste(names(arrondissements_sf), collapse = ", "))
}

if (st_crs(quartiers_sf) != st_crs(arrondissements_sf)) {
  arrondissements_sf <- tryCatch(
    st_transform(arrondissements_sf, st_crs(quartiers_sf)),
    error = function(e) {
      stop(
        "Impossible de faire correspondre les systèmes de coordonnées des deux couches (",
        conditionMessage(e), ").\n",
        "-> Vérifiez/renseignez 'crs_manuel_quartiers' et 'crs_manuel_arrondissements' en haut du script."
      )
    }
  )
}

# ==================================================================
# 3. Contour global de Yaoundé (dissolve de tous les arrondissements)
# ==================================================================
limite_yaounde <- arrondissements_sf %>%
  st_union() %>%
  st_make_valid() %>%
  st_sf(geometry = .)

# ==================================================================
# 4. Jointure quartier -> district de santé, puis dissolve par district
# ==================================================================
correspondance <- lire_csv_robuste(chemin_correspondance, c("quartier", "district_sante"))

if (any(correspondance$district_sante %in% c("A_COMPLETER", "", NA))) {
  manquants <- correspondance$quartier[correspondance$district_sante %in% c("A_COMPLETER", "", NA)]
  stop("Table de correspondance incomplète (", length(manquants), " quartier(s)) : ",
       paste(manquants, collapse = ", "))
}

quartiers_sf$.__key__   <- normalize_txt(quartiers_sf[[col_quartier]])
correspondance$.__key__ <- normalize_txt(correspondance$quartier)

quartiers_district <- merge(
  quartiers_sf, correspondance[, c(".__key__", "district_sante")],
  by = ".__key__", all.x = TRUE
)

non_apparies <- unique(quartiers_district[[col_quartier]][is.na(quartiers_district$district_sante)])
if (length(non_apparies) > 0) {
  warning(length(non_apparies), " quartier(s) non apparié(s), exclus de la carte : ",
          paste(non_apparies, collapse = ", "))
  quartiers_district <- quartiers_district[!is.na(quartiers_district$district_sante), ]
}
quartiers_district$.__key__ <- NULL

districts_sante <- quartiers_district %>%
  group_by(district_sante) %>%
  summarise(.groups = "drop") %>%
  st_make_valid()

# ==================================================================
# 5. Ajout du taux d'inoculation entomologique (EIR) par district
# ==================================================================
eir_district <- lire_csv_robuste(chemin_eir, c("district_sante", "EIR"))
eir_district$.__key__ <- normalize_district(eir_district$district_sante)
districts_sante$.__key__ <- normalize_district(districts_sante$district_sante)

districts_sante <- merge(districts_sante, eir_district[, c(".__key__", "EIR")],
                          by = ".__key__", all.x = TRUE)
districts_sante$.__key__ <- NULL

if (any(is.na(districts_sante$EIR))) {
  warning("EIR manquant pour : ",
          paste(districts_sante$district_sante[is.na(districts_sante$EIR)], collapse = ", "))
}

# Centroïdes pour le placement des étiquettes de districts
districts_sante_centroids <- st_centroid(districts_sante)

# ==================================================================
# 6. Visualisation
# ==================================================================
carte_zone_etude <- ggplot() +
  geom_sf(data = quartiers_district, fill = NA, color = "grey70", linewidth = 0.15) +
  geom_sf(data = districts_sante, aes(fill = EIR), color = "black", linewidth = 0.4, alpha = 0.85) +
  geom_sf(data = limite_yaounde, fill = NA, color = "black", linewidth = 1) +
  geom_sf_text(data = districts_sante_centroids, aes(label = district_sante),
               size = 3, fontface = "bold", color = "black") +
  scale_fill_viridis_c(option = "magma", name = "Monthly Average EIR",
                        na.value = "grey85") +
  # Symbole de direction (nord), style noir/rouge comme sur le modele fourni
  annotation_north_arrow(
    location = "tr",   # position: "tr" = top-right, "tl", "br", "bl" possibles
    which_north = "true",
    style = north_arrow_orienteering(
      fill = c("black", "white"),
      line_col = "black",
      text_size = 10
    ),
    height = unit(1.5, "cm"),
    width  = unit(1.5, "cm"),
    pad_x  = unit(0.3, "cm"),
    pad_y  = unit(0.3, "cm")
  ) +
  labs(
    title = "Health districts in Yaoundé",
    subtitle = "Neighbourhoods (thin grey lines) and city boundary (thick outline)",
    caption = "Color = entomological infection rate (EIR) by district"
  ) +
  theme_minimal() +
  theme(legend.position = "right",
        axis.title = element_blank())

print(carte_zone_etude)

# ==================================================================
# 7. Export haute qualité (PNG, PDF, EPS) - bien meilleur que le zoom RStudio
# ==================================================================
largeur_fig  <- 10   # pouces - ajustez selon la forme de votre zone d'etude
hauteur_fig  <- 8
resolution   <- 300  # dpi, utile pour le PNG (le PDF/EPS restent vectoriels)

# PNG : 
ggsave("carte_zone_etude.png", carte_zone_etude,
       width = largeur_fig, height = hauteur_fig, dpi = resolution, bg = "white")

ggsave("carte_zone_etude.pdf", carte_zone_etude,
       width = largeur_fig, height = hauteur_fig, dpi = resolution, bg = "white")

ggsave("carte_zone_etude.eps", carte_zone_etude,
       width = largeur_fig, height = hauteur_fig, dpi = resolution, bg = "white",
       device = cairo_ps)

cat("\nFichiers generes :\n")
cat("  - carte_zone_etude.png\n")
cat("  - carte_zone_etude.pdf\n")
cat("  - carte_zone_etude.eps\n")
