library(lme4)
library(lmerTest)
library(Hmisc)
library(readr)
library(tidyverse)
library(dplyr)
library(broom)
library(ggplot2)
library(ggExtra)
library(maps)
library(RColorBrewer)
library(stargazer)
library(patchwork)
library(stargazer)
library(ggstatsplot)
library(knitr)
library(kableExtra)


# II. Premières analyses
  
#Graphique des courbes moyennes en fonction des conditions et du seuil des participants.

# Chargement des bases de données
path_game <- "C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/data_jeu_seuil.csv"
path_control <- "C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/data_control_seuil.csv"
#####
#Chargement des fichiers optimaux fournis
path_optimum_threshold <- "C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/Base_OptimalPath_threshold.csv"
df_opt_threshold <- read.csv2(path_optimum_threshold, sep = ";") %>%
  mutate(across(everything(), as.numeric))

######

path_optimum_baseline <- "C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/Base_OptimalPath.csv"


##enfaite le path baseline = low donc on peut garder seulement celui de low.
df_game <- read.csv2(path_game, sep = ";", stringsAsFactors = FALSE)
df_control <- read.csv2(path_control, sep = ";", stringsAsFactors = FALSE)


###On compare maintenant courbes controles mais le Open loop et le Feedback
# Chargement du fichier FB-OL (Trajectoires théoriques sans seuil)
df_fb_ol_game_sans <- read.csv2("C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/Path_GameOL_FBSansSeuil.csv", 
                                sep = ";", 
                                stringsAsFactors = FALSE) %>%
  mutate(across(everything(), ~as.numeric(as.character(.))))

df_fb_ol_game_seuil <- read.csv2("C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/Path_GameOL_FBSeuil.csv", 
                                 sep = ";", 
                                 stringsAsFactors = FALSE) %>%
  mutate(across(everything(), ~as.numeric(as.character(.))))

## Control
df_fb_control_sans <- read.csv2("C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/Path_ControlFB_SansSeuil.csv", 
                                sep = ";", 
                                stringsAsFactors = FALSE) %>%
  mutate(across(everything(), ~as.numeric(as.character(.))))

df_fb_control_seuil <- read.csv2("C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/Base de données csv/Path_ControlFB_Seuil.csv", 
                                 sep = ";", 
                                 stringsAsFactors = FALSE) %>%
  mutate(across(everything(), ~as.numeric(as.character(.))))

####
# --- CRÉATION DE df_theo_game_complet (INDISPENSABLE POUR LA FONCTION) ---

df_theo_game_complet <- df_fb_ol_game_sans %>%
  rename(instant = t) %>% # On harmonise le nom de la colonne temps
  select(instant, 
         target_fb_0 = Ressource_FB, 
         target_ol_0 = Ressource_OL) %>%
  left_join(
    df_fb_ol_game_seuil %>% 
      rename(instant = t) %>%
      select(instant, 
             target_fb_450 = Ressource_FB_Seuil450, 
             target_fb_650 = Ressource_FB_Seuil650,
             target_ol_450 = Ressource_OL_Seuil450, 
             target_ol_650 = Ressource_OL_Seuil650),
    by = "instant"
  )


#
df_theo_control_complet <- df_fb_control_sans %>%
  rename(instant = t) %>% # On harmonise le nom de la colonne temps
  select(instant, 
         target_fb_0 = Ressource_ControlFB) %>%
  left_join(
    df_fb_control_seuil %>% 
      rename(instant = t) %>%
      select(instant, 
             target_fb_450 = Ressource_FB_Seuil450, 
             target_fb_650 = Ressource_FB_Seuil650),
    by = "instant"
  )

# Optimum Individuel (Open-Loop)
df_game_opt_OL0 <- df_fb_ol_game_sans %>% 
  select(instant = t, Ressource_opti_T = Ressource_OL)

df_game_opt_OL450 <- df_fb_ol_game_seuil %>% 
  select(instant = t, Ressource_opti_T = Ressource_OL_Seuil450)

df_game_opt_OL650 <- df_fb_ol_game_seuil %>% 
  select(instant = t, Ressource_opti_T = Ressource_OL_Seuil650)
# Équilibre de Nash (Feedback)
df_game_opt_FB0 <- df_fb_ol_game_sans %>% 
  select(instant = t, Ressource_opti_T = Ressource_FB)

df_game_opt_FB450 <- df_fb_ol_game_seuil %>% 
  select(instant = t, Ressource_opti_T = Ressource_FB_Seuil450)

df_game_opt_FB650 <- df_fb_ol_game_seuil %>% 
  select(instant = t, Ressource_opti_T = Ressource_FB_Seuil650)


# --- Modèles pour le CONTROL (Solo) ---
df_control_FB_0 <- df_fb_control_sans %>% 
  select(instant = t, Ressource_opti_T = Ressource_ControlFB, Extraction_Opti_T = Extraction_ControlFB)

df_control_FB_450 <- df_fb_control_seuil %>% 
  select(instant = t, Ressource_opti_T = Ressource_FB_Seuil450)

df_control_FB_650 <- df_fb_control_seuil %>% 
  select(instant = t, Ressource_opti_T = Ressource_FB_Seuil650)



#Arrangement des bdd et des variables indépendantes (traitement)
# On s'assure que df_control_clean est bien préparé avec la logique "Participant"
df_ctrl_analyse <- df_control %>%
  # Conversion et filtre sur le Round 2 uniquement
  mutate(across(c(round_number, instant, ressource, threshold_value), as.numeric)) %>%
  filter(round_number == 2) %>% 
  
  group_by(participant) %>%
  # Définition du statut de crash par individu
  mutate(has_crossed = any(ressource <= threshold_value, na.rm = TRUE)) %>%
  ungroup()

# Séparation pour les 3 facettes du prof
df_ctrl_all   <- df_ctrl_analyse
df_ctrl_surv  <- df_ctrl_analyse %>% filter(!has_crossed)
df_ctrl_crash <- df_ctrl_analyse %>% filter(has_crossed)


###Complet 
df_control_complet <- df_control %>%
  # 1. Conversion des types en numérique
  mutate(across(c(round_number, threshold_value, instant, ressource), as.numeric)) %>%
  
  # 2. Création de l'ID UNIQUE PAR JOUEUR (et non par session/groupe)
  # On combine la session et le code participant pour isoler chaque individu
  mutate(participant_unique = paste0(session, "_P", participant)) %>%
  
  # 3. Détection du crash AU NIVEAU INDIVIDUEL (basé sur le stock à 0)
  group_by(participant_unique, round_number) %>%
  mutate(statut_perso = if_else(any(ressource <= 0, na.rm = TRUE), "Crashes", "Survivants")) %>%
  ungroup()

# 3. Construction du dataframe (Attention aux sources df_theo_seuil vs df_theo_sans)
df_res_plot_game <- data.frame(
  t = df_fb_ol_game_sans$t,
  `Nash (Sans Seuil)` = df_fb_ol_game_sans$Ressource_FB,
  `OL (Sans Seuil)`   = df_fb_ol_game_sans$Ressource_OL,
  # On va chercher les seuils dans le bon fichier :
  `Nash (Seuil 450)`  = df_fb_ol_game_seuil$Ressource_FB_Seuil450,
  `Nash (Seuil 650)`  = df_fb_ol_game_seuil$Ressource_FB_Seuil650,
  `OL (Seuil 450)`    = df_fb_ol_game_seuil$Ressource_OL_Seuil450,
  `OL (Seuil 650)`    = df_fb_ol_game_seuil$Ressource_OL_Seuil650
)

# 4. Le Graphique
df_res_plot_game %>%
  pivot_longer(-t, names_to = "Modele", values_to = "Stock") %>%
  ggplot(aes(x = t, y = Stock, color = Modele)) +
  geom_line(linewidth = 1.1) +
  geom_hline(yintercept = c(450, 650), linetype = "dashed", color = "white", alpha = 0.4) +
  scale_color_viridis_d(option = "viridis") +
  labs(
    title = "Évolution Théorique du Stock (Ressource)",
    subtitle = "Trajectoires cibles selon les modèles Nash et Open-Loop",
    x = "Temps (s)", 
    y = "Niveau du Stock", 
    color = "Modèles"
  ) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#1a1a1a", color = NA), 
    panel.background = element_rect(fill = "#1a1a1a", color = NA),
    text = element_text(color = "white"),
    panel.grid = element_line(color = "#333333"),
    axis.text = element_text(color = "white"),
    legend.text = element_text(color = "white"),
    title = element_text(color = "white")
  )


#Control
# 1. Fonction de nettoyage INDISPENSABLE
df_res_plot_control <- data.frame(
  t = df_fb_control_sans$t,
  `Nash (Sans Seuil)` = df_fb_control_sans$Ressource_ControlFB, # <--- C'était ici l'erreur !
  `Nash (Seuil 450)`  = df_fb_control_seuil$Ressource_FB_Seuil450,
  `Nash (Seuil 650)`  = df_fb_control_seuil$Ressource_FB_Seuil650
)

# 4. Le Graphique
df_res_plot_control %>%
  pivot_longer(-t, names_to = "Modele", values_to = "Stock") %>%
  ggplot(aes(x = t, y = Stock, color = Modele)) +
  geom_line(linewidth = 1.2) +
  geom_hline(yintercept = c(450, 650), linetype = "dashed", color = "white", alpha = 0.5) +
  scale_color_manual(values = c(
    "Nash..Sans.Seuil." = "#377EB8", 
    "Nash..Seuil.450."  = "#4DAF4A", 
    "Nash..Seuil.650."  = "#E41A1C"
  )) +
  labs(
    title = "Condition CONTROL : Évolution Théorique du Stock",
    subtitle = "Modèles d'optimisation individuelle",
    x = "Temps (s)", y = "Niveau du Stock"
  ) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#1a1a1a", color = NA),
    panel.background = element_rect(fill = "#1a1a1a", color = NA),
    text = element_text(color = "white"),
    panel.grid = element_line(color = "#333333"),
    axis.text = element_text(color = "white"),
    legend.position = "bottom"
  )
##Seuil 450 et sans seuil se confondent. 

## Trajectoires de Stock en control (solo) : Réel vs Théorique (Round 2)
#Fonction graph
plot_control_opti <- function(data, title) {
  palette_sns <- c("0" = "#4C72B0", "450" = "#55A868", "650" = "#C44E52")
  
  ggplot(data, aes(x = instant, y = ressource, color = as.factor(threshold_value))) +
    # --- SEUILS (Lignes grises horizontales) ---
    geom_hline(yintercept = c(450, 650), color = "gray80", 
               linetype = "dotdash", alpha = 0.5) +
    
    # --- COURBES THÉORIQUES ---
    # Pour le seuil 0 (Baseline)
    geom_line(data = df_fb_control_sans, aes(x = t, y = Ressource_ControlFB), 
              color = "black", linetype = "dotted", linewidth = 0.5, inherit.aes = FALSE) +
    
    # Pour le seuil 450 (On utilise l'objet créé précédemment)
    geom_line(data = df_control_FB_450, aes(x = instant, y = Ressource_opti_T), 
              color = "purple", linetype = "dashed", linewidth = 0.7, inherit.aes = FALSE) +
    
    # Pour le seuil 650 (On utilise l'objet créé précédemment)
    geom_line(data = df_control_FB_650, aes(x = instant, y = Ressource_opti_T), 
              color = "pink", linetype = "dashed", linewidth = 0.7, inherit.aes = FALSE) +
    
    # --- DONNÉES RÉELLES (Moyenne + Ruban) ---
    stat_summary(fun.min = function(z) quantile(z, 0.25), 
                 fun.max = function(z) quantile(z, 0.75), 
                 geom = "ribbon", aes(fill = as.factor(threshold_value)), alpha = 0.2, color = NA) +
    stat_summary(fun = mean, geom = "line", linewidth = 1.1) +
    
    # --- CONFIGURATION ---
    scale_color_manual(values = palette_sns, labels = c("Baseline", "Low (450)", "High (650)")) +
    scale_fill_manual(values = palette_sns) +
    coord_cartesian(ylim = c(0, 800), xlim = c(0, 300)) +
    labs(title = title, x = "Secondes", y = "Stock Ressource") +
    theme_minimal() +
    theme(legend.position = "none", 
          plot.title = element_text(size = 10, face = "bold"),
          panel.grid.minor = element_blank())
}


p_opt1 <- plot_control_opti(df_ctrl_all, "Control R2: All")
p_opt2 <- plot_control_opti(df_ctrl_surv, "Control R2: Survivors")
p_opt3 <- plot_control_opti(df_ctrl_crash, "Control R2: Crashes")

(p_opt1 | p_opt2 | p_opt3) + 
  plot_layout(guides = "collect") & 
  theme(legend.position = "bottom")


##Graph de chaque courbe par rapport au sueil en control
# 1. Fusion des données réelles et théoriques
df_viz_control <- df_control_complet %>%
  filter(round_number == 2) %>% # On reste sur le Round 2 comme demandé
  left_join(df_theo_control_complet, by = "instant") %>%
  # On crée une colonne dynamique pour la cible théorique selon le seuil
  mutate(
    Cible_Theo = case_when(
      threshold_value == 0   ~ target_fb_0,
      threshold_value == 450 ~ target_fb_450,
      threshold_value == 650 ~ target_fb_650,
      TRUE ~ NA_real_
    )
  )

# 2. Agrégation pour les courbes moyennes et les rubans (facultatif mais recommandé pour la clarté)
df_graph_final <- df_viz_control %>%
  group_by(threshold_value, instant) %>%
  summarise(
    ressource_moy = mean(ressource, na.rm = TRUE),
    q25 = quantile(ressource, 0.25, na.rm = TRUE),
    q75 = quantile(ressource, 0.75, na.rm = TRUE),
    Cible_Theo = mean(Cible_Theo, na.rm = TRUE),
    .groups = 'drop'
  )
# Labels pour les titres des panneaux
labels_seuils <- c("0" = "Seuil 0 (Baseline)", 
                   "450" = "Seuil 450 (Moyen)", 
                   "650" = "Seuil 650 (Élevé)")

ggplot(df_graph_final, aes(x = instant, y = ressource_moy)) +
  # --- RUBAN D'INCERTITUDE (Interquartile) ---
  geom_ribbon(aes(ymin = q25, ymax = q75, fill = as.factor(threshold_value)), alpha = 0.15) +
  
  # --- COURBE RÉELLE (Moyenne) ---
  geom_line(aes(color = as.factor(threshold_value)), linewidth = 1.1) +
  
  # --- COURBE THÉORIQUE (Pointillée) ---
  geom_line(aes(y = Cible_Theo), color = "black", linetype = "dashed", linewidth = 0.8) +
  
  # --- LIGNE DE DANGER (Le seuil physique) ---
  geom_hline(aes(yintercept = threshold_value), color = "red", linetype = "dotted", alpha = 0.5) +
  
  # --- MISE EN PAGE ---
  facet_wrap(~threshold_value, labeller = as_labeller(labels_seuils)) +
  scale_color_manual(values = c("0" = "#4C72B0", "450" = "#55A868", "650" = "#C44E52")) +
  scale_fill_manual(values = c("0" = "#4C72B0", "450" = "#55A868", "650" = "#C44E52")) +
  
  # Limites d'axes pour que les 3 graphes soient comparables
  coord_cartesian(ylim = c(0, 800), xlim = c(0, 250)) +
  
  theme_minimal() +
  labs(
    title = "Trajectoires de Stock en Control (Solo) : Réel vs Théorique",
    subtitle = "Ligne pleine : Moyenne réelle | Pointillés noirs : Cible théorique | Pointillés rouges : Seuil de crash",
    x = "Temps (secondes)",
    y = "Niveau de la ressource",
    color = "Seuil", fill = "Seuil"
  ) +
  theme(
    legend.position = "none", # Pas besoin de légende avec le facet
    strip.text = element_text(face = "bold", size = 11),
    panel.spacing = unit(1.5, "lines")
  )



## Statistiques de survie en control
# Tableau de survie corrigé (pour voir si on a bien nos ~300 joueurs)
stats_survie_control <- df_control_complet %>%
  group_by(Round = round_number, Threshold = threshold_value) %>%
  summarise(
    Total_Participants = n_distinct(participant_unique),
    Nb_Crashes = n_distinct(participant_unique[statut_perso == "Crashes"]),
    Nb_Survivants = Total_Participants - Nb_Crashes,
    Pct_Survie = round((Nb_Survivants / Total_Participants) * 100, 1),
    .groups = "drop"
  )
print(stats_survie_control)


## Trajectoires de Stock en jeu (duo) : Réel vs Théorique (Round 2)


# On prépare proprement df_game avec tous les rounds
df_game_complet <- df_game %>%
  # On s'assure que les types sont corrects
  mutate(across(c(round_number, threshold_value, instant, ressource), as.numeric)) %>%
  # Création de l'ID unique par groupe ET par round
  mutate(group_uid = paste0(session, "_R", round_number, "_G", group_id_in_subsession)) %>%
  # Détection du crash (très important pour séparer les groupes après)
  group_by(group_uid) %>%
  mutate(group_has_crossed = any(ressource <= threshold_value, na.rm = TRUE)) %>%
  ungroup()

# On crée les sous-ensembles pour les 3 facettes (Tous / Survivants / Crashs)
df_game_no_cross <- df_game_complet %>% filter(group_has_crossed == FALSE)
df_game_with_cross <- df_game_complet %>% filter(group_has_crossed == TRUE)

# Vérification immédiate dans la console :
print("Nombre de groupes ayant crashé :")
print(n_distinct(df_game_with_cross$group_uid)) # 108


df_theo_reduit <- df_fb_ol_game_sans %>%
  rename(instant = t) %>%
  # On sélectionne les colonnes sans seuil (0)
  select(instant, 
         target_fb_0 = Ressource_FB, 
         target_ol_0 = Ressource_OL) %>%
  left_join(
    df_fb_ol_game_seuil %>%
      rename(instant = t) %>%
      # On sélectionne les colonnes avec seuils 450 et 650
      select(instant, 
             target_fb_450 = Ressource_FB_Seuil450, 
             target_fb_650 = Ressource_FB_Seuil650,
             target_ol_450 = Ressource_OL_Seuil450, 
             target_ol_650 = Ressource_OL_Seuil650),
    by = "instant"
  )

####
df_final_game <- df_game %>%
  # 1. Nettoyage des colonnes critiques
  mutate(
    instant = as.numeric(as.character(instant)),
    ressource = as.numeric(as.character(ressource)),
    threshold_value = as.numeric(as.character(threshold_value)),
    round_number = as.numeric(as.character(round_number))
  ) %>%
  # 2. On garde les rounds d'intérêt (2 et 3)
  filter(round_number %in% c(2, 3)) %>%
  # 3. Création d'un identifiant unique par groupe (puisque c'est un jeu à 2)
  # Si tes données sont par individu, utilise 'participant'
  group_by(participant, round_number) %>% 
  # 4. Détection du crash : on regarde si la ressource descend sous le seuil
  # On ignore les 5 premières secondes pour éviter les bugs d'initialisation
  mutate(has_crossed = any(ressource <= threshold_value, na.rm = TRUE)) %>%
  ungroup()




plot_round_quantiles <- function(data, r_num, type_label, seuil_focus) {
  # Filtre sur le Round et le Seuil
  subset_data <- data %>% filter(round_number == r_num, threshold_value == seuil_focus)
  
  if(nrow(subset_data) == 0) return(NULL)
  
  # On récupère les colonnes correspondantes
  col_fb <- paste0("target_fb_", seuil_focus)
  col_ol <- paste0("target_ol_", seuil_focus)
  
  ggplot(subset_data, aes(x = instant, y = ressource)) +
    
    # --- 1. COURBES THÉORIQUES ---
    geom_line(data = df_theo_game_complet, aes(y = .data[[col_fb]], linetype = "Nash (FB)"), 
              color = "royalblue", linewidth = 0.8) +
    
    geom_line(data = df_theo_game_complet, aes(y = .data[[col_ol]], linetype = "Optimum (OL)"), 
              color = "black", linewidth = 0.8) +
    
    # --- 2. DONNÉES RÉELLES (Moyenne & Écart-type) ---
    # Le ruban (Ici on garde tes quantiles 25-75% pour l'enveloppe comme demandé)
    stat_summary(fun.min = function(z) quantile(z, 0.25), 
                 fun.max = function(z) quantile(z, 0.75), 
                 geom = "ribbon", fill = "#55A868", alpha = 0.2, color = NA) +
    
    # La MOYENNE (Ligne principale)
    stat_summary(fun = mean, geom = "line", aes(color = "Réel (Moyenne)"), linewidth = 1.2) +
    
    # --- 3. SEUIL ---
    geom_hline(yintercept = seuil_focus, color = "red", linetype = "dotdash", alpha = 0.5) +
    
    # --- 4. CONFIGURATION DES LÉGENDES ---
    scale_linetype_manual(name = "Modèles Théoriques", 
                          values = c("Nash (FB)" = "dashed", "Optimum (OL)" = "dotted")) +
    
    scale_color_manual(name = "Données Expérimentales", 
                       values = c("Réel (Moyenne)" = "#228B22")) +
    
    # Cosmétique
    coord_cartesian(ylim = c(0, 800)) +
    labs(title = paste(type_label, "- Seuil", seuil_focus), 
         x = "Secondes", y = "Stock Ressource") +
    theme_minimal() +
    theme(legend.position = "bottom", 
          legend.box = "vertical",
          plot.title = element_text(face = "bold", size = 11))
}



## Graphique du niveau de ressource en jeu au round 2
p1_game <- plot_round_quantiles(df_final_game, 2, "Total", 0)
p2_game <- plot_round_quantiles(df_final_game, 2, "Total", 450)
p3_game <- plot_round_quantiles(df_final_game, 2, "Total", 650)
(p1_game|p2_game|p3_game)

#les survivants :
p2_game_surv_450 <- plot_round_quantiles(df_final_game %>% filter(!has_crossed), 2, "Survivants", 450)
p2_game_surv_650 <- plot_round_quantiles(df_final_game %>% filter(!has_crossed), 2, "Survivants", 650)
(p2_game_surv_450|p2_game_surv_650)

#les crashés:
p2_game_crashed_450 <- plot_round_quantiles(df_final_game %>% filter(has_crossed), 2, "Crashés", 450)
p2_game_crashed_650 <- plot_round_quantiles(df_final_game %>% filter(has_crossed), 2, "Crashés", 650)
(p2_game_crashed_450|p2_game_crashed_650)


## Graphique niveau de ressources en jeu au round 3
t1 <- plot_round_quantiles(df_final_game, 3, "Total", 0)
t2 <- plot_round_quantiles(df_final_game, 3, "Total", 450)
t3 <- plot_round_quantiles(df_final_game, 3, "Total", 650)
(t1|t2|t3)
#les survivants :
p3_game_surv_450 <- plot_round_quantiles(df_final_game %>% filter(!has_crossed), 3, "Survivants", 450)
p3_game_surv_650 <- plot_round_quantiles(df_final_game %>% filter(!has_crossed), 3, "Survivants", 650)
(p3_game_surv_450|p3_game_surv_650)
#les crashés:
p3_game_crashed_450 <- plot_round_quantiles(df_final_game %>% filter(has_crossed), 3, "Crashés", 450)
p3_game_crashed_650 <- plot_round_quantiles(df_final_game %>% filter(has_crossed), 3, "Crashés", 650)
(p3_game_crashed_450|p3_game_crashed_650)



# III. ANALYSE DE LA MARGE DE SÉCURITÉ (DISTANCE AU SEUIL)
# Extraction des moyennes optimales théoriques (sur les 300 secondes)
# Pour le seuil 650
opti_650_val <- mean(df_opt_threshold$Extraction_opti_T[df_opt_threshold$threshold_value == 650], na.rm = TRUE)

# Pour le seuil 450 
opti_450_val <- mean(df_opt_threshold$Extraction_opti_T[df_opt_threshold$threshold_value == 450], na.rm = TRUE)


## Valeur d'extraction optimale moyen
print(paste("Cible optimale 650 :", round(opti_650_val, 3)))
# "Cible optimale 650 : 3.77"
print(paste("Cible optimale 450 :", round(opti_450_val, 3)))
# "Cible optimale 450 : 3.843"

## Tableau descriptif de l'écart selon les conditions.
# 1. Identification automatique de la colonne (On le refait ici par sécurité)
col_nom <- grep("extraction|clics|click", colnames(df_game_complet), value = TRUE, ignore.case = TRUE)[1]

# 2. Calcul des écarts par groupe
df_ecart_groupes <- df_game_complet %>%
  filter(round_number %in% c(2, 3)) %>%
  # Utilisation de sym() pour transformer le texte en nom de colonne compréhensible par R
  mutate(val_extraction = as.numeric(as.character(!!sym(col_nom)))) %>%
  group_by(group_uid, round_number, threshold_value) %>%
  summarise(ext_moy = mean(val_extraction, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    # On suppose que opti_650_val et opti_450_val sont définis plus haut dans ton script
    cible = ifelse(threshold_value == 650, opti_650_val, opti_450_val),
    dist_optimum = ext_moy - cible, 
    Condition = ifelse(round_number == 2, "Duo (R2)", "Duo (R3)")
  ) %>%
  filter(threshold_value > 0)

# 3. Tableau récapitulatif avec Médiane
df_ecart_summary <- df_ecart_groupes %>%
  group_by(Condition, threshold_value) %>%
  summarise(
    Ecart_Moyen = mean(dist_optimum, na.rm = TRUE),
    Ecart_Median = median(dist_optimum, na.rm = TRUE), # LA MÉDIANE
    SD_Ecart = sd(dist_optimum, na.rm = TRUE),
    N = n(),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# 4. Affichage Kable (Style sombre)
kable(df_ecart_summary, 
      col.names = c("Condition", "Seuil", "Moyenne", "Médiane", "SD", "N Groupes"),
      caption = "Écarts à l'optimum (Duo)") %>%
  kable_styling(full_width = TRUE, font_size = 20) %>%
  column_spec(1:6, color = "white", background = "#1a1a1a") %>%
  row_spec(0, bold = TRUE, color = "white", background = "#333333")





# IV. ANALYSE DE LA VITESSE 

## Tableau de la proportion de personnes survivantes et le temps moyen de crash
# 1. Calcul du temps de survie par groupe
df_survie_temps <- df_game_complet %>%
  filter(round_number %in% c(2, 3)) %>%
  group_by(group_uid, round_number, threshold_value) %>%
  summarise(
    # Instant du crash ou temps max si pas de crash
    temps_survie = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else max(instant),
    a_crashe = any(ressource <= threshold_value),
    .groups = "drop"
  )

# 2. Tableau comparatif
df_comparaison_temps <- df_survie_temps %>%
  group_by(round_number, threshold_value) %>%
  summarise(
    Temps_Moyen_Survie = mean(temps_survie),
    Nb_Crashs = sum(a_crashe),
    .groups = "drop"
  )

print(df_comparaison_temps)



## Graphique comparant les temps moyen de crash par condition et par seuil.

# 1. Extraction du temps de survie pour le Control (Solo R2)
# On calcule par participant
df_survie_solo <- df_control %>%
  filter(round_number == 2) %>%
  mutate(across(c(instant, ressource, threshold_value), as.numeric)) %>%
  group_by(participant, threshold_value) %>%
  summarise(
    temps_survie = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else 300,
    Condition = "Solo (R2 Control)",
    .groups = "drop"
  )

# 2. Extraction du temps de survie pour le Jeu (Duo R3)
# On calcule par groupe (car c'est la survie du groupe qui compte)
df_survie_duo_r3 <- df_game_complet %>%
  filter(round_number == 3) %>%
  group_by(group_uid, threshold_value) %>%
  summarise(
    temps_survie = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else 300,
    Condition = "Duo (R3 Jeu)",
    .groups = "drop"
  )

# 3. Fusion des deux bases pour le graphique
df_viz_final <- bind_rows(df_survie_solo, df_survie_duo_r3) %>%
  mutate(
    Seuil = factor(threshold_value, levels = c("0", "450", "650"), 
                   labels = c("Baseline", "Low (450)", "High (650)"))
  )

ggplot(df_viz_final, aes(x = Seuil, y = temps_survie, fill = Condition)) +
  # Barres de moyennes
  stat_summary(fun = mean, geom = "bar", position = position_dodge(width = 0.8), width = 0.7) +
  # Barres d'erreur (Erreur Type)
  stat_summary(fun.data = mean_se, geom = "errorbar", 
               position = position_dodge(width = 0.8), width = 0.2) +
  
  # Couleurs harmonisées
  scale_fill_manual(values = c("Solo (R2 Control)" = "#4C72B0", "Duo (R3 Jeu)" = "#C44E52")) +
  
  labs(
    title = "Comparaison du temps de survie moyen : Solo vs Duo",
    subtitle = "Moyenne +/- erreur type | Solo (R2 Control) vs Duo (R3 Jeu)",
    y = "Secondes avant crash (max 300s)",
    x = "Seuil d'irréversibilité",
    fill = "Condition"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
# -\> Encore une fois on voit que si les gens sont seuls leur comportement ne change pas tant. -\> Cependant quand ils sont en duo avec un seuil élevé ils jouent avec plus de précaution.

  

# V. Premiers instant de franchissement de seuil
# 1. Instant de crash en SOLO (Control - R2)
# On calcule l'instant pour chaque participant unique
df_inst_solo <- df_control %>%
  mutate(across(c(instant, ressource, threshold_value), as.numeric)) %>%
  filter(round_number == 2) %>%
  group_by(participant, threshold_value) %>%
  summarise(
    instant_crash = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else 300,
    Condition = "Solo (Control)",
    .groups = "drop"
  )

# 2. Instant de crash en JEU (R2 et R3)
df_inst_jeu <- df_game_complet %>%
  filter(round_number %in% c(2, 3)) %>%
  group_by(group_uid, round_number, threshold_value) %>%
  summarise(
    # On calcule l'instant minimum de crash
    instant_crash = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else 300,
    # On utilise first() pour garantir une taille de 1 pour la Condition
    Condition = ifelse(first(round_number) == 2, "Jeu (R2)", "Jeu (R3)"),
    .groups = "drop"
  )

# 3. Fusion pour le graphique
df_comp_temps <- bind_rows(
  df_inst_solo %>% select(instant_crash, Condition, threshold_value),
  df_inst_jeu %>% select(instant_crash, Condition, threshold_value)
) %>% 
  filter(threshold_value > 0) # On exclut la baseline où on ne crashe jamais


## Graphique de barres comparant les temps moyens en seconde en fonction du seuil et du Round (solo vs duo)
ggplot(df_comp_temps, aes(x = Condition, y = instant_crash, fill = Condition)) +
  geom_boxplot(alpha = 0.6, outlier.shape = 16) +
  # Ajout de la moyenne par un point diamant
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "red") +
  facet_wrap(~threshold_value, labeller = as_labeller(c("450" = "Seuil Bas (450)", "650" = "Seuil Haut (650)"))) +
  scale_fill_manual(values = c("Solo (Control)" = "#4C72B0", "Jeu (R1)" = "#55A868", "Jeu (R3)" = "#C44E52")) +
  labs(
    title = "Comparaison de l'instant de premier crash",
    subtitle = "Moyenne indiquée par le diamant rouge | 300s = Aucune collision",
    x = "Condition",
    y = "Secondes avant franchissement"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
# -   Control plus haut que en jeu
# -   R3 plus haut que R2 mais en seuil low (450)
# -   Peut etre que les gens apprennent à se méfier en seuil 650 pour avoir le plus possible ?
 

  
## Comment un individu se comporte seul vs en groupe ?
# Round 3 vs control
# 1. Performance Solo (depuis df_control)
df_solo_perf <- df_control %>%
  filter(round_number == 2) %>%
  mutate(across(c(instant, ressource, threshold_value), as.numeric)) %>%
  group_by(participant, threshold_value) %>%
  summarise(
    instant_crash_solo = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else 300,
    .groups = "drop"
  )

# 2. Performance en Groupe (depuis df_game)
# On prend le Round 2 & 3 pour voir l'individu "expérimenté" en groupe et "débutant"
##Round 2
df_groupe_perf_r2 <- df_game_complet %>%
  filter(round_number == 2) %>%
  group_by(participant, threshold_value) %>%
  summarise(
    instant_crash_groupe = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else 300,
    .groups = "drop"
  )
##Round 3
df_groupe_perf_r3 <- df_game_complet %>%
  filter(round_number == 3) %>%
  group_by(participant, threshold_value) %>%
  summarise(
    instant_crash_groupe = if(any(ressource <= threshold_value)) min(instant[ressource <= threshold_value]) else 300,
    .groups = "drop"
  )

# 3. Fusion des deux (Inner Join pour n'avoir que ceux qui ont fait les deux)
#Round 2
df_comparaison_interne_1_2 <- inner_join(df_solo_perf, df_groupe_perf_r2, 
                                         by = c("participant", "threshold_value"))
#Round 3
df_comparaison_interne_1_3 <- inner_join(df_solo_perf, df_groupe_perf_r3, 
                                         by = c("participant", "threshold_value"))
  


# Test pour le seuil 0 (Baseline)
res_0_ctrlvsr3 <- wilcox.test(
  df_comparaison_interne_1_3$instant_crash_solo[df_comparaison_interne_1_3$threshold_value == 0],
  df_comparaison_interne_1_3$instant_crash_groupe[df_comparaison_interne_1_3$threshold_value == 0], 
  paired = TRUE
)

# Test pour le seuil 450
res_450_ctrlvsr3 <- wilcox.test(df_comparaison_interne_1_3$instant_crash_solo[df_comparaison_interne_1_3$threshold_value == 450],
                                df_comparaison_interne_1_3$instant_crash_groupe[df_comparaison_interne_1_3$threshold_value == 450], 
                                paired = TRUE)

# Test pour le seuil 650
res_650ctrlvsr3 <- wilcox.test(df_comparaison_interne_1_3$instant_crash_solo[df_comparaison_interne_1_3$threshold_value == 650],
                               df_comparaison_interne_1_3$instant_crash_groupe[df_comparaison_interne_1_3$threshold_value == 650], 
                               paired = TRUE)

# Tableau
synthese_stats <- data.frame(
  Seuil = c("Baseline (0)", "Faible (450)", "Élevé (650)"),
  P_Value = c(res_0_ctrlvsr3$p.value, res_450_ctrlvsr3$p.value, res_650ctrlvsr3$p.value)
) %>%
  mutate(Interpretation = case_when(
    is.nan(P_Value) ~ "Aucune différence (Stable)",
    P_Value > 0.05   ~ "Non significatif",
    P_Value <= 0.05 & P_Value > 0.01 ~ "Significatif (*)",
    P_Value <= 0.01  ~ "Très significatif (**)"
  ))

# Affichage du tableau dans Quarto
knitr::kable(synthese_stats, digits = 3)




###Control vs round 2
# Test pour le seuil 450
res_450_ctrlvsr2 <- wilcox.test(df_comparaison_interne_1_2$instant_crash_solo[df_comparaison_interne_1_2$threshold_value == 450],
                                df_comparaison_interne_1_2$instant_crash_groupe[df_comparaison_interne_1_2$threshold_value == 450], 
                                paired = TRUE)

# Test pour le seuil 650
res_650_ctrlvsr2 <- wilcox.test(df_comparaison_interne_1_2$instant_crash_solo[df_comparaison_interne_1_2$threshold_value == 650],
                                df_comparaison_interne_1_2$instant_crash_groupe[df_comparaison_interne_1_2$threshold_value == 650], 
                                paired = TRUE)
# Tableau
synthese_stats <- data.frame(
  Seuil = c("Faible (450)", "Élevé (650)"),
  P_Value = c(res_450_ctrlvsr2$p.value, res_650_ctrlvsr2$p.value)
) %>%
  mutate(Interpretation = case_when(
    is.nan(P_Value) ~ "Aucune différence (Stable)",
    P_Value > 0.05   ~ "Non significatif",
    P_Value <= 0.05 & P_Value > 0.01 ~ "Significatif (*)",
    P_Value <= 0.01  ~ "Très significatif (**)"
  ))
# Affichage du tableau dans Quarto
knitr::kable(synthese_stats, digits = 3)


 
# Round 2 vs round 3
# 1. Test pour le seuil 450
# On compare R2 contre R3 pour le seuil 450
res_450 <- wilcox.test(
  df_groupe_perf_r2$instant_crash_groupe[df_groupe_perf_r2$threshold_value == 450],
  df_groupe_perf_r3$instant_crash_groupe[df_groupe_perf_r3$threshold_value == 450],
  paired = TRUE
)

# 2. Test pour le seuil 650
# On compare R2 contre R3 pour le seuil 650
res_650 <- wilcox.test(
  df_groupe_perf_r2$instant_crash_groupe[df_groupe_perf_r2$threshold_value == 650],
  df_groupe_perf_r3$instant_crash_groupe[df_groupe_perf_r3$threshold_value == 650],
  paired = TRUE
)
# Tableau
synthese_stats <- data.frame(
  Seuil = c("Faible (450)", "Élevé (650)"),
  P_Value = c(res_450$p.value, res_650$p.value)
) %>%
  mutate(Interpretation = case_when(
    is.nan(P_Value) ~ "Aucune différence (Stable)",
    P_Value > 0.05   ~ "Non significatif",
    P_Value <= 0.05 & P_Value > 0.01 ~ "Significatif (*)",
    P_Value <= 0.01  ~ "Très significatif (**)"
  ))
# Affichage du tableau dans Quarto
knitr::kable(synthese_stats, digits = 3)
# On ne voit aucune différence de comportement si l'on regarde les premiers instants de crash.




# VI. Calculs des gains moyens finaux
# Quel groupe a reçu le plus de ressources à la fin ?
#Gains moyens finaux par condition 
# 1. Nettoyage et calcul du gain net pour le JEU
# --- PARTIE JEU ---
gains_jeu_indiv <- df_game_complet %>%
  filter(round_number %in% c(1, 2, 3)) %>%
  mutate(cumulative_payoff = as.numeric(as.character(cumulative_payoff))) %>%
  group_by(participant, round_number) %>%
  arrange(instant, .by_group = TRUE) %>%
  summarise(
    threshold_value = first(threshold_value),
    Gain_Final = last(cumulative_payoff) - first(cumulative_payoff),
    .groups = 'drop'
  ) %>%
  mutate(Condition = paste0("R", round_number, "_jeu"))


# 2. Nettoyage et calcul du gain net pour le CONTROL
gains_control_indiv <- df_control_complet %>%
  filter(round_number == 2) %>%
  mutate(cumulative_payoff = as.numeric(as.character(cumulative_payoff))) %>%
  group_by(participant) %>%
  arrange(instant, .by_group = TRUE) %>%
  summarise(
    threshold_value = first(threshold_value),
    Gain_Final = last(cumulative_payoff) - first(cumulative_payoff),
    .groups = 'drop'
  ) %>%
  mutate(Condition = "R2_Control")

# 3. Fusion pour le nouveau Boxplot
df_plot_gains <- bind_rows(gains_jeu_indiv, gains_control_indiv) %>%
  mutate(Condition = factor(Condition, levels = c("R2_Control", "R1_jeu", "R2_jeu", "R3_jeu")))

tableau_gains_final <- df_plot_gains %>%
  group_by(threshold_value, Condition) %>%
  summarise(Gain_Moyen = mean(Gain_Final, na.rm = TRUE), .groups = 'drop') %>%
  pivot_wider(names_from = Condition, values_from = Gain_Moyen) %>%
  arrange(threshold_value)

print("Tableau des gains moyens finaux :")
print(tableau_gains_final)

# Graphique JEU : Évolution à travers les rounds
ggplot(filter(df_plot_gains, Condition != "R2_Control"), 
       aes(x = Condition, y = Gain_Final, fill = Condition)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 1) +
  # Points pour montrer la distribution réelle
  geom_jitter(width = 0.2, alpha = 0.3, size = 0.5) +
  facet_wrap(~threshold_value, labeller = label_both) +
  scale_fill_manual(values = c("R1_jeu" = "#55A868", "R2_jeu" = "#C44E52", "R3_jeu" = "#8172B3")) +
  theme_minimal() +
  labs(
    title = "Gains Finaux en Jeu : Apprentissage par Round",
    subtitle = "Dispersion des gains nets par seuil (Rounds 1 à 3)",
    x = "Round de Jeu",
    y = "Gain Net"
  ) +
  theme(legend.position = "none")
# Graphique CONTROL : Performance Individuelle
ggplot(filter(df_plot_gains, Condition == "R2_Control"), 
       aes(x = as.factor(threshold_value), y = Gain_Final, fill = as.factor(threshold_value))) +
  geom_boxplot(alpha = 0.7, outlier.shape = 1) +
  geom_jitter(width = 0.1, alpha = 0.4, size = 0.8) +
  scale_fill_manual(values = c("0" = "#4C72B0", "450" = "#55A868", "650" = "#C44E52")) +
  theme_minimal() +
  labs(
    title = "Gains Finaux en Control (Solo)",
    subtitle = "Performance de référence sans interaction sociale",
    x = "Valeur du Seuil (Threshold)",
    y = "Gain Net"
  ) +
  theme(legend.position = "none")



###Crash vs survivants 
# 1. Préparation des gains pour le groupe JEU
gains_jeu_statut <- df_game_complet %>%
  filter(round_number %in% c(1, 2, 3)) %>%
  group_by(participant, round_number) %>%
  mutate(
    statut_calcule = if_else(any(ressource <= threshold_value & threshold_value > 0), 
                             "Crashé", "Survivant"),
    cumulative_payoff = as.numeric(as.character(cumulative_payoff))
  ) %>%
  filter(instant == max(instant)) %>%
  summarise(
    threshold_value = first(threshold_value),
    Gain_Final = first(cumulative_payoff),
    statut = first(statut_calcule),
    Condition = paste0("R", round_number, "_Jeu"),
    .groups = 'drop'
  )

# 2. Préparation des gains pour le groupe CONTROL
gains_control_statut <- df_control_complet %>%
  filter(round_number == 2) %>%
  group_by(participant) %>%
  filter(instant == max(instant)) %>%
  mutate(
    cumulative_payoff = as.numeric(as.character(cumulative_payoff)),
    # Harmonisation des noms avec le groupe JEU
    statut_final = ifelse(threshold_crossed == TRUE, "Crashé", "Survivant")
  ) %>%
  summarise(
    threshold_value = first(threshold_value),
    Gain_Final = first(cumulative_payoff),
    statut = first(statut_final), 
    Condition = "R2_Control",
    .groups = 'drop'
  )

# 3. Fusion et Tableau
gains_complets_statut <- bind_rows(gains_jeu_statut, gains_control_statut)

tableau_comparaison_statut <- gains_complets_statut %>%
  group_by(threshold_value, Condition, statut) %>%
  summarise(Gain_Moyen = mean(Gain_Final, na.rm = TRUE), .groups = 'drop') %>%
  
  # --- ÉTAPE CRUCIALE : Définir l'ordre personnalisé ---
  mutate(Condition = factor(Condition, levels = c("R2_Control", "R1_Jeu", "R2_Jeu", "R3_Jeu"))) %>%
  
  # On trie d'abord par seuil, puis par l'ordre défini dans Condition
  arrange(threshold_value, Condition) %>%
  
  # Puis on pivote
  pivot_wider(names_from = statut, values_from = Gain_Moyen)

print(tableau_comparaison_statut)

# On s'assure que les noms et l'ordre sont parfaits
gains_plot_data <- gains_complets_statut %>%
  mutate(
    Condition = factor(Condition, levels = c("R2_Control", "R1_Jeu", "R2_Jeu", "R3_Jeu")),
    statut = factor(statut, levels = c("Survivant", "Crashé"))
  )

# --- LE GRAPHIQUE ÉPURÉ (SANS POINTS) ---
ggplot(gains_plot_data, aes(x = statut, y = Gain_Final, fill = statut)) +
  
  # On garde uniquement le boxplot
  # J'ai remis 'outlier.shape = 19' (par défaut) pour voir les vraies valeurs aberrantes 
  # sans charger le graphique avec tous les points.
  geom_boxplot(alpha = 0.7) + 
  
  # Facettage
  facet_grid(threshold_value ~ Condition, scales = "free_y") +
  
  # Échelles et Couleurs
  scale_fill_manual(values = c("Crashé" = "#C44E52", "Survivant" = "#55A868")) +
  coord_cartesian(ylim = c(0, NA)) + 
  
  # Cosmétique
  theme_minimal() +
  labs(
    title = "Comparaison des Gains Finaux : Survivants vs Crashés",
    subtitle = "Analyse par Seuil et par Condition",
    y = "Gain Cumulé Final",
    x = ""
  ) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 10),
    panel.grid.minor = element_blank() # Nettoie un peu le fond
  )






# VII. MSD de la ressource en jeu.
targets_all <- df_control_FB_450 %>%
  mutate(instant = as.numeric(instant)) %>%
  select(instant, target_control_450 = Ressource_opti_T) %>%
  left_join(
    df_control_FB_650 %>% 
      mutate(instant = as.numeric(instant)) %>%
      select(instant, target_control_650 = Ressource_opti_T),
    by = "instant"
  ) %>%
  left_join(
    df_control_FB_0 %>%
      mutate(instant = as.numeric(instant))%>%
      select(instant, target_control_0 = Ressource_opti_T),
    by = "instant"
  )%>%
  left_join(
    df_fb_ol_game_sans %>% 
      mutate(instant = as.numeric(t)) %>% 
      select(instant, target_fb_game_0 = Ressource_FB, target_OL_0 = Ressource_OL), 
    by = "instant"
  ) %>%
  left_join(
    df_fb_ol_game_seuil %>%
      mutate(instant = as.numeric(t)) %>%
      select(instant, 
             target_OL_450 = Ressource_OL_Seuil450,
             target_OL_650 = Ressource_OL_Seuil650,
             target_fb_game_450= Ressource_FB_Seuil450,
             target_fb_game_650= Ressource_OL_Seuil650)
  )

##
df_game_complet <- df_game_complet %>%
  # NETTOYAGE : On repart à zéro sur les colonnes cibles et MSD
  select(-contains("target"), -contains("MSD_inst"), -contains("MSD_OL")) %>%
  # PRÉPARATION
  mutate(
    instant = as.numeric(instant),
    ressource = as.numeric(as.character(ressource))
  ) %>%
  
  # JOINTURE
  left_join(targets_all, by = "instant") %>%
  # CALCUL DES 6 INDICATEURS
  mutate(
    MSD_FB_0  = ((ressource - target_fb_game_0)^2), #Nash
    MSD_FB_450 = ((ressource - target_fb_game_450)^2),  # Optimum Social 450
    MSD_FB_650 = ((ressource - target_fb_game_650)^2),  # Optimum Social 650
    MSD_OL_0     = ((ressource - target_OL_0)^2), # Référence sans seuil
    MSD_OL_450 = ((ressource - target_OL_450)^2), #OL seuil 450
    MSD_OL_650 = ((ressource - target_OL_650)^2), #0L seuil 650
  )


# Nettoyage des colonnes administratives et démographiques
df_game_complet <- df_game_complet %>%
  select(
    -session_is_demo, 
    -date, 
    -date_value, 
    -time_started, 
    -year_of_birth, 
    -gender, 
    -nationality, 
    -marital_status, 
    -revenu_mensuel, 
    -student, 
    -study_level, 
    -study_discipline, 
    -socioprofessional_group, 
    -experiment_participation
  )


## Graph de l'évolution de la précision stratégique (Round 2)
## 1. Préparation des données filtrées par seuil
df_graph_msd_2 <- df_game_complet %>%
  filter(round_number == 2) %>%
  group_by(threshold_value, instant) %>%
  summarise(
    # On calcule toutes les moyennes
    MSD_OL_0 = mean(MSD_OL_0, na.rm = TRUE),
    MSD_FB_0 = mean(MSD_FB_0, na.rm = TRUE),
    MSD_OL_450 = mean(MSD_OL_450, na.rm = TRUE),
    MSD_FB_450 = mean(MSD_FB_450, na.rm = TRUE),
    MSD_OL_650 = mean(MSD_OL_650, na.rm = TRUE),
    MSD_FB_650 = mean(MSD_FB_650, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # ÉTAPE CLÉ : On ne garde que les courbes correspondant au seuil du panneau
  mutate(
    MSD_OptimumSocial = case_when(
      threshold_value == 0   ~ MSD_OL_0,
      threshold_value == 450 ~ MSD_OL_450,
      threshold_value == 650 ~ MSD_OL_650
    ),
    MSD_Nash = case_when(
      threshold_value == 0   ~ MSD_FB_0,
      threshold_value == 450 ~ MSD_FB_450,
      threshold_value == 650 ~ MSD_FB_650
    )
  ) %>%
  select(threshold_value, instant, MSD_Nash, MSD_OptimumSocial) %>%
  pivot_longer(cols = c(MSD_Nash, MSD_OptimumSocial), 
               names_to = "Modele", 
               values_to = "MSD_moyen")

## 2. Graphique de l'évolution de la précision
ggplot(df_graph_msd_2, aes(x = instant, y = MSD_moyen, color = Modele)) +
  geom_line(size = 1) +
  facet_wrap(~threshold_value, labeller = label_both) +
  theme_minimal() +
  # Couleurs : Nash en rouge, Optimum en vert (plus intuitif)
  scale_color_manual(values = c("MSD_Nash" = "purple", "MSD_OptimumSocial" = "#4daf4a"),
                     labels = c("Équilibre de Nash (FB)", "Optimum Social (OL)")) +
  labs(
    title = "Évolution de la précision stratégique (Round 2)",
    subtitle = "Comparaison locale : Modèle théorique vs Réel pour chaque seuil",
    x = "Temps (secondes)",
    y = "Erreur quadratique moyenne (MSD)",
    color = "Modèle"
  ) +
  theme(legend.position = "bottom")


####
df_graph_msd_3 <- df_game_complet %>%
  filter(round_number == 3) %>%
  group_by(threshold_value, instant) %>%
  summarise(
    # On calcule toutes les moyennes
    MSD_OL_0 = mean(MSD_OL_0, na.rm = TRUE),
    MSD_FB_0 = mean(MSD_FB_0, na.rm = TRUE),
    MSD_OL_450 = mean(MSD_OL_450, na.rm = TRUE),
    MSD_FB_450 = mean(MSD_FB_450, na.rm = TRUE),
    MSD_OL_650 = mean(MSD_OL_650, na.rm = TRUE),
    MSD_FB_650 = mean(MSD_FB_650, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # ÉTAPE CLÉ : On ne garde que les courbes correspondant au seuil du panneau
  mutate(
    MSD_OptimumSocial = case_when(
      threshold_value == 0   ~ MSD_OL_0,
      threshold_value == 450 ~ MSD_OL_450,
      threshold_value == 650 ~ MSD_OL_650
    ),
    MSD_Nash = case_when(
      threshold_value == 0   ~ MSD_FB_0,
      threshold_value == 450 ~ MSD_FB_450,
      threshold_value == 650 ~ MSD_FB_650
    )
  ) %>%
  select(threshold_value, instant, MSD_Nash, MSD_OptimumSocial) %>%
  pivot_longer(cols = c(MSD_Nash, MSD_OptimumSocial), 
               names_to = "Modele", 
               values_to = "MSD_moyen")

## 2. Graphique de l'évolution de la précision
ggplot(df_graph_msd_3, aes(x = instant, y = MSD_moyen, color = Modele)) +
  geom_line(size = 1) +
  facet_wrap(~threshold_value, labeller = label_both) +
  theme_minimal() +
  # Couleurs : Nash en rouge, Optimum en vert (plus intuitif)
  scale_color_manual(values = c("MSD_Nash" = "purple", "MSD_OptimumSocial" = "#4daf4a"),
                     labels = c("Équilibre de Nash (FB)", "Optimum Social (OL)")) +
  labs(
    title = "Évolution de la précision stratégique (Round 3)",
    subtitle = "Comparaison locale : Modèle théorique vs Réel pour chaque seuil",
    x = "Temps (secondes)",
    y = "Erreur quadratique moyenne (MSD)",
    color = "Modèle"
  ) +
  theme(legend.position = "bottom")




# Survivants vs Crashés en jeu
# 1. Identification des Crashes vs Survivants
df_statut_2 <- df_game_complet %>%
  filter(round_number == 2) %>%
  group_by(participant) %>%
  # Un participant est dans un groupe qui crash si la ressource atteint le seuil
  mutate(statut = if_else(any(ressource <= threshold_value), "Crashes", "Survivants")) %>%
  ungroup()

# 2. Calcul des MSD spécifiques par statut et par seuil
df_graph_statut_2 <- df_statut_2 %>%
  group_by(threshold_value, instant, statut) %>%
  summarise(
    # On prépare les moyennes locales
    m_FB_0 = mean(MSD_FB_0, na.rm = TRUE),
    m_FB_450 = mean(MSD_FB_450, na.rm = TRUE),
    m_FB_650 = mean(MSD_FB_650, na.rm = TRUE),
    m_OL_0 = mean(MSD_OL_0, na.rm = TRUE),
    m_OL_450 = mean(MSD_OL_450, na.rm = TRUE),
    m_OL_650 = mean(MSD_OL_650, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # 3. On ne garde que les deux modèles pertinents pour chaque facette
  mutate(
    OptimumSocial = case_when(
      threshold_value == 0   ~ m_OL_0,
      threshold_value == 450 ~ m_OL_450,
      threshold_value == 650 ~ m_OL_650
    ),
    Nash = case_when(
      threshold_value == 0   ~ m_FB_0,
      threshold_value == 450 ~ m_FB_450,
      threshold_value == 650 ~ m_FB_650
    )
  ) %>%
  select(threshold_value, instant, statut, OptimumSocial, Nash) %>%
  pivot_longer(cols = c(OptimumSocial, Nash), names_to = "Modele", values_to = "MSD_val")

# 4. Graphique Facet_grid (Statut en lignes, Seuil en colonnes)
ggplot(df_graph_statut_2, aes(x = instant, y = MSD_val, color = Modele)) +
  geom_line(size = 1) +
  facet_grid(statut ~ threshold_value, labeller = label_both) +
  theme_minimal() +
  scale_color_manual(values = c("Nash" = "purple", "OptimumSocial" = "grey")) +
  labs(
    title = "Round 2 : Dérive Stratégique (Survivants vs Crashes)",
    subtitle = "Comparaison du MSD local : Nash (Rouge) vs Optimum (Vert)",
    y = "Erreur quadratique moyenne (MSD)",
    x = "Temps (secondes)"
  ) +
  theme(legend.position = "bottom")


## Round 3
######Survivant vs Crashé jeu Round 3
df_statut_3 <- df_game_complet %>%
  filter(round_number == 3) %>%
  group_by(participant) %>%
  # Un participant est dans un groupe qui crash si la ressource atteint le seuil
  mutate(statut = if_else(any(ressource <= threshold_value), "Crashes", "Survivants")) %>%
  ungroup()


# 2. Calcul des MSD spécifiques par statut et par seuil
df_graph_statut_3 <- df_statut_3 %>%
  group_by(threshold_value, instant, statut) %>%
  summarise(
    # On prépare les moyennes locales
    m_OL_0 = mean(MSD_OL_0, na.rm = TRUE),
    m_OL_450 = mean(MSD_OL_450, na.rm = TRUE),
    m_OL_650 = mean(MSD_OL_650, na.rm = TRUE),
    m_FB_0 = mean(MSD_FB_0, na.rm = TRUE),
    m_FB_450 = mean(MSD_FB_450, na.rm = TRUE),
    m_FB_650 = mean(MSD_FB_650, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # 3. On ne garde que les deux modèles pertinents pour chaque facette
  mutate(
    OptimumSocial = case_when(
      threshold_value == 0   ~ m_OL_0,
      threshold_value == 450 ~ m_OL_450,
      threshold_value == 650 ~ m_OL_650
    ),
    Nash = case_when(
      threshold_value == 0   ~ m_FB_0,
      threshold_value == 450 ~ m_FB_450,
      threshold_value == 650 ~ m_FB_650
    )
  ) %>%
  select(threshold_value, instant, statut, OptimumSocial, Nash) %>%
  pivot_longer(cols = c(OptimumSocial, Nash), names_to = "Modele", values_to = "MSD_val")

# 4. Graphique Facet_grid (Statut en lignes, Seuil en colonnes)
ggplot(df_graph_statut_3, aes(x = instant, y = MSD_val, color = Modele)) +
  geom_line(size = 1) +
  facet_grid(statut ~ threshold_value, labeller = label_both) +
  theme_minimal() +
  scale_color_manual(values = c("Nash" = "purple", "OptimumSocial" = "grey")) +
  labs(
    title = "Round 3 : Dérive Stratégique (Survivants vs Crashes)",
    subtitle = "Comparaison du MSD local : Nash (Rouge) vs Optimum (Vert)",
    y = "Erreur quadratique moyenne (MSD)",
    x = "Temps (secondes)"
  ) +
  theme(legend.position = "bottom")




# MSD du groupe control
##
df_control_complet <- df_control_complet %>%
  # NETTOYAGE : On repart à zéro sur les colonnes cibles et MSD
  select(-contains("target"), -contains("MSD_inst"), -contains("MSD_OL")) %>%
  # PRÉPARATION
  mutate(
    instant = as.numeric(instant),
    ressource = as.numeric(as.character(ressource))
  ) %>%
  # JOINTURE
  left_join(targets_all, by = "instant") %>%
  # CALCUL DES 6 INDICATEURS
  mutate(
    MSD_control_fb_0  = ((ressource - target_control_0)^2), #Nash
    MSD_control_fb_450 = ((ressource - target_control_450)^2),  #  450
    MSD_control_fb_650 = ((ressource - target_control_650)^2),  #  650
  )

# Nettoyage des colonnes administratives et démographiques
df_control_complet <- df_control_complet %>%
  select(
    -session_is_demo, 
    -date, 
    -date_value, 
    -time_started, 
    -year_of_birth, 
    -gender, 
    -nationality, 
    -marital_status, 
    -revenu_mensuel, 
    -student, 
    -study_level, 
    -study_discipline, 
    -socioprofessional_group, 
    -experiment_participation
  )


## Graph de l'évolution de la précision stratégique (Round 2)
## 1. Préparation des données filtrées par seuil
df_graph_msd_2_control <- df_control_complet %>%
  filter(round_number == 2) %>%
  group_by(threshold_value, instant) %>%
  summarise(
    # On calcule toutes les moyennes
    MSD_FB_0 = mean(MSD_control_fb_0, na.rm = TRUE),
    MSD_FB_450 = mean(MSD_control_fb_450, na.rm = TRUE),
    MSD_FB_650 = mean(MSD_control_fb_650, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # ÉTAPE CLÉ : On ne garde que les courbes correspondant au seuil du panneau
  mutate(
    MSD_Nash = case_when(
      threshold_value == 0   ~ MSD_FB_0,
      threshold_value == 450 ~ MSD_FB_450,
      threshold_value == 650 ~ MSD_FB_650
    )
  ) %>%
  select(threshold_value, instant, MSD_Nash) %>%
  pivot_longer(cols = c(MSD_Nash), 
               names_to = "Modele", 
               values_to = "MSD_moyen")

## 2. Graphique de l'évolution de la précision
ggplot(df_graph_msd_2_control, aes(x = instant, y = MSD_moyen, color = Modele)) +
  geom_line(size = 1) +
  facet_wrap(~threshold_value, labeller = label_both) +
  theme_minimal() +
  # Couleurs : Nash en rouge, Optimum en vert (plus intuitif)
  scale_color_manual(values = c("MSD_Nash" = "purple"),
                     labels = c("Équilibre de Nash (FB)")) +
  labs(
    title = "Évolution de la précision stratégique en control (Round 2)",
    subtitle = "Comparaison locale : Modèle théorique vs Réel pour chaque seuil",
    x = "Temps (secondes)",
    y = "Erreur quadratique moyenne (MSD)",
    color = "Modèle"
  ) +
  theme(legend.position = "bottom")


# Survivants vs Crashés en jeu
# 1. Identification des Crashes vs Survivants
df_statut_2_control <- df_control_complet %>%
  filter(round_number == 2) %>%
  group_by(participant) %>%
  # Un participant est dans un groupe qui crash si la ressource atteint le seuil
  mutate(statut = if_else(any(ressource <= threshold_value), "Crashes", "Survivants")) %>%
  ungroup()

# 2. Calcul des MSD spécifiques par statut et par seuil
df_graph_statut_2_control <- df_statut_2_control %>%
  group_by(threshold_value, instant, statut) %>%
  summarise(
    # On prépare les moyennes locales
    m_FB_0 = mean(MSD_control_fb_0, na.rm = TRUE),
    m_FB_450 = mean(MSD_control_fb_450, na.rm = TRUE),
    m_FB_650 = mean(MSD_control_fb_650, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # 3. On ne garde que les deux modèles pertinents pour chaque facette
  mutate(
    Nash = case_when(
      threshold_value == 0   ~ m_FB_0,
      threshold_value == 450 ~ m_FB_450,
      threshold_value == 650 ~ m_FB_650
    )
  ) %>%
  select(threshold_value, instant, statut, Nash) %>%
  pivot_longer(cols = c(Nash), names_to = "Modele", values_to = "MSD_val")

# 4. Graphique Facet_grid (Statut en lignes, Seuil en colonnes)
ggplot(df_graph_statut_2_control, aes(x = instant, y = MSD_val, color = Modele)) +
  geom_line(size = 1) +
  facet_grid(statut ~ threshold_value, labeller = label_both) +
  theme_minimal() +
  scale_color_manual(values = c("Nash" = "purple")) +
  labs(
    title = "Round 2 Control : Dérive Stratégique (Survivants vs Crashes)",
    subtitle = "Comparaison du MSD local : Nash (purple))",
    y = "Erreur quadratique moyenne (MSD)",
    x = "Temps (secondes)"
  ) +
  theme(legend.position = "bottom")






  
# Analyse économétriques Jeu 
# On prépare les données pour TOUS les rounds de jeu
df_analyse_globale <- df_game_complet %>%
  filter(round_number %in% c(1, 2, 3)) %>%
  group_by(round_number, participant, threshold_value) %>%
  summarise(
    msd_opti_indiv = mean(case_when(
      threshold_value == 0   ~ MSD_OL_0,
      threshold_value == 450 ~ MSD_OL_450,
      threshold_value == 650 ~ MSD_OL_650
    ), na.rm = TRUE),
    msd_nash_indiv = mean(case_when(
      threshold_value == 0   ~ MSD_FB_0,
      threshold_value == 450 ~ MSD_FB_450,
      threshold_value == 650 ~ MSD_FB_650
    ), na.rm = TRUE),
    .groups = 'drop'
  )

###Test
test_conformite_jeu <- df_analyse_globale %>%
  group_by(round_number, threshold_value) %>%
  summarise(
    MSD_Moyen_OL = mean(msd_opti_indiv, na.rm = TRUE),
    MSD_Moyen_Nash = mean(msd_nash_indiv, na.rm = TRUE),
    
    # Test : Est-ce que l'erreur vers OL est différente de 0 ?
    p_val_OL = wilcox.test(msd_opti_indiv, mu = 0)$p.value,
    
    # Test : Est-ce que l'erreur vers Nash est différente de 0 ?
    p_val_Nash = wilcox.test(msd_nash_indiv, mu = 0)$p.value,
    
    .groups = 'drop'
  ) %>%
  mutate(
    Suit_OL = if_else(p_val_OL > 0.05, "OUI (ns)", "NON (***)"),
    Suit_Nash = if_else(p_val_Nash > 0.05, "OUI (ns)", "NON (***)")
  )

print("--- Test de Conformité : Les joueurs suivent-ils la théorie ? ---")
knitr::kable(test_conformite_jeu)


## 🧭 Typologie des Comportements Jeu
typo_comportements <- df_game_complet %>%
  filter(round_number %in% c(1, 2, 3)) %>% 
  group_by(round_number, participant, threshold_value) %>% # Ajout de round_number ici
  summarise(
    # NASH = FEEDBACK (FB)
    msd_nash = mean(case_when(
      threshold_value == 0   ~ MSD_FB_0,
      threshold_value == 450 ~ MSD_FB_450,
      threshold_value == 650 ~ MSD_FB_650
    ), na.rm = TRUE),
    # OPTIMUM = OPEN LOOP (OL)
    msd_opti = mean(case_when(
      threshold_value == 0   ~ MSD_OL_0,
      threshold_value == 450 ~ MSD_OL_450,
      threshold_value == 650 ~ MSD_OL_650
    ), na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(Typologie = if_else(msd_opti < msd_nash, "Coopératif (OL)", "Égoïste (Nash FB)"))

# Vérification
head(typo_comportements)


## 📊 Tableau de répartition Jeu
tableau_repartition_r3 <- typo_comportements %>%
  filter(round_number == 3) %>%
  group_by(threshold_value, Typologie) %>%
  summarise(Nombre = n(), .groups = 'drop') %>%
  group_by(threshold_value) %>%
  mutate(Pourcentage = round(Nombre / sum(Nombre) * 100, 1))

print("--- Répartition des profils par Seuil (Round 3) ---")
print(tableau_repartition_r3)



# Modèle : L'erreur (MSD) dépend du seuil et de l'expérience (round)
modele_jeu_msd_opti <- lm(msd_opti ~ threshold_value + round_number, data = typo_comportements)
summary(modele_jeu_msd_opti)
modele_jeu_msd_nash <- lm(msd_nash ~ threshold_value + round_number, data = typo_comportements)
summary(modele_jeu_msd_nash)

#Le seuil a un effet significatif mais pas le numéro de round.
modele_lm_jeu_ressource <- lm(ressource ~ threshold_value + round_number, data = df_game_complet)
summary(modele_lm_jeu_ressource)

modele_lm_jeu_extraction <- lm(extraction ~ threshold_value + round_number, data= df_game_complet)
summary(modele_lm_jeu_extraction)






# Analyse économétriques Control 
# On prépare les données pour TOUS les rounds de jeu
df_analyse_globale_control <- df_control_complet %>%
  filter(round_number == 2) %>%
  group_by(participant, threshold_value) %>%
  summarise(
    # On calcule l'erreur moyenne par rapport à la cible FB du seuil
    msd_fb_control = mean(case_when(
      threshold_value == 0   ~ MSD_control_fb_0,
      threshold_value == 450 ~ MSD_control_fb_450,
      threshold_value == 650 ~ MSD_control_fb_650
    ), na.rm = TRUE),
    .groups = 'drop'
  )

# 2. Test MW par Seuil
test_mw_control <- df_analyse_globale_control %>%
  group_by(threshold_value) %>%
  summarise(
    MSD_Moyen = mean(msd_fb_control, na.rm = TRUE),
    # Test à échantillon unique : l'erreur est-elle différente de 0 ?
    p_val = wilcox.test(msd_fb_control, mu = 0)$p.value,
    Signif = case_when(
      p_val < 0.01 ~ "***",
      p_val < 0.05 ~ "**",
      p_val < 0.1  ~ "*",
      TRUE ~ "ns"
    ),
    Interpretation = if_else(p_val > 0.05, "Suit le modèle", "S'écarte du modèle")
  )

print("--- Test de précision Control (Réel vs Théorique) ---")
knitr::kable(test_mw_control)

#Typologie 


#Tableau de répartition



