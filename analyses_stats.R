#install.packages("readr")
#install.packages("tidyr")
#install.packages("dplyr")
#install.packages("broom")
#install.packages("ggplot2")
#install.packages("ggExtra")
#install.packages("maps")
#install.packages("RColorBrewer")
#install.packages("stargazer")
library(readr)
library(tidyr)
library(dplyr)
library(broom)
library(ggplot2)
library(ggExtra)
library(maps)
library(RColorBrewer)
library(stargazer)
#  Chargement et Nettoyage Strict

# ==========================================================
# ANALYSE CPR DYNAMIQUE AVEC SEUIL
# ==========================================================

# ----------------------------------------------------------
path <- "C:/Users/hoath/Documents/M2 ECOPSY/Stage/Anthony/data_jeu_seuil.csv"

df <- read.csv2(path, sep = ";", stringsAsFactors = FALSE) %>%
  # Conversion explicite en nombres pour éviter l'erreur 'character'
  mutate(
    ressource = as.numeric(as.character(ressource)),
    group_threshold_crossed = as.numeric(as.character(group_threshold_crossed)),
    instant = as.numeric(as.character(instant)),
    threshold_value = as.numeric(as.character(threshold_value))
  ) %>%
  # Gestion des NA pour la Baseline
  mutate(group_threshold_crossed = ifelse(is.na(group_threshold_crossed), 0, group_threshold_crossed)) %>%
  # Création des labels de traitement
  mutate(treatment_label = case_when(
    threshold_value == 0 ~ "Baseline (Pas de seuil)",
    threshold_value == 450 ~ "Seuil Low (450)",
    threshold_value == 650 ~ "Seuil High (650)"
  ))

#  Création de la variable 'ressource_viz' (survie)
# ----------------------------------------------------------
df_clean <- df %>%
  group_by(session, group_id_in_subsession) %>%
  arrange(instant) %>%
  # Détecter si le franchissement a eu lieu à cet instant ou avant
  mutate(has_ever_crossed = cumsum(group_threshold_crossed) > 0) %>%
  # Si seuil franchi, on reste au niveau du seuil, sinon ressource réelle
  mutate(ressource_viz = ifelse(has_ever_crossed, threshold_value, ressource)) %>%
  ungroup()

# Fonction pour les Graphiques
creer_graphique <- function(data, titre) {
  if(nrow(data) == 0) return(print("Pas de données pour ce graphique"))
  
  ggplot(data, aes(x = instant, y = ressource_viz, color = treatment_label)) +
    stat_summary(fun = mean, geom = "line", size = 1.2, na.rm = TRUE) +
    # Ajout des lignes de seuils pour la réf visuelle
    geom_hline(yintercept = 450, linetype = "dotted", alpha = 0.5) +
    geom_hline(yintercept = 650, linetype = "dotted", alpha = 0.5) +
    labs(title = titre, 
         subtitle = "Moyenne par traitement (la ressource tombe à 0 après franchissement)",
         x = "Temps (Instant)", y = "Ressource (Moyenne)", color = "Traitement") +
    theme_minimal()
}

# Affichage des Graphiques
# ----------------------------------------------------------
# Graphique 1 : Tous les groupes
p1 <- creer_graphique(df_clean, "Évolution de la ressource (Tous les groupes)")
print(p1)
#ici la moyenne générale montre que les ppt sans seuils consomment énormement 
#mais la consommation de ceux ayant un seuil parait bizarre dans la lecture
#malgré les seuils les gens épuisent les ressources au maximum

# Graphique 2 : Uniquement les survivants
df_survivants <- df_clean %>% 
  group_by(session, group_id_in_subsession) %>% 
  filter(all(group_threshold_crossed == 0)) %>% 
  ungroup()
p2 <- creer_graphique(df_survivants, "Ressource : Groupes n'ayant JAMAIS franchi le seuil")
print(p2)
##jolie graphique, on voit que ceux n'ayant pas de seuils consomment leur ressource jusqu'au bout.
#les seuil low et high ne consomment pas plus que le seuil en moyenne quand ils ne franchissent pas le seuil



# Graphique 3 : Uniquement ceux qui ont franchi
df_morts <- df_clean %>% 
  group_by(session, group_id_in_subsession) %>% 
  filter(any(group_threshold_crossed == 1)) %>% 
  ungroup()
p3 <- creer_graphique(df_morts, "Ressource : Groupes ayant franchi le seuil")
print(p3)

##tableaux encore plus lisibles =>

df_ressource_evol <- df_clean %>%
  mutate(
    ressource_num = as.numeric(as.character(ressource)),
    instant_num = as.numeric(as.character(instant)),
    round_num = as.numeric(as.character(round_number)),
    seuil_num = as.numeric(as.character(threshold_value))
  ) %>%
  # On calcule la ressource moyenne par traitement et par seconde
  group_by(treatment_label, instant_num) %>%
  summarise(
    Moyenne_Ressource = mean(ressource_num, na.rm = TRUE),
    Seuil = mean(seuil_num, na.rm = TRUE), # Pour tracer la ligne horizontale
    .groups = "drop"
  )

# Le Graphique
ggplot(df_ressource_evol, aes(x = instant_num, y = Moyenne_Ressource, color = treatment_label)) +
  geom_line(size = 1.2) +
  # Ajout des lignes de seuil horizontales
  geom_hline(yintercept = 650, linetype = "dashed", color = "#D55E00", alpha = 0.5) +
  geom_hline(yintercept = 450, linetype = "dashed", color = "#009E73", alpha = 0.5) +
  annotate("text", x = 5, y = 670, label = "Seuil 650", color = "#D55E00") +
  annotate("text", x = 5, y = 470, label = "Seuil 450", color = "#009E73") +
  labs(
    title = "Épuisement de la ressource commune ",
    subtitle = "Trajectoire moyenne jusqu'au franchissement du seuil",
    x = "Temps (secondes)",
    y = "Niveau de la ressource",
    color = "Traitement"
  ) +
  theme_minimal() +
  scale_x_continuous(limits = c(0, 60)) +
  scale_y_continuous(limits = c(400, 800)) # Ajusté pour bien voir les seuils

#on voit clairement en zoomant que le décrochage arrive vers 25 secondes pour seuil high
#et 50 seconde pour seuil low
##j'ai perdu le graph


###########################------------
#########################################

df_clean <- df %>%
  mutate(ressource = as.numeric(as.character(ressource))) %>%
  group_by(session, group_id_in_subsession) %>%
  arrange(instant) %>%
  # ON RECALCULE : Le crash arrive quand la ressource tombe sous le seuil
  # On ignore l'instant 0 pour éviter les bugs d'initialisation
  mutate(vrai_crash = ifelse(instant > 0 & ressource <= threshold_value & threshold_value > 0, 1, 0)) %>%
  # On crée le flag de survie basé sur notre nouveau calcul
  mutate(has_ever_crossed = cumsum(vrai_crash) > 0) %>%
  # On bloque la ressource au niveau du seuil après le crash
  mutate(ressource_viz = ifelse(has_ever_crossed, threshold_value, ressource)) %>%
  ungroup()

# On recalcule les stats de survie avec ce nouveau filtre
stats_temps_corrige <- df_clean %>%
  # On ne garde que les moments où le seuil est franchi
  filter(vrai_crash == 1) %>%
  # On trouve le premier instant par groupe
  group_by(treatment_label, session, group_id_in_subsession) %>%
  summarise(instant_du_crash = min(instant), .groups = "drop") %>%
  # On calcule les moyennes par traitement
  group_by(treatment_label) %>%
  summarise(
    Nb_Groupes_Crash = n(),
    Moyenne_Survie_Sec = round(mean(instant_du_crash), 2),
    Minimum_Sec = min(instant_du_crash),
    Maximum_Sec = max(instant_du_crash)
  )

print("--- STATS DE SURVIE (en secondes) ---")
print(stats_temps_corrige)

#  Statistiques de Franchissement (Le bilan final)
# ----------------------------------------------------------
stats_bilan <- df_clean %>%
  group_by(treatment_label, session, group_id_in_subsession) %>%
  summarise(
    # On vérifie si le groupe a échoué (1) ou non (0) sur l'ensemble de sa session
    a_echoue = as.numeric(any(group_threshold_crossed == 1)),
    .groups = "drop"
  ) %>%
  group_by(treatment_label) %>%
  summarise(
    nb_groupes = n(),
    nb_franchissements = sum(a_echoue, na.rm = TRUE),
    taux_echec_pct = round(mean(a_echoue, na.rm = TRUE) * 100, 2)
  )

print("--- TABLEAU RÉCAPITULATIF DES FRANCHISSEMENTS ---")
print(stats_bilan)
###On voit que quand il y a un seuil, la majorité des groupes (environ 88 à 89% à 10^-1) franchissent le seuil.

# Préparation avec conversion forcée
# ----------------------------------------------------------
df_payoff_clean <- df_clean %>%
  mutate(
    # On force la conversion en numérique au cas où il y aurait des caractères cachés
    payoff_num = as.numeric(as.character(payoff))
  )

#  Calcul des gains par participant
# ----------------------------------------------------------
stats_payoffs <- df_payoff_clean %>%
  group_by(treatment_label, session, group_id_in_subsession, participant) %>%
  summarise(
    # On prend la dernière valeur du payoff pour chaque participant
    gain_final = max(payoff_num, na.rm = TRUE),
    groupe_a_echoue = any(group_threshold_crossed == 1),
    .groups = "drop"
  )

#  Tableau de synthèse par traitement
# ----------------------------------------------------------
tableau_payoff_final <- stats_payoffs %>%
  group_by(treatment_label) %>%
  summarise(
    N = n(),
    Moyenne = round(mean(gain_final, na.rm = TRUE), 2),
    Mediane = round(median(gain_final, na.rm = TRUE), 2),
    SD = round(sd(gain_final, na.rm = TRUE), 2),
    Min = round(min(gain_final, na.rm = TRUE), 2),
    Max = round(max(gain_final, na.rm = TRUE), 2),
    .groups = "drop"
  )

#  Tableau Survie vs Crash
# ----------------------------------------------------------
tableau_payoff_survie <- stats_payoffs %>%
  # On exclut la baseline car personne n'échoue
  filter(treatment_label != "Baseline (Pas de seuil)") %>% 
  group_by(treatment_label, groupe_a_echoue) %>%
  summarise(
    Gain_Moyen = round(mean(gain_final, na.rm = TRUE), 2),
    Effectif = n(),
    .groups = "drop"
  )

# Affichage des résultats
print("--- TABLEAU GÉNÉRAL DES GAINS ---")
print(tableau_payoff_final)
## Le seuil permet de voir la meilleure strat, 
#en seuil High les gens ne consomment pas assez, il est inférieur aux autres.
##sans seuil ils consomment trop mais ont quand même un payoff plus élevé que s'il le seuil est élevé.
##cependant avec un seuil faible, les gens consomment en moyenne et en médiane plus que les autres groupes.



print("--- COMPARAISON SURVIE (FALSE) VS CRASH (TRUE) ---")
print(tableau_payoff_survie)
##Quand ils ne franchissent pas le seuil, les groupe gagnent environ 1,5 à 2 fois plus que s'ils le franchissaient.

#verification par rapport au nombre de groupe
df_clean %>%
  group_by(round_number, treatment_label) %>%
  summarise(nb_groupes_distincts = n_distinct(session, group_id_in_subsession)) %>%
  spread(round_number, nb_groupes_distincts)
####pas de prob de nb de groupe
#-------------------------------
#vitesse d'extraction
df_clean <- df_clean %>%
  mutate(extraction_group_num = as.numeric(as.character(extraction_group)))

stats_vitesse <- df_clean %>%
  filter(has_ever_crossed == FALSE) %>% # Uniquement avant le crash
  group_by(treatment_label) %>%
  summarise(
    Extraction_Moyenne_Sec = round(mean(extraction_group_num, na.rm = TRUE), 2),
    .groups = "drop"
  )

print(stats_vitesse)
#tableau
### treatment_label         Extraction_Moyenne_Sec
#<chr>                                    <dbl>
#  1 Baseline (Pas de seuil)              4.98
#2 Seuil High (650)                       3.87
#3 Seuil Low (450)                        5.48 
##le number one speed est le seuil low suivi de la baseline et en dernier le high.

###----------------------------
###----------------------------

df_final_analyse <- df_clean %>%
  # 1. On s'assure que les chiffres sont des chiffres
  mutate(
    extraction_indiv = as.numeric(as.character(extraction)),
    round_num = as.numeric(as.character(round_number)) # Vérifie le nom de ta colonne round
  ) %>%
  # 2. On exclut le round 1 (essai) et on ne garde qu'avant le crash
  filter(round_num > 1, has_ever_crossed == FALSE) %>% 
  # 3. On crée la variable Condition selon le round
  mutate(Condition = case_when(
    round_num == 2 ~ "Solo",
    round_num >= 3 & round_num <= 5 ~ "Duo",
    TRUE ~ "Autre"
  )) %>%
  # 4. On calcule les stats par Traitement et par Condition
  group_by(treatment_label, Condition) %>%
  summarise(
    Moyenne_Extraction = mean(extraction_indiv, na.rm = TRUE),
    Erreur_Type = sd(extraction_indiv, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )

# 5. Le Graphique de comparaison réelle

ggplot(df_final_analyse, aes(x = treatment_label, y = Moyenne_Extraction, fill = Condition)) +
  geom_bar(stat = "identity", position = position_dodge(0.8), width = 0.7) +
  geom_errorbar(aes(ymin = Moyenne_Extraction - Erreur_Type, 
                    ymax = Moyenne_Extraction + Erreur_Type),
                position = position_dodge(0.8), width = 0.2) +
  scale_fill_manual(values = c("Solo" = "#56B4E9", "Duo" = "#D55E00")) +
  labs(
    title = "Effet du passage Solo -> Duo sur l'extraction",
    subtitle = "Comparaison Round 2 (Solo) vs Rounds 3-5 (Duo) - Avant crash",
    x = "Traitement (Niveau du Seuil)",
    y = "Extraction moyenne individuelle",
    fill = "Condition"
  ) +
  theme_minimal()


####


# 1. Préparation des données par participant (moyenne par condition)
df_stats_test <- df_clean %>%
  mutate(
    extraction_indiv = as.numeric(as.character(extraction)),
    round_num = as.numeric(as.character(round_number))
  ) %>%
  # On garde les rounds Solo (2) et Duo (3 à 5) avant le crash
  filter(round_num > 1, has_ever_crossed == FALSE) %>%
  mutate(Condition = ifelse(round_num == 2, "Solo", "Duo")) %>%
  
  # REMPLACE 'participant' CI-DESSOUS PAR LE BON NOM SI BESOIN
  group_by(treatment_label, participant, Condition) %>%
  summarise(moy_extract = mean(extraction_indiv, na.rm = TRUE), .groups = "drop") %>%
  
  # On bascule en format large
  pivot_wider(names_from = Condition, values_from = moy_extract) %>%
  # On ne garde que les joueurs qui ont fait les deux (Solo ET Duo)
  filter(!is.na(Solo) & !is.na(Duo))

# 2. Calcul du tableau final avec p-value
tableau_p_value <- df_stats_test %>%
  group_by(treatment_label) %>%
  summarise(
    N_Participants = n(),
    Moyenne_Solo = round(mean(Solo), 3),
    Moyenne_Duo = round(mean(Duo), 3),
    Diff_Duo_vs_Solo = round(Moyenne_Duo - Moyenne_Solo, 3),
    # Test de Wilcoxon (non-paramétrique, idéal pour l'économie expé)
    p_value = wilcox.test(Solo, Duo, paired = TRUE)$p.value,
    Signification = case_when(
      p_value < 0.01 ~ "p < 0.01 ***",
      p_value < 0.05 ~ "p < 0.05 **",
      p_value < 0.1 ~ "p < 0.1 *",
      TRUE ~ "Non significatif"
    ),
    .groups = "drop"
  )

print("--- RÉSULTATS DES TESTS STATISTIQUES ---")
print(tableau_p_value)


##tableau stargazer pour que ça soit jolie
df_reg <- df_clean %>%
  mutate(
    extraction_indiv = as.numeric(as.character(extraction)),
    round_num = as.numeric(as.character(round_number)),
   #condition =facteur
    Condition = factor(ifelse(round_num == 2, "Solo", "Duo"), levels = c("Solo", "Duo")),
    #  traitement = facteur et Baseline = référence
    treatment_label = as.factor(treatment_label)
  ) %>%
  filter(round_num > 1, has_ever_crossed == FALSE)


# extraction ~ Condition * treatment_label regarde l'effet du Duo ET l'effet du Seuil ensemble
modele_inter <- lm(extraction_indiv ~ Condition * treatment_label, data = df_reg)

# 3. Le Stargazer
stargazer(modele_inter, 
          type = "text",
          title = "Analyse de l'extraction : Effet du Groupe et du Seuil",
          dep.var.labels = "Niveau d'extraction individuelle",
          covariate.labels = c("Condition Duo", 
                               "Seuil 450", 
                               "Seuil 650", 
                               "Duo x Seuil 450", 
                               "Duo x Seuil 650"),
          omit.stat = c("f", "ser"),
          digits = 3)
##être en solo ou duo ne change pas tant, c'est le seuil qui a un effet significatif.



