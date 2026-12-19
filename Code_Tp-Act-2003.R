# Configuration globale des blocs de code pour un rapport PDF propre
knitr::opts_chunk$set(
  echo = FALSE,       
  message = FALSE,    
  warning = FALSE,    
  fig.align = "center",
  out.width = "100%",
  fig.crop = FALSE
)

# Chargement des bibliothèques statistiques standards en R
library(knitr)      
library(sandwich)   
library(lmtest)     
library(car)
library(MASS)       

# Fonction pour convertir les nombres
f <- function(x, d = 1) {
  formatC(x, format = "f", digits = d, big.mark = " ", decimal.mark = ",")
}

# Fonction convertissant un coefficient log-linéaire en variation relative (%)
pct <- function(beta, d = 1) {
  f(100 * (exp(beta) - 1), d)
}

# Calcul de l'erreur quadratique moyenne (RMSE) par validation croisée
cv_rmse <- function(formule, donnees, plis) {
  # Boucle sur chaque pli k pour entraîner sur k-1 plis et prédire sur le pli k
  erreurs <- unlist(lapply(sort(unique(plis)), function(k) {
    modele_cv <- lm(formule, data = donnees[plis != k, ])
    predictions <- predict(modele_cv, newdata = donnees[plis == k, ])
    donnees$log_prix[plis == k] - predictions
  }))
  # Retourne la racine de la moyenne des erreurs au carré
  sqrt(mean(erreurs^2))
}

# Fonction d'ajout d'une courbe de lissage non paramétrique  aux graphiques
ajouter_lowess <- function(x, y) {
  lines(lowess(x, y), col = "firebrick", lwd = 2)
}

# Palette de couleurs cohérente pour distinguer les trois segments de marché
palette_segments <- c(Generaliste = "#1b9e77", Premium = "#7570b3", Luxe = "#d95f02")

# 1. Importation du jeu de données brut 
donnees_brutes <- read.csv("used_cars.csv", stringsAsFactors = FALSE, 
                           na.strings = "",fileEncoding = "UTF-8")

# Création d'une copie de travail (nommée 'donnees_autos' pour éviter tout conflit avec stats::df)
donnees_autos <- donnees_brutes

# 2. Conversion des variables textuelles numériques (retrait de '$', ',' et ' mi.')
donnees_autos$prix   <- as.numeric(gsub("[$,]", "", donnees_autos$price))
donnees_autos$milles <- as.numeric(gsub("[^0-9]", "", donnees_autos$milage))

# 3. Correction des noms de marques tronqués lors de l'extraction web sur cars.com
donnees_autos$brand[donnees_autos$brand == "Land"]  <- "Land Rover"
donnees_autos$brand[donnees_autos$brand == "Alfa"]  <- "Alfa Romeo"
donnees_autos$brand[donnees_autos$brand == "Aston"] <- "Aston Martin"

# 4. Diagnostic et recodage du type de moteur (carburant)
# IA : Claude (Anthropic) a propose le script d'inspection des valeurs manquantes de fuel_type.
# Verification : liste complete des 170 NA verifiee a la main (Tesla, Kia EV6, Ford Mustang Mach-E, etc.).
nb_carb_na   <- sum(is.na(donnees_autos$fuel_type))
nb_carb_elec <- sum(grepl("Electric", donnees_autos$engine[is.na(donnees_autos$fuel_type)]))

donnees_autos$carburant <- NA_character_
donnees_autos$carburant[donnees_autos$fuel_type %in% "Gasoline"]                    <- "Essence"
donnees_autos$carburant[donnees_autos$fuel_type %in% "Diesel"]                      <- "Diesel"
donnees_autos$carburant[donnees_autos$fuel_type %in% "E85 Flex Fuel"]               <- "FlexE85"
donnees_autos$carburant[donnees_autos$fuel_type %in% c("Hybrid", "Plug-In Hybrid")] <- "Hybride"
# Les valeurs manquantes correspondent aux véhicules 100 % électriques (Tesla, EV6, etc.)
donnees_autos$carburant[is.na(donnees_autos$fuel_type)]                             <- "Electrique"
# Fin du bloc aide par IA

# 5. Regroupement des 62 libellés de transmission en deux grandes catégories
# IA : Claude (Anthropic) utilise pour construire les expressions regulieres de nettoyage.
# Utilisation: harmonisation des variantes textuelles de boites manuelles et automatiques.
# Verification: controle croise sur l'ensemble des 62 modalites uniques de la colonne transmission.
libelle_trans <- donnees_autos$transmission
est_manuelle <- grepl("M/T", libelle_trans, fixed = TRUE) |
  (grepl("Manual|\\bMt\\b", libelle_trans, perl = TRUE) &
     !grepl("Automatic|At/Mt", libelle_trans, perl = TRUE))
est_auto <- grepl("A/T|Automatic|Auto|CVT|AT\\b|Dual Shift|Overdrive|Single-Speed|Variable|DCT",
                  libelle_trans, perl = TRUE)

donnees_autos$transmission_groupe <- NA_character_
donnees_autos$transmission_groupe[est_auto & !est_manuelle] <- "Automatique"
donnees_autos$transmission_groupe[est_manuelle]             <- "Manuelle"
# Fin du bloc aide par IA

# 6. Recodage de l'historique d'accident et du statut du titre de propriété
donnees_autos$accident_groupe <- ifelse(donnees_autos$accident == "None reported", "Non",
                                 ifelse(donnees_autos$accident == "At least 1 accident or damage reported", "Oui", NA))
donnees_autos$titre <- ifelse(donnees_autos$clean_title %in% "Yes", "Oui", "NonDeclare")

# 7. Extraction de la puissance en chevaux (HP) depuis la description du moteur
# Verification: verification manuelle sur 30 lignes aleatoires avec et sans mention HP.
contient_hp <- grepl("[0-9]+\\.?[0-9]*HP", donnees_autos$engine, perl = TRUE)
donnees_autos$hp <- NA_real_
donnees_autos$hp[contient_hp] <- as.numeric(sub("^.*?([0-9]+\\.?[0-9]*)HP.*$", "\\1",
                                                donnees_autos$engine[contient_hp], perl = TRUE))

# 8. Calcul de l'âge du véhicule (année de référence : 2024, année de production la plus récente du fichier)
donnees_autos$age <- 2024 - donnees_autos$model_year

# 9. Classification commerciale des 57 marques en trois segments de marché
marques_luxe <- c("Porsche", "Maserati", "Bentley", "Lamborghini", "Ferrari", "Rolls-Royce",
                  "Aston Martin", "McLaren", "Lotus", "Bugatti", "Maybach")
marques_premium <- c("BMW", "Mercedes-Benz", "Audi", "Lexus", "Land Rover", "Cadillac", "Tesla",
                     "Acura", "INFINITI", "Lincoln", "Jaguar", "Volvo", "Genesis", "Alfa Romeo",
                     "Rivian", "Lucid", "Polestar", "Karma", "Saab")

donnees_autos$segment <- ifelse(donnees_autos$brand %in% marques_luxe, "Luxe",
                         ifelse(donnees_autos$brand %in% marques_premium, "Premium", "Generaliste"))

# 10. Suivi séquentiel des observations retirées lors du nettoyage
suivi_nettoyage <- data.frame(Etape = "Données brutes", Conservees = nrow(donnees_autos))
filtrer_etape <- function(tableau, condition, description) {
  tableau <- tableau[condition, ]
  suivi_nettoyage <<- rbind(suivi_nettoyage,
                            data.frame(Etape = description, Conservees = nrow(tableau)))
  return(tableau)
}

donnees_autos <- filtrer_etape(donnees_autos, !(donnees_autos$brand == "Maserati" & donnees_autos$prix > 2e6),
                               "Prix aberrant (Maserati 2005 affichée à 2,95 M USD)")
donnees_autos <- filtrer_etape(donnees_autos, !is.na(donnees_autos$accident_groupe),
                               "Historique d'accident manquant")
donnees_autos <- filtrer_etape(donnees_autos, !is.na(donnees_autos$carburant),
                               "Carburant inconnu ou hydrogène")
donnees_autos <- filtrer_etape(donnees_autos, !is.na(donnees_autos$transmission_groupe),
                               "Transmission illisible")

# Sauvegarde d'une version intermédiaire avant retrait des HP manquants (pour analyse de sensibilité)
donnees_avec_na_hp <- donnees_autos
donnees_autos <- filtrer_etape(donnees_autos, !is.na(donnees_autos$hp),
                               "Puissance (HP) non mentionnée dans le moteur")

# Calcul du nombre de lignes supprimées à chaque étape
suivi_nettoyage$Retirees <- c(NA, -diff(suivi_nettoyage$Conservees))

# 11. Création des variables transformées, centrées et définition des modalités de référence
preparer_variables <- function(tableau) {
  tableau$log_prix     <- log(tableau$prix)
  tableau$km10         <- tableau$milles / 10000
  # IA : Claude (Anthropic) a propose l'idee du centrage et un brouillon de ce code.
  # Verification : predictions et R2 identiques avec et sans centrage ; valeurs de centrage choisies par l'equipe.
  tableau$age_centre   <- tableau$age - 8
  tableau$km_centre    <- tableau$km10 - 5
  # Fin du bloc aide par IA
  tableau$segment      <- factor(tableau$segment, levels = c("Generaliste", "Premium", "Luxe"))
  tableau$carburant    <- factor(tableau$carburant, levels = c("Essence", "Diesel", "FlexE85", "Hybride", "Electrique"))
  tableau$transmission <- factor(tableau$transmission_groupe, levels = c("Automatique", "Manuelle"))
  tableau$accident     <- factor(tableau$accident_groupe, levels = c("Non", "Oui"))
  tableau$titre        <- factor(tableau$titre, levels = c("Oui", "NonDeclare"))
  return(tableau)
}

donnees_autos <- preparer_variables(donnees_autos)
donnees_autos$log_hp_centre <- log(donnees_autos$hp / 300)  # Centrage logarithmique autour de 300 HP (idee du centrage : IA Claude)
rownames(donnees_autos) <- NULL

donnees_avec_na_hp <- preparer_variables(donnees_avec_na_hp)
n <- nrow(donnees_autos)
sans_hp <- is.na(donnees_avec_na_hp$hp)

kable(suivi_nettoyage[, c("Etape", "Retirees", "Conservees")],
      caption = "Bilan du nettoyage et du filtrage des observations",
      col.names = c("Étape de traitement", "Retirées", "Conservées"),
      format.args = list(big.mark = " "))

vars_quant <- donnees_autos[, c("prix", "age", "milles", "hp")]
stats_desc <- t(sapply(vars_quant, function(v) {
  c(mean(v), sd(v), quantile(v, c(0, 0.25, 0.5, 0.75, 1)))
}))
dimnames(stats_desc) <- list(
  c("Prix affiché (USD)", "Âge (années)", "Distance (milles)", "Puissance (HP)"),
  c("Moy.", "É.-T.", "Min", "Q1", "Méd.", "Q3", "Max")
)
kable(stats_desc, digits = 1,
      caption = sprintf("Statistiques descriptives de l'échantillon final (n = %s)", f(n, 0)),
      format.args = list(big.mark = " "))

asymetrie <- function(x) mean((x - mean(x))^3) / sd(x)^3
mat_cor <- cor(cbind(donnees_autos$log_prix, donnees_autos$age, donnees_autos$km10, log(donnees_autos$hp)))

# Verification : comparaison avec les asymetries calculees.
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.83)

# Prix brut (en milliers de dollars) : longue queue à droite
hist(donnees_autos$prix / 1000, breaks = seq(0, max(donnees_autos$prix) / 1000 + 25, by = 25),
     col = "grey85", main = "prix", xlab = "Prix affiché (milliers de $)", ylab = "Nombre d'annonces")
abline(v = mean(donnees_autos$prix) / 1000, col = "firebrick", lwd = 2)
abline(v = median(donnees_autos$prix) / 1000, col = "firebrick", lwd = 2, lty = 2)
# Les annonces de plus de 200 000 $ sont trop rares pour paraître dans les barres : on les marque sous l'axe
rug(donnees_autos$prix[donnees_autos$prix > 2e5] / 1000, col = "firebrick")

# Log du prix : distribution presque symétrique
hist(donnees_autos$log_prix, breaks = 40, col = "grey85",
     main = "log(prix)", xlab = "log(prix)", ylab = "Nombre d'annonces")
abline(v = mean(donnees_autos$log_prix), col = "firebrick", lwd = 2)
abline(v = median(donnees_autos$log_prix), col = "firebrick", lwd = 2, lty = 2)

par(mfrow = c(1, 3), mar = c(4, 4, 1, 1))
liste_vars <- list(
  list(donnees_autos$age, "Âge (années)"),
  list(donnees_autos$km10, "Distance (10 000 milles)"),
  list(log(donnees_autos$hp), "log(HP)")
)
for (item in liste_vars) {
  plot(item[[1]], donnees_autos$log_prix, pch = 16, cex = 0.3,
       col = adjustcolor(palette_segments[donnees_autos$segment], 0.4),
       xlab = item[[2]], ylab = "log(prix)")
  ajouter_lowess(item[[1]], donnees_autos$log_prix)
}
legend("topleft", names(palette_segments), col = palette_segments, pch = 16, bty = "n", cex = 0.8)

# Verification : effectifs compares a table().
vars_cat <- c(Segment = "segment", Carburant = "carburant",
              Transmission = "transmission", Accident = "accident")
effectifs <- do.call(rbind, lapply(names(vars_cat), function(nom) {
  tab <- table(donnees_autos[[vars_cat[nom]]])
  data.frame(Variable = c(nom, rep("", length(tab) - 1)), Modalite = names(tab),
             n = as.integer(tab), Pct = 100 * as.numeric(tab) / n)
}))
kable(effectifs, digits = 1, row.names = FALSE, format = "latex", booktabs = TRUE, linesep = "",
      caption = "Effectifs des modalités des variables catégorielles (échantillon final)",
      col.names = c("Variable", "Modalité (référence en premier)", "n", "%"))

par(mfrow = c(1, 4), mar = c(6, 4, 2, 1))
for (nom_var in c("segment", "carburant", "transmission", "accident")) {
  boxplot(donnees_autos$log_prix ~ donnees_autos[[nom_var]], las = 2, xlab = "", ylab = "log(prix)",
          main = nom_var, col = "grey85", outcex = 0.3, cex.axis = 0.8)
}
mediane_groupe <- function(nom_var) tapply(donnees_autos$prix, donnees_autos[[nom_var]], median)

mod_brut <- lm(prix ~ age + km10 + hp, data = donnees_autos)
mod_log  <- lm(log_prix ~ age_centre + km_centre + log_hp_centre, data = donnees_autos)

# IA : Claude (Anthropic) a propose la methode de Box-Cox et fourni ce code (fonction boxcox() du package MASS).
# Verification : Nous avons refais les calculs -- utilisee seulement comme confirmation du log.
bc_res <- boxcox(prix ~ age_centre + km_centre + log_hp_centre + segment +
                   carburant + transmission + accident,
                 data = donnees_autos, lambda = seq(-0.5, 0.5, by = 0.01), plotit = FALSE)
lambda_opt <- bc_res$x[which.max(bc_res$y)]
ic_bc <- range(bc_res$x[bc_res$y > max(bc_res$y) - qchisq(0.95, 1) / 2])
# Fin du bloc aide par IA

# Création d'une variable marque détaillée (regroupant les marques à < 20 annonces) pour M5
freq_marques <- table(donnees_autos$brand)
donnees_autos$marque_detail <- relevel(
  factor(ifelse(donnees_autos$brand %in% names(freq_marques)[freq_marques >= 20],
                donnees_autos$brand, "Autre")),
  ref = "Ford"
)

# Définition séquentielle des modèles candidats
liste_formules <- list(
  M1  = log_prix ~ age_centre + km_centre + log_hp_centre,
  M2  = log_prix ~ age_centre + km_centre + log_hp_centre + segment + carburant + transmission + accident,
  M3  = log_prix ~ age_centre + I(age_centre^2) + km_centre + I(km_centre^2) + log_hp_centre +
                   segment + carburant + transmission + accident,
  M4  = log_prix ~ age_centre + I(age_centre^2) + km_centre + I(km_centre^2) + log_hp_centre +
                   segment + carburant + transmission + accident +
                   age_centre:segment + log_hp_centre:segment,
  M4b = log_prix ~ age_centre + I(age_centre^2) + km_centre + I(km_centre^2) + log_hp_centre +
                   segment + carburant + transmission + accident +
                   age_centre:segment + log_hp_centre:segment + km_centre:segment,
  M4c = log_prix ~ age_centre + I(age_centre^2) + I(age_centre^3) + km_centre + I(km_centre^2) +
                   log_hp_centre + segment + carburant + transmission + accident +
                   age_centre:segment + log_hp_centre:segment,
  M5  = log_prix ~ age_centre + I(age_centre^2) + km_centre + I(km_centre^2) + log_hp_centre +
                   marque_detail + carburant + transmission + accident
)

# Séparation systématique : 20 % des données pour le test (1 ligne sur 5), 80 % pour l'entraînement
indices <- seq_len(n)
ech_test  <- donnees_autos[indices %% 5 == 0, ]
ech_train <- donnees_autos[indices %% 5 != 0, ]
plis_cv   <- ((seq_len(nrow(ech_train)) - 1) %% 10) + 1

# Évaluation comparative des critères d'information et des erreurs hors échantillon
comparaison <- do.call(rbind, lapply(names(liste_formules), function(nom) {
  modele_tr <- lm(liste_formules[[nom]], data = ech_train)
  pred_log  <- predict(modele_tr, newdata = ech_test)
  # Rétro-transformation en dollars avec facteur de correction non paramétrique de Duan
  prix_predit <- exp(pred_log) * mean(exp(resid(modele_tr)))
  
  data.frame(
    Modele    = nom,
    p         = length(coef(modele_tr)),
    R2_aj     = summary(modele_tr)$adj.r.squared,
    AIC       = AIC(modele_tr),
    BIC       = BIC(modele_tr),
    RMSE_VC   = cv_rmse(liste_formules[[nom]], ech_train, plis_cv),
    RMSE_test = sqrt(mean((ech_test$log_prix - pred_log)^2)),
    EAM_test  = mean(abs(ech_test$prix - prix_predit))
  )
}))

# Ajustement sur l'échantillon complet pour les tests emboîtés
ajustements <- lapply(liste_formules, lm, data = donnees_autos)
anova_emboites <- anova(ajustements$M1, ajustements$M2, ajustements$M3, ajustements$M4)

# Raccourcis pour citer les résultats du tableau 4 et des tests F partiels dans le texte
cmp   <- function(m, col) comparaison[comparaison$Modele == m, col]
f_val <- function(k) f(anova_emboites$F[k], 1)      # k = 2 (M1->M2), 3 (M2->M3), 4 (M3->M4)
ddl   <- function(k) anova_emboites$Df[k]

kable(comparaison, digits = c(0, 0, 3, 1, 1, 3, 3, 0),
      format.args = list(big.mark = " "),
      caption = "Performance comparée des modèles candidats (entraînés sur 80 % des données)",
      col.names = c("Modèle", "p", "R² aj.", "AIC", "BIC", "RMSE VC-10",
                    "RMSE test", "EAM test ($)"))

donnees_ref_premium <- donnees_autos
donnees_ref_premium$segment <- relevel(donnees_ref_premium$segment, ref = "Premium")
modele_ref_premium <- lm(liste_formules$M4, data = donnees_ref_premium)

modele_final <- ajustements$M4
beta <- coef(modele_final)

sommaire_final <- summary(modele_final)$coefficients
se_robuste <- sqrt(diag(vcovHC(modele_final, type = "HC3"))) # Usage de l'IA Claude (Anthropic) pour les calculs en rapport avec HC3

tableau_coefs <- data.frame(
  Beta      = sommaire_final[, 1],
  ET_OLS    = sommaire_final[, 2],
  ET_HC3    = se_robuste,
  p_HC3     = 2 * pt(-abs(sommaire_final[, 1] / se_robuste), modele_final$df.residual),
  Effet_pct = 100 * (exp(sommaire_final[, 1]) - 1)
)
tableau_coefs$Effet_pct[1] <- NA  # L'ordonnée à l'origine n'est pas un effet relatif

kable(tableau_coefs, digits = c(4, 4, 4, 3, 1),
      caption = sprintf("Estimations du modèle final M4 (n = %d, R² = %.3f, R² aj. = %.3f, sigma = %.3f).",
                        n, summary(modele_final)$r.squared,
                        summary(modele_final)$adj.r.squared, summary(modele_final)$sigma),
      col.names = c("Estimation", "É.-T. MCO", "É.-T. HC3", "Valeur p (HC3)", "Effet (%)"))

par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
# Graphiques faits a la main, car plot.lm ne permet pas de traduire les axes. Verification : comparaison avec plot(modele_final).
valeurs_ajustees <- fitted(modele_final)
res_std_graph    <- rstandard(modele_final)
lev_graph        <- hatvalues(modele_final)
couleur_points   <- adjustcolor("black", 0.4)

# 1. Résidus en fonction des valeurs ajustées (linéarité)
plot(valeurs_ajustees, resid(modele_final), pch = 16, cex = 0.3, col = couleur_points,
     main = "Résidus vs valeurs ajustées", xlab = "Valeurs ajustées", ylab = "Résidus")
abline(h = 0, lty = 3, col = "grey40")
ajouter_lowess(valeurs_ajustees, resid(modele_final))

# 2. Diagramme quantile-quantile (normalité)
qqnorm(res_std_graph, pch = 16, cex = 0.3, col = couleur_points,
       main = "Diagramme quantile-quantile", xlab = "Quantiles théoriques",
       ylab = "Résidus standardisés")
qqline(res_std_graph, lty = 3, col = "grey40")

# 3. Échelle-position (homoscédasticité)
plot(valeurs_ajustees, sqrt(abs(res_std_graph)), pch = 16, cex = 0.3, col = couleur_points,
     main = "Échelle-position", xlab = "Valeurs ajustées",
     ylab = expression(sqrt("|résidus standardisés|")))
ajouter_lowess(valeurs_ajustees, sqrt(abs(res_std_graph)))

# 4. Résidus standardisés en fonction du levier
plot(lev_graph, res_std_graph, pch = 16, cex = 0.3, col = couleur_points,
     main = "Résidus standardisés vs levier", xlab = "Levier", ylab = "Résidus standardisés")
abline(h = 0, lty = 3, col = "grey40")
abline(v = 2 * length(coef(modele_final)) / nrow(donnees_autos), lty = 3, col = "grey40")
ajouter_lowess(lev_graph, res_std_graph)
plus_grands_res <- order(-abs(res_std_graph))[1:3]
text(lev_graph[plus_grands_res], res_std_graph[plus_grands_res], labels = plus_grands_res,
     pos = 4, cex = 0.7)

# Calcul des indicateurs diagnostiques standards
test_bp <- bptest(modele_final)
residus_stud <- rstudent(modele_final)
leviers <- hatvalues(modele_final)
residus_std <- rstandard(modele_final)
nb_params <- length(beta)
vif_m3 <- vif(ajustements$M3)

# Dispersion des résidus par tranche d'âge pour illustrer l'hétéroscédasticité
sd_par_age <- tapply(resid(modele_final), cut(donnees_autos$age, c(-1, 3, 8, 15, 60)), sd)

# Réestimation sans les 10 observations ayant les plus grands résidus standardisés
top10_residus <- order(-abs(residus_std))[1:10]
modele_sans_top10 <- lm(liste_formules$M4, data = donnees_autos[-top10_residus, ])

modele_train <- lm(liste_formules$M4, data = ech_train)
intervalles_pred <- predict(modele_train, newdata = ech_test, interval = "prediction")
couverture <- ech_test$log_prix >= intervalles_pred[, "lwr"] &
              ech_test$log_prix <= intervalles_pred[, "upr"]
couverture_age <- tapply(couverture, cut(ech_test$age, c(-1, 3, 8, 15, 60)), mean)

# Calcul des pentes d'âge et élasticités-puissance par segment
pente_age <- c(G = beta["age_centre"],
               P = beta["age_centre"] + beta["age_centre:segmentPremium"])
elasticite_hp <- c(G = beta["log_hp_centre"],
                   L = beta["log_hp_centre"] + beta["log_hp_centre:segmentLuxe"])

# Fonction helper pour évaluer une combinaison linéaire de coefficients
comb_lin <- function(poids) {
  vecteur <- setNames(rep(0, nb_params), names(beta))
  vecteur[names(poids)] <- poids
  sum(vecteur * beta)
}

# Prime du segment Premium par rapport au Généraliste à 3 ans (age_centre = -5) et 15 ans (+7)
prime_prem_3ans  <- comb_lin(c(segmentPremium = 1, "age_centre:segmentPremium" = -5))
prime_prem_15ans <- comb_lin(c(segmentPremium = 1, "age_centre:segmentPremium" = 7))

# Intervalle de confiance robuste HC3 à 95 %
ic_hc3 <- function(nom_coef) {
  beta[nom_coef] + c(-1, 1) * qt(0.975, modele_final$df.residual) * se_robuste[nom_coef]
}

# Modèles d'analyse de sensibilité (avec vs sans les annonces dépourvues de HP)
formule_sensibilite <- log_prix ~ age_centre + I(age_centre^2) + km_centre + I(km_centre^2) +
                       segment + carburant + transmission + accident + titre + age_centre:segment
mod_cas_complets <- lm(formule_sensibilite, data = donnees_autos)
mod_tous_cas     <- lm(formule_sensibilite, data = donnees_avec_na_hp)
