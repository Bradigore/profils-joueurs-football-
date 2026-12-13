########################################################################
# Projet Data Exploration - ING1 Génie Mathématique, CY Tech (décembre 2026)
# Profils de joueurs de football : analyse exploratoire de la saison 2024-2025
# Semy El Karra, Yani Ouazza, Mathieu Pigeon, Rayane Djouadi
#
# Script unique : il tourne d'un seul tenant, de haut en bas.
#
# MODE D'EMPLOI
# 1. Version de R : écrit et testé avec R 4.6.1 (FactoMineR 2.18).
# 2. Installer FactoMineR une seule fois : install.packages("FactoMineR")
# 3. Placer players_data_light-2024_2025.csv dans donnees/ (voir README),
#    puis prendre la racine du dépôt (le dossier qui contient donnees/ et
#    scripts/) comme répertoire de travail : setwd("chemin/vers/le/depot").
# 4. Lancer le script depuis cette racine, dans la console :
#    source("scripts/projet_foot.R"). Durée : environ 15 secondes.
#
# Le script crée lui-même figures/ (graphiques .pdf) et resultats/ (sorties
# chiffrées .txt, une par partie) : tous les chiffres du rapport en viennent.
#
# PLAN (sommaire RStudio : Ctrl + Maj + O)
#   Partie 1 : préparation des données
#   Partie 2 : analyse univariée            (chapitre 1 du cours)
#   Partie 3 : analyses bivariées           (chapitres 2, 3 et 4)
#   Partie 4 : ACP                          (chapitre 5)
#   Partie 5 : clustering                   (chapitre 6)
#   Partie 6 : compléments (seuil de 1350 minutes, défenseurs, attaquants,
#              joueurs hors profil, troncature des postes)
########################################################################

rm(list = ls())
library(FactoMineR)   # PCA() ; à installer une fois (voir mode d'emploi)
for (d in c("figures", "resultats")) dir.create(d, showWarnings = FALSE)



########################################################################
# PARTIE 1 : PRÉPARATION DES DONNÉES ----
# Import, nettoyage, tests de cohérence, variables qualitatives,
# statistiques par 90 minutes, échantillon de 1450 joueurs de champ.
# Sortie : resultats/01_preparation.txt, figures/terrain.pdf
########################################################################

sink("resultats/01_preparation.txt", split = TRUE)  # sorties citées au rapport

## 1.1 IMPORT ----
Foot <- read.csv("donnees/players_data_light-2024_2025.csv", fileEncoding = "UTF-8")
print(dim(Foot))   # attendu : 2854 165

## 1.2 MISE EN FORME ----
# 41 colonnes du groupe + Born (pour distinguer transferts et homonymes)
garder <- c("Player", "Nation", "Pos", "Squad", "Comp", "Age", "Born",
  "MP", "Starts", "Min", "X90s", "Gls", "Ast", "G.PK", "PK", "CrdY", "CrdR",
  "xG", "npxG", "xAG", "Sh", "SoT.", "Att", "Cmp.", "KP", "PrgP", "SCA90",
  "Touches", "Att.Pen", "PrgC", "PrgR", "Succ", "Succ.", "Tkl", "Int",
  "Blocks_stats_defense", "Clr", "Recov", "Won", "Won.", "Fls", "Fld_stats_misc")
Foot <- Foot[, garder]
names(Foot) <- c("Joueur", "Nation", "Poste", "Club", "Comp", "Age", "Naiss",
  "MJ", "Titul", "Minutes", "Nb90", "Buts", "PD", "ButsHP", "PenM", "CJ", "CR",
  "xG", "npxG", "xAG", "Tirs", "TirsCadPct", "PassesAtt", "PassesPct",
  "PassesCles", "PrgP", "SCA90", "Touches", "SurfAdv", "PrgC", "PrgR",
  "Dribbles", "DribblesPct", "Tacles", "Inter", "Contres", "Degag", "Recup",
  "DuelsAer", "DuelsAerPct", "Fautes", "FautesSub")
print(dim(Foot))   # attendu : 2854 42
Foot$Nation[Foot$Nation == ""] <- NA            # 7 nationalités vides
Foot$Nation <- sub(".* ", "", Foot$Nation)       # "eng ENG" -> "ENG"
Foot$Comp   <- sub("^[a-z]+ ", "", Foot$Comp)    # "fr Ligue 1" -> "Ligue 1"

## 1.3 DOUBLONS, TRANSFERTS ET HOMONYMES ----
print(sum(duplicated(Foot)))                  # lignes identiques, attendu : 0
rep_nom <- Foot$Joueur %in% Foot$Joueur[duplicated(Foot$Joueur)]
print(sum(duplicated(Foot$Joueur)))           # noms répétés, attendu : 152
n_naiss <- tapply(Foot$Naiss[rep_nom], Foot$Joueur[rep_nom],
                  function(x) length(unique(x)))
print(sum(n_naiss == 1))                      # transferts (même naissance), attendu : 147
homonymes <- names(n_naiss)[n_naiss > 1]
print(Foot[Foot$Joueur %in% homonymes, c("Joueur", "Naiss", "Club", "Minutes")])
# Noms de lignes : "Nom (Club)" pour les noms répétés (couple joueur-club unique)
rownames(Foot) <- ifelse(rep_nom, paste0(Foot$Joueur, " (", Foot$Club, ")"),
                         Foot$Joueur)
Foot$Joueur <- NULL

## 1.4 TESTS DE COHÉRENCE ----
Foot0 <- Foot   # copie avant suppression éventuelle
erreur <- Foot$Titul > Foot$MJ | Foot$Minutes > Foot$MJ * 90 |
  Foot$Minutes > 38 * 90 | Foot$Buts != Foot$ButsHP + Foot$PenM |
  Foot$npxG > Foot$xG + 0.1 | (!is.na(Foot$Age) & (Foot$Age < 15 | Foot$Age > 45))
print(sum(erreur))     # attendu : 0
pct <- c("TirsCadPct", "PassesPct", "DribblesPct", "DuelsAerPct")
print(sum(Foot[, pct] > 100, na.rm = TRUE))                                   # attendu : 0
print(sum(sapply(Foot[, sapply(Foot, is.numeric)], min, na.rm = TRUE) < 0))   # attendu : 0
Foot <- Foot[!erreur, ]
print(dim(Foot))       # attendu : 2854 41 (aucune ligne supprimée)

## 1.5 VARIABLES QUALITATIVES ----
Foot$Poste <- as.factor(Foot$Poste)
print(table(Foot$Poste))
# Poste principal = premier poste cité ("FW,MF" -> FW)
Foot$PosteSimple <- factor(substr(Foot$Poste, 1, 2), levels = c("GK", "DF", "MF", "FW"))
print(table(Foot$PosteSimple))
Foot$Comp <- as.factor(Foot$Comp)
print(table(Foot$Comp))
print(length(unique(Foot$Club))); print(length(unique(na.omit(Foot$Nation))))   # 96 clubs, 113 nations
top5 <- names(sort(table(Foot$Nation), decreasing = TRUE))[1:5]
Foot$Nat6 <- as.factor(ifelse(Foot$Nation %in% top5, Foot$Nation, "Autres"))
Foot$Nat6[is.na(Foot$Nation)] <- NA
print(table(Foot$Nat6, useNA = "ifany"))
print(summary(Foot$Age))
q <- quantile(Foot$Age, c(0.25, 0.75), na.rm = TRUE); print(q)   # bornes = Q1 et Q3
Foot$ClasseAge <- cut(Foot$Age, breaks = c(min(Foot$Age, na.rm = TRUE), q,
                      max(Foot$Age, na.rm = TRUE)), include.lowest = TRUE,
                      labels = c("Jeune", "Confirme", "Experimente"))
print(table(Foot$ClasseAge, useNA = "ifany"))

## 1.6 VARIABLES PAR 90 MINUTES ----
print(summary(Foot$Minutes))
print(sum(Foot$Minutes < 90))   # joueurs avec moins d'un match complet
n90 <- Foot$Minutes / 90  # et non Nb90, arrondi à 0 pour les petits temps de jeu
brutes <- c(Buts = "Buts", ButsHP = "ButsHP", PD = "PD", npxG = "npxG", xAG = "xAG",
  Tirs = "Tirs", Passes = "PassesAtt", PassesCles = "PassesCles", PrgP = "PrgP",
  PrgC = "PrgC", PrgR = "PrgR", Touches = "Touches", SurfAdv = "SurfAdv",
  Dribbles = "Dribbles", Tacles = "Tacles", Inter = "Inter", Contres = "Contres",
  Degag = "Degag", Recup = "Recup", DuelsAer = "DuelsAer", CJ = "CJ")
for (v in names(brutes)) Foot[[paste0(v, "90")]] <- Foot[[brutes[v]]] / n90
print(dim(Foot))       # attendu : 2854 65

## 1.7 ÉCHANTILLON POUR L'ACP ET LE CLUSTERING ----
print(sum(Foot$Minutes >= 900))   # tous postes confondus
Multi <- subset(Foot, Minutes >= 900 & PosteSimple != "GK")   # joueurs de champ
Multi <- droplevels(Multi)
print(dim(Multi))      # attendu : 1450 65
print(table(Multi$PosteSimple)); print(table(Multi$Comp))
print(colSums(is.na(Multi[, c(paste0(names(brutes), "90"), pct, "Age")])))

sink()

## 1.8 COULEURS COMMUNES À TOUS LES GRAPHIQUES ----
# Couleur principale (bleu nuit, celle des titres du rapport), teinte claire,
# couleur d'accent pour les seuils, et une couleur par poste
col_princ <- "#1F3A60"; col_clair <- "#B7C7DD"; col_accent <- "#D98E32"
col_poste <- c(DF = "#1F3A60", MF = "#6A9BC3", FW = "#D98E32")

## 1.9 LIBELLÉS EN FRANÇAIS POUR LES GRAPHIQUES ----
# Seuls les graphiques les utilisent : les sorties de resultats/ gardent les codes.
lib <- c(ButsHP90 = "Buts hors penalty", npxG90 = "Buts attendus (npxG)",
         Tirs90 = "Tirs", xAG90 = "Passes déc. attendues",
         PassesCles90 = "Passes clés", PD90 = "Passes décisives",
         Passes90 = "Passes tentées", PrgP90 = "Passes progressives",
         PrgC90 = "Conduites progressives", PrgR90 = "Réceptions progressives",
         Touches90 = "Ballons touchés", SurfAdv90 = "Touches surface adverse",
         Dribbles90 = "Dribbles réussis", Tacles90 = "Tacles",
         Inter90 = "Interceptions", Contres90 = "Contres",
         Degag90 = "Dégagements", Recup90 = "Récupérations",
         DuelsAer90 = "Duels aériens gagnés", PassesPct = "Passes réussies (%)",
         Minutes = "Minutes jouées", Age = "Âge")
lib_poste <- c(GK = "Gardien", DF = "Défenseur", MF = "Milieu", FW = "Attaquant")

## 1.10 SCHÉMA DU TERRAIN (aucun calcul) ----
# Terrain vu de dessus, l'équipe attaque vers la droite ; place les postes cités au rapport.
pdf("figures/terrain.pdf", width = 3.6, height = 2.3)
par(mar = c(0.2, 0.2, 0.2, 0.2), family = "sans")
plot.new(); plot.window(xlim = c(0, 105), ylim = c(0, 68), asp = 1)
rect(0, 0, 105, 68, col = "#EEF2F8", border = col_princ, lwd = 1.2)
segments(52.5, 0, 52.5, 68, col = col_princ)
symbols(52.5, 34, circles = 9.15, inches = FALSE, add = TRUE, fg = col_princ)
rect(0, 13.85, 16.5, 54.15, border = col_princ)            # surface de réparation
rect(88.5, 13.85, 105, 54.15, border = col_princ)
rect(-2, 30.3, 0, 37.7, col = col_princ, border = NA)       # buts
rect(105, 30.3, 107, 37.7, col = col_princ, border = NA)
pos <- data.frame(                                          # position des joueurs
  x = c(5, 22, 22, 22, 40, 40, 80, 80, 92),
  y = c(34, 34, 60, 8, 44, 24, 60, 8, 34),
  col = c("grey40", rep(col_poste["DF"], 3), rep(col_poste["MF"], 2),
          rep(col_poste["FW"], 3)), stringsAsFactors = FALSE)
points(pos$x, pos$y, pch = 19, cex = 1.1, col = pos$col)
etiq <- data.frame(                                         # position des noms
  x = c(8, 22, 22, 22, 40, 80, 80, 92),
  y = c(27.5, 40, 54, 14, 34, 54, 14, 41.5),
  nom = c("Gardien", "Axiaux", "Latéral", "Latéral", "Milieux", "Ailier", "Ailier",
          "Avant-\ncentre"), stringsAsFactors = FALSE)
text(etiq$x, etiq$y, etiq$nom, cex = 0.62, col = "grey15")
text(8.25, 10.5, "surface", cex = 0.5, col = "grey40")
arrows(60, 34, 76, 34, length = 0.06, col = "grey50")
text(68, 31, "attaque", cex = 0.55, col = "grey40")
invisible(dev.off())


########################################################################
# PARTIE 2 : ANALYSE UNIVARIÉE (chapitre 1) ----
# Résumés, moustaches de Tukey, valeurs atypiques, qualitatives.
# Sorties : resultats/02_univariee.txt, resultats/02_atypiques_liste.txt, figures/univ_*.pdf
########################################################################

sink("resultats/02_univariee.txt", split = TRUE)
print(dim(Foot)); print(dim(Multi))   # attendu : 2854 65 et 1450 65

## 2.1 RÉSUMÉS NUMÉRIQUES DES QUANTITATIVES ----
# Même fonction que le TP1, complétée par les déciles D1 et D9
resume <- function(x) round(c(moyenne = mean(x, na.rm = TRUE),
  mediane = median(x, na.rm = TRUE), ecart_type = sd(x, na.rm = TRUE),
  quantile(x, c(0, 0.1, 0.25, 0.75, 0.9, 1), na.rm = TRUE)), 2)
# Temps de jeu, âge et buts totaux : sur tous les individus (2854)
print(resume(Foot$Minutes)); print(resume(Foot$Age)); print(resume(Foot$Buts))
print(sum(is.na(Foot$Age)))       # âges manquants, attendu : 8
print(mean(Foot$Minutes < 900))   # part des individus sous le seuil de 900 minutes
print(mean(Foot$Buts == 0))       # part des individus sans aucun but sur la saison
# Qui le seuil de 900 minutes écarte-t-il ? Taux de sélection par poste
# (effectifs, puis % de chaque poste qui atteint 900 minutes : profils lignes)
sel900 <- table(poste = Foot$PosteSimple, seuil900 = Foot$Minutes >= 900)
print(addmargins(sel900))                   # attendu : 1570 individus retenus, dont 120 gardiens
print(round(100 * prop.table(sel900, 1), 1))
# Joueurs plus souvent remplaçants que titulaires (Titul < MJ / 2), hors gardiens :
# répartition par poste (%)
rempl <- Foot$Titul < Foot$MJ / 2 & Foot$PosteSimple != "GK"
print(sum(rempl))
print(round(100 * prop.table(table(droplevels(Foot$PosteSimple[rempl]))), 1))
# Six variables par 90 minutes, une par dimension du jeu, sur les 1450 joueurs :
# finition, création, progression, défense, jeu aérien, qualité de passe
quanti <- c("ButsHP90", "xAG90", "PrgP90", "Tacles90", "DuelsAer90", "PassesPct")
noms <- c(ButsHP90 = "Buts hors penalty / 90 min", xAG90 = "Passes déc. attendues / 90 min",
  PrgP90 = "Passes progressives / 90 min", Tacles90 = "Tacles / 90 min",
  DuelsAer90 = "Duels aériens gagnés / 90 min", PassesPct = "Passes réussies (%)")
print(t(sapply(Multi[, quanti], resume)))

## 2.2 VALEURS ATYPIQUES : MOUSTACHES DE TUKEY ----
# m = Q1 - 1,5 (Q3 - Q1) et M = Q3 + 1,5 (Q3 - Q1)
moustaches <- function(x) {
  Q1 <- unname(quantile(x, 0.25)); Q3 <- unname(quantile(x, 0.75))
  c(m = Q1 - 1.5 * (Q3 - Q1), M = Q3 + 1.5 * (Q3 - Q1))
}
est_atyp <- function(x) { b <- moustaches(x); x < b["m"] | x > b["M"] }
atyp <- t(sapply(quanti, function(v) {
  x <- Multi[[v]]; b <- moustaches(x)
  c(b, n_bas = sum(x < b["m"]), n_haut = sum(x > b["M"]),
    pct = 100 * mean(est_atyp(x)))
}))
print(round(atyp, 2))
# Répartition par poste des valeurs atypiques (effectifs puis %)
rep_poste <- t(sapply(quanti, function(v) table(Multi$PosteSimple[est_atyp(Multi[[v]])])))
print(rep_poste)
print(round(100 * prop.table(rep_poste, 1), 1))
# Pour comparaison : poids de chaque poste dans l'échantillon (%)
print(round(100 * prop.table(table(Multi$PosteSimple)), 1))
# Minutes et âge (tous les individus) : valeurs au-delà des moustaches ?
print(sapply(list(Minutes = Foot$Minutes, Age = na.omit(Foot$Age)),
       function(x) c(moustaches(x), n = sum(est_atyp(x)))))

## 2.3 BOÎTES PAR POSTE : LES ATYPIQUES LE RESTENT-ILS DANS LEUR POSTE ? ----
# Médianes par poste
print(round(sapply(quanti, function(v) tapply(Multi[[v]], Multi$PosteSimple, median)), 2))
# Atypiques recalculés à l'intérieur de chaque poste (moustaches propres au poste)
atyp_poste <- sapply(quanti, function(v) {
  dedans <- ave(Multi[[v]], Multi$PosteSimple, FUN = est_atyp) == 1
  glob <- est_atyp(Multi[[v]])
  c(global = sum(glob), dans_poste = sum(dedans),
    global_et_poste = sum(glob & dedans),
    pct_restent = round(100 * sum(glob & dedans) / sum(glob), 1))
})
print(t(atyp_poste))
# Bilan sur les six variables réunies
tot <- rowSums(atyp_poste[1:3, ]); print(tot)
print(round(100 * tot["global_et_poste"] / tot["global"], 1))  # % d'atypiques globaux qui le restent

## 2.4 FIGURES DES QUANTITATIVES ----
# Minutes jouées (justifie le seuil de 900 minutes, trait orange)
pdf("figures/univ_minutes.pdf", width = 7, height = 2.4)
par(mfrow = c(1, 2), mar = c(3.8, 4, 1.8, 1), cex = 0.8)
hist(Foot$Minutes, breaks = 20, col = col_clair, border = col_princ,
     main = "Histogramme", xlab = "Minutes jouées", ylab = "Effectif")
abline(v = 900, col = col_accent, lwd = 2, lty = 2)
boxplot(Foot$Minutes, horizontal = TRUE, col = col_clair, border = col_princ,
        main = "Boîte de Tukey", xlab = "Minutes jouées")
abline(v = 900, col = col_accent, lwd = 2, lty = 2)
invisible(dev.off())
# Boîtes de Tukey globales (trait orange = moustache haute M, ou basse m)
# Titres courts en français, sur deux lignes (six boîtes côte à côte)
court <- c(ButsHP90 = "Buts hors\npenalty", xAG90 = "Passes déc.\nattendues",
           PrgP90 = "Passes\nprogressives", Tacles90 = "Tacles\n",
           DuelsAer90 = "Duels aériens\ngagnés", PassesPct = "Passes\nréussies (%)")
pdf("figures/univ_box.pdf", width = 7, height = 2.6)
par(mfrow = c(1, 6), mar = c(1, 2.8, 3, 0.3), cex = 0.75)
for (v in quanti) {
  boxplot(Multi[[v]], col = col_clair, border = col_princ, main = court[v],
          cex.main = 0.85, cex = 0.5)
  abline(h = if (v == "PassesPct") atyp[v, "m"] else atyp[v, "M"],
         col = col_accent, lwd = 1.5, lty = 2)
}
invisible(dev.off())
# Boîtes par poste
pdf("figures/univ_box_poste.pdf", width = 7, height = 3.6)
par(mfrow = c(2, 3), mar = c(2.2, 4, 2, 0.5), cex = 0.75)
for (v in quanti) boxplot(Multi[[v]] ~ Multi$PosteSimple, col = col_poste,
                          main = noms[v], xlab = "",
                          ylab = if (v == "PassesPct") "%" else "par 90 minutes",
                          names = lib_poste[levels(Multi$PosteSimple)],
                          cex.main = 0.95, cex = 0.5, cex.axis = 0.8)
invisible(dev.off())
# Figures complémentaires (non reprises dans le rapport)
pdf("figures/univ_hist.pdf", width = 7, height = 4.5)
par(mfrow = c(2, 3), mar = c(4, 4, 2.5, 1))
for (v in quanti) hist(Multi[[v]], breaks = 25, col = col_clair, border = col_princ,
                       main = noms[v], xlab = v, ylab = "Effectif", cex.main = 0.9)
invisible(dev.off())
pdf("figures/univ_age_buts.pdf", width = 7, height = 3)   # repris de Yani
par(mfrow = c(1, 2))
hist(Foot$Age, breaks = 20, col = col_clair, border = col_princ,
     main = "Âge des joueurs", xlab = "Âge (ans)", ylab = "Effectif")
hist(Foot$Buts, breaks = 30, col = col_clair, border = col_princ,
     main = "Buts sur la saison", xlab = "Buts", ylab = "Effectif")
invisible(dev.off())

## 2.5 VARIABLES QUALITATIVES ----
# PosteSimple, Comp, ClasseAge, Nat6 : effectifs avec total, puis fréquences (%)
for (v in c("PosteSimple", "Comp", "ClasseAge", "Nat6")) {
  tab <- table(Foot[[v]])
  print(addmargins(tab)); print(round(100 * prop.table(tab), 1))
}
print(tapply(Foot$Club, Foot$Comp, function(x) length(unique(x))))  # clubs par championnat

pdf("figures/univ_quali.pdf", width = 7, height = 2.8)
par(mfrow = c(1, 3), mar = c(5.5, 4, 2, 0.5), cex = 0.8)
barplot(table(Foot$PosteSimple), col = c("grey70", col_poste),
        main = "Poste principal", ylab = "Effectif", ylim = c(0, 1100), las = 2,
        cex.names = 0.95, names.arg = lib_poste[names(table(Foot$PosteSimple))])
barplot(table(Foot$Comp), col = col_clair, border = col_princ, main = "Championnat",
        ylab = "Effectif", las = 2, cex.names = 0.95,
        names.arg = c("Bundesliga", "Liga", "Ligue 1", "Premier L.", "Serie A"))
barplot(table(Foot$ClasseAge), col = col_clair, border = col_princ,
        main = "Classe d'âge", ylab = "Effectif", ylim = c(0, 1400),
        cex.names = 0.9, las = 2, names.arg = c("Jeune", "Confirmé", "Expérimenté"))
invisible(dev.off())
pdf("figures/univ_nation.pdf", width = 7, height = 3)   # repris de Yani
barplot(sort(table(Foot$Nat6), decreasing = TRUE), col = col_clair, border = col_princ,
        main = "Nationalité (5 pays les plus représentés + Autres)", ylab = "Effectif")
invisible(dev.off())

sink()

## 2.6 LISTES COMPLÈTES DES ATYPIQUES (hors rapport) ----
sink("resultats/02_atypiques_liste.txt")
for (v in quanti) {
  cat("\n---", v, ": valeurs au-delà des moustaches ---\n")
  a <- Multi[est_atyp(Multi[[v]]), c("PosteSimple", "Club", "Minutes", v)]
  print(a[order(a[[v]], decreasing = (v != "PassesPct")), ])
}
sink()


########################################################################
# PARTIE 3 : ANALYSES BIVARIÉES (chapitres 2, 3 et 4) ----
# Buts ~ xG et passes progressives ~ minutes (méthode en 7 points),
# rapport de corrélation eta2 avec le poste, khi-deux poste x nationalité et poste x âge.
# Sorties : resultats/03_bivariee.txt, figures/biv_*.pdf
########################################################################

sink("resultats/03_bivariee.txt", split = TRUE)
print(dim(Multi))   # attendu : 1450 65

# Méthode du cours en 7 points, regroupée dans une fonction pour l'appliquer
# aux deux régressions de la même façon
regression7 <- function(x, y, noms_ind, newx) {
  # 2. coefficient de corrélation
  cat("Corrélation r =", round(cor(x, y), 3), "\n")
  # 3. droite de régression
  modele <- lm(y ~ x)
  print(summary(modele))
  # 4. observations atypiques : résidus standardisés hors de [-2 ; 2], puis levier
  restd <- rstandard(modele)
  levier <- influence(modele)$hat
  cat("Atypiques au-dessus de +2 :", sum(restd > 2),
      "(", round(100 * mean(restd > 2), 1), "% )\n")
  cat("Atypiques au-dessous de -2 :", sum(restd < -2),
      "(", round(100 * mean(restd < -2), 1), "% )\n")
  cat("Levier : maximum =", round(max(levier), 4),
      "; moyenne = 2/n =", round(mean(levier), 4), "\n")
  cat("Levier maximal parmi les atypiques :", round(max(levier[abs(restd) > 2]), 4), "\n")
  # Réajustement sans les atypiques (pour mesurer leur influence sur la droite)
  garde <- abs(restd) <= 2
  modele_sans <- lm(y[garde] ~ x[garde])
  cat("Sans les atypiques : coefficients =", round(coef(modele_sans), 3),
      "; R2 =", round(summary(modele_sans)$r.squared, 3), "\n")
  # 5. hypothèses sur les résidus : moyenne nulle, variance constante
  cat("Moyenne des résidus :", signif(mean(residuals(modele)), 3), "\n")
  tiers <- cut(fitted(modele), quantile(fitted(modele), c(0, 1/3, 2/3, 1)),
               include.lowest = TRUE, labels = c("bas", "moyen", "haut"))
  cat("Écart-type des résidus par tiers de valeurs prédites :\n")
  print(round(tapply(residuals(modele), tiers, sd), 3))
  # 6. coefficient de détermination
  cat("R2 (Multiple R-squared) =", round(summary(modele)$r.squared, 3), "\n")
  # 7. prévision
  prev <- predict(modele, newdata = data.frame(x = newx))
  print(round(data.frame(x = newx, prevision = prev), 2))
  list(modele = modele, restd = restd, levier = levier)
}

## 3.1 QUANTITATIF x QUANTITATIF : BUTS EN FONCTION DES xG (repris de Yani) ----
# Question : les joueurs marquent-ils autant que leurs occasions le laissaient prévoir ?
# Totaux de la saison (les deux variables sont dans la même unité : des buts),
# sur les 1450 joueurs de champ ayant joué au moins 900 minutes.
print(summary(Multi[, c("Buts", "xG")]))
R1 <- regression7(Multi$xG, Multi$Buts, rownames(Multi), newx = c(5, 10, 20))
# Sur- et sous-performeurs (résidus standardisés > 2 ou < -2) : poste
sur  <- R1$restd > 2; sous <- R1$restd < -2
print(table(Multi$PosteSimple[sur])); print(table(Multi$PosteSimple[sous]))
print(round(100 * prop.table(table(Multi$PosteSimple[sur | sous])), 1))   # répartition par poste
# Transformation logarithmique (point 5 du cours) : la variance est-elle stabilisée ?
mod_log <- lm(log(Buts + 1) ~ log(xG + 1), data = Multi)
tiers_log <- cut(fitted(mod_log), quantile(fitted(mod_log), c(0, 1/3, 2/3, 1)),
                 include.lowest = TRUE, labels = c("bas", "moyen", "haut"))
print(round(tapply(residuals(mod_log), tiers_log, sd), 3))
print(round(summary(mod_log)$r.squared, 3))
# Oui : on refait donc le point 4 sur le modèle log, dont les résidus ont une variance
# à peu près constante. Avec le modèle linéaire, les bandes +-2 repèrent surtout les
# gros tireurs, chez qui les résidus sont naturellement plus dispersés.
restd_log <- rstandard(mod_log)
sur_log <- restd_log > 2; sous_log <- restd_log < -2
print(c(sur = sum(sur_log), sous = sum(sous_log)))
print(round(100 * c(sur = mean(sur_log), sous = mean(sous_log)), 1))
print(table(Multi$PosteSimple[sur_log])); print(table(Multi$PosteSimple[sous_log]))
print(round(100 * prop.table(table(Multi$PosteSimple[sur_log | sous_log])), 1))
lev_log <- influence(mod_log)$hat
print(round(c(levier_max = max(lev_log), levier_moyen = mean(lev_log)), 4))
# Comparaison des deux listes d'atypiques (linéaire / log)
print(table(lineaire = abs(R1$restd) > 2, log = abs(restd_log) > 2))
# Même question hors penalty (les penalties gonflent les deux variables)
print(round(cor(Multi$npxG, Multi$ButsHP), 3))
print(round(coef(lm(ButsHP ~ npxG, data = Multi)), 3))

pdf("figures/biv_buts_xg.pdf", width = 7, height = 3.3)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.8)
plot(Multi$xG, Multi$Buts, pch = 19, cex = 0.5,
     col = ifelse(sur, col_accent, ifelse(sous, "grey40", col_clair)),
     main = "Buts en fonction des xG", xlab = "xG (buts attendus)", ylab = "Buts")
abline(R1$modele, col = col_princ, lwd = 2)
abline(0, 1, col = "grey50", lty = 3)
legend("topleft", c("droite de régression", "Buts = xG"), col = c(col_princ, "grey50"),
       lty = c(1, 3), lwd = c(2, 1), bty = "n", cex = 0.85)
plot(fitted(R1$modele), R1$restd, pch = 19, cex = 0.5,
     col = ifelse(sur, col_accent, ifelse(sous, "grey40", col_clair)),
     main = "Résidus standardisés", xlab = "Valeurs prédites", ylab = "Résidu standardisé")
abline(h = c(-2, 2), col = col_princ, lwd = 1.5, lty = 2)
invisible(dev.off())

## 3.2 QUANTITATIF x QUANTITATIF : PASSES PROGRESSIVES TOTALES EN FONCTION DES MINUTES ----
# Question : un total de saison mesure-t-il le style de jeu ou le temps passé sur le terrain ?
# Tous les joueurs de champ, quel que soit leur temps de jeu (les gardiens sont exclus).
Champ <- droplevels(subset(Foot, PosteSimple != "GK"))
print(dim(Champ))   # attendu : 2642 65
R2 <- regression7(Champ$Minutes, Champ$PrgP, rownames(Champ), newx = c(900, 1800, 2700))
print(table(Champ$PosteSimple[R2$restd > 2]))   # qui fait beaucoup plus de passes que prévu ?
# La même variable ramenée à 90 minutes ne dépend presque plus du temps de jeu
print(round(cor(Multi$Minutes, Multi$PrgP90), 3))
# Bilan pour plusieurs statistiques : corrélation avec les minutes, total puis par 90 min
stats <- c(Buts = "Buts90", PrgP = "PrgP90", Tacles = "Tacles90", Inter = "Inter90",
           Recup = "Recup90", Touches = "Touches90", DuelsAer = "DuelsAer90", Tirs = "Tirs90")
cor_min <- t(sapply(names(stats), function(v) c(
  total_tous = cor(Champ$Minutes, Champ[[v]]),
  par90_900min = cor(Multi$Minutes, Multi[[stats[v]]]))))
print(round(cor_min, 2))

pdf("figures/biv_prgp_minutes.pdf", width = 7, height = 3.3)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.8)
plot(Champ$Minutes, Champ$PrgP, pch = 19, cex = 0.4, col = col_clair,
     main = "Total de la saison", xlab = "Minutes jouées", ylab = "Passes progressives")
abline(R2$modele, col = col_princ, lwd = 2)
plot(Multi$Minutes, Multi$PrgP90, pch = 19, cex = 0.4, col = col_clair,
     main = "Par 90 minutes (au moins 900 min)", xlab = "Minutes jouées",
     ylab = "Passes progressives / 90 min")
abline(lm(PrgP90 ~ Minutes, data = Multi), col = col_princ, lwd = 2)
invisible(dev.off())

## 3.3 QUANTITATIF x QUALITATIF : STATISTIQUES PAR 90 MIN SELON LE POSTE (repris de Yani) ----
# Rapport de corrélation eta2 = variance inter / variance totale, calculé avec
# anova(lm(Y ~ as.factor(X))) comme dans le corrigé « Salaires »
eta2 <- function(y, x) {
  ANOVA <- anova(lm(y ~ as.factor(x)))
  n <- length(y)
  var.inter <- ANOVA$`Sum Sq`[1] / n
  var.intra <- ANOVA$`Sum Sq`[2] / n
  var.inter / (var.inter + var.intra)
}
# Exemple détaillé (Yani) : passes progressives selon le poste
# (boîtes par poste : déjà dans figures/univ_box_poste.pdf, partie 2)
print(anova(lm(PrgP90 ~ as.factor(PosteSimple), data = Multi)))
print(round(tapply(Multi$PrgP90, Multi$PosteSimple, mean), 2))
print(round(eta2(Multi$PrgP90, Multi$PosteSimple), 3))
# Toutes les variables par 90 minutes candidates à l'ACP, triées par eta2
var90 <- c("ButsHP90", "npxG90", "Tirs90", "xAG90", "PassesCles90", "PD90",
           "Passes90", "PrgP90", "PrgC90", "PrgR90", "Touches90", "SurfAdv90",
           "Dribbles90", "Tacles90", "Inter90", "Contres90", "Degag90", "Recup90",
           "DuelsAer90", "PassesPct")
tab_eta <- sapply(var90, function(v) eta2(Multi[[v]], Multi$PosteSimple))
moy_poste <- sapply(var90, function(v) tapply(Multi[[v]], Multi$PosteSimple, mean))
res_eta <- data.frame(t(round(moy_poste, 2)), eta2 = round(tab_eta, 3))
print(res_eta[order(-res_eta$eta2), ])
# Âge selon le poste (Yani) : tous les individus dont l'âge est connu, gardiens compris
Age_ok <- subset(Foot, !is.na(Age))
print(round(tapply(Age_ok$Age, Age_ok$PosteSimple, mean), 2))
print(round(eta2(Age_ok$Age, Age_ok$PosteSimple), 3))

pdf("figures/biv_eta2.pdf", width = 7, height = 3.9)
par(mar = c(11, 4.5, 2, 1), cex = 0.8)
o <- order(tab_eta, decreasing = TRUE)
barplot(tab_eta[o], col = col_princ, border = NA, las = 2, ylim = c(0, 1),
        names.arg = lib[names(tab_eta)[o]], cex.names = 0.85,
        main = "Rapport de corrélation avec le poste (défenseur, milieu, attaquant)",
        ylab = expression(eta^2))
abline(h = 0.5, col = col_accent, lty = 2)
invisible(dev.off())

## 3.4 QUALITATIF x QUALITATIF : POSTE ET NATIONALITÉ (repris de Yani) ----
# Tous les individus dont la nationalité est connue (2847)
PN <- subset(Foot, !is.na(Nat6))
cont <- table(PN$PosteSimple, PN$Nat6)
print(addmargins(cont))                         # tableau de contingence
print(round(addmargins(cont / sum(cont)), 3))   # fréquences
print(round(100 * prop.table(cont, 1), 1))      # profils lignes (nationalité selon le poste)
print(round(100 * prop.table(cont, 2), 1))      # profils colonnes (poste selon la nationalité)
print(round(100 * prop.table(table(PN$PosteSimple)), 1))   # profil moyen colonne
resultat <- chisq.test(cont)
print(round(resultat$expected, 1))
print(min(resultat$expected))                   # condition du cours : tous >= 5
print(resultat$statistic); print(resultat$parameter)   # distance du khi-deux et ddl = (4-1)(6-1) = 15
print(qchisq(0.95, resultat$parameter))         # seuil de la table au risque 5 %
print(resultat$p.value)
# Contributions à la distance (quelles cases s'écartent de l'indépendance ?)
print(round((cont - resultat$expected)^2 / resultat$expected, 1))

pdf("figures/biv_poste_nation.pdf", width = 7, height = 3.2)
par(mar = c(4, 4, 2, 6.5), cex = 0.8, xpd = TRUE)
pc <- cbind(prop.table(cont, 2), "Profil moyen" = prop.table(table(PN$PosteSimple)))
barplot(100 * pc, col = c("grey70", col_poste), border = NA,
        main = "Profils colonnes : poste selon la nationalité", ylab = "%")
legend("right", inset = c(-0.17, 0), legend = rownames(pc), fill = c("grey70", col_poste),
       bty = "n")
invisible(dev.off())


## 3.5 QUALITATIF x QUALITATIF : POSTE ET CLASSE D'ÂGE ----
# Les 8 joueurs sans âge sont exclus de ce croisement (2846 individus)
PA <- subset(Foot, !is.na(ClasseAge))
contA <- table(PA$PosteSimple, PA$ClasseAge)
print(addmargins(contA))
print(round(100 * prop.table(contA, 1), 1))      # profils lignes (classe d'âge selon le poste)
print(round(100 * prop.table(table(PA$ClasseAge)), 1))   # profil moyen
resA <- chisq.test(contA)
print(min(resA$expected))
print(resA$statistic); print(resA$parameter); print(qchisq(0.95, resA$parameter))

sink()


########################################################################
# PARTIE 4 : ACP (chapitre 5) ----
# ACP globale (1450 joueurs, 12 variables actives), puis ACP des 490 milieux.
# Sorties : resultats/04_acp.txt, figures/acp_*.pdf
########################################################################

sink("resultats/04_acp.txt", split = TRUE)
print(dim(Multi))   # attendu : 1450 65

## 4.1 CHOIX DES VARIABLES ACTIVES ----
# Candidates : les 20 statistiques par 90 minutes étudiées en bivarié.
var90 <- c("ButsHP90", "npxG90", "Tirs90", "xAG90", "PassesCles90", "PD90",
           "Passes90", "PrgP90", "PrgC90", "PrgR90", "Touches90", "SurfAdv90",
           "Dribbles90", "Tacles90", "Inter90", "Contres90", "Degag90", "Recup90",
           "DuelsAer90", "PassesPct")
# Paires de variables très corrélées (|r| > 0,8) : on n'en garde qu'une par paire
C <- cor(Multi[, var90]); C[upper.tri(C, diag = TRUE)] <- NA
w <- which(abs(C) > 0.8, arr.ind = TRUE)
paires <- data.frame(v1 = rownames(C)[w[, 1]], v2 = colnames(C)[w[, 2]], r = round(C[w], 3))
print(paires[order(-abs(paires$r)), ])
# Choix (justifié dans le rapport) :
#  Touches90 ~ Passes90 (0,99) -> Passes90 ; PassesCles90 ~ xAG90 -> xAG90 (qualité
#  des passes, moins de bruit) ; ButsHP90, Tirs90, SurfAdv90 ~ npxG90 -> npxG90
#  (moins d'atypiques que les buts) ; PD90 écarté (résultat bruité de xAG90) ;
#  Recup90 et Contres90 écartés pour ne pas surpondérer la défense.
# 12 variables actives, réparties entre les dimensions du jeu :
actives <- c(
  "npxG90", "PrgR90", "Dribbles90",          # attaque : finition, appels, dribbles
  "xAG90", "PrgP90", "PrgC90",               # création : passes et conduites qui font avancer
  "Passes90", "PassesPct",                   # construction : volume et sûreté de passe
  "Tacles90", "Inter90", "Degag90", "DuelsAer90")  # défense
noms_act <- c(npxG90 = "Buts attendus", PrgR90 = "Réceptions progr.",
  Dribbles90 = "Dribbles", xAG90 = "Passes décisives attendues",
  PrgP90 = "Passes progr.", PrgC90 = "Conduites progr.", Passes90 = "Passes tentées",
  PassesPct = "% passes réussies", Tacles90 = "Tacles", Inter90 = "Interceptions",
  Degag90 = "Dégagements", DuelsAer90 = "Duels aériens gagnés")
# Vérification : plus aucune paire au-dessus de 0,8 parmi les actives
print(max(abs(cor(Multi[, actives])[upper.tri(diag(12))])))
print(round(cor(Multi[, actives]), 2))

## 4.2 ACP GLOBALE ----
# Tableau : 12 actives + variables supplémentaires (minutes, âge, poste, championnat)
Tab <- Multi[, c(actives, "Minutes", "Age", "PosteSimple", "Comp")]
Tab[, 1:12] <- scale(Tab[, 1:12])    # centrer-réduire, comme dans le cours
print(round(apply(Tab[, 1:12], 2, mean), 3)); print(round(apply(Tab[, 1:12], 2, sd), 3))
ACP <- PCA(Tab, scale.unit = TRUE, ncp = 12, quanti.sup = 13:14, quali.sup = 15:16,
           graph = FALSE)

# 2.a Valeurs propres et nombre d'axes (inertie cumulée ~70 % et règle du coude)
print(round(ACP$eig, 2))
pdf("figures/acp_eig.pdf", width = 7, height = 2.8)
par(mar = c(3, 4, 2, 1), cex = 0.8)
b <- barplot(ACP$eig[, 2], names.arg = 1:nrow(ACP$eig), col = c(rep(col_princ, 3), rep(col_clair, nrow(ACP$eig) - 3)),
        border = NA, main = "Pourcentage d'inertie par axe", ylab = "% d'inertie")
lines(b, ACP$eig[, 2], type = "b", pch = 19, col = col_accent)
invisible(dev.off())

# 2.b Variables : corrélations, cos2, contributions
print(round(ACP$var$cor[, 1:4], 2))
print(round(ACP$var$cos2[, 1:4], 2))
print(round(ACP$var$contrib[, 1:4], 1))
print(100 / 12)    # contribution moyenne d'une variable (%)
# Variables supplémentaires : minutes et âge
print(round(ACP$quanti.sup$cor[, 1:4], 2))

# 2.c Individus : cos2 et contributions (contribution moyenne = 100 / n)
print(100 / nrow(Tab))
contrib_max <- apply(ACP$ind$contrib[, 1:2], 2, max); print(round(contrib_max, 2))
# Nombre de joueurs dont la contribution dépasse 10 fois la moyenne, axes 1 et 2
print(colSums(ACP$ind$contrib[, 1:2] > 10 * 100 / nrow(Tab)))
# Qualité de représentation dans le plan 1-2
q12 <- rowSums(ACP$ind$cos2[, 1:2])
print(round(summary(q12), 3)); print(round(mean(q12 > 0.5), 3))
# Individu le plus contributeur : testé en individu supplémentaire (ind.sup)
plus_contrib <- which.max(ACP$ind$contrib[, 1]); print(rownames(Tab)[plus_contrib])
print(round(ACP$ind$contrib[plus_contrib, 1:2], 2))
ACP_sans <- PCA(Tab, scale.unit = TRUE, ncp = 5, quanti.sup = 13:14, quali.sup = 15:16,
                ind.sup = plus_contrib, graph = FALSE)
print(round(cbind(avec = ACP$eig[1:5, 1], sans = ACP_sans$eig[1:5, 1]), 3))

# 2.d Qualitatives supplémentaires : coordonnées des modalités (centres de gravité)
print(round(ACP$quali.sup$coord[, 1:3], 2))
print(round(ACP$quali.sup$eta2[, 1:4], 3))   # eta2 entre chaque axe et le poste / le championnat
# Moyennes des coordonnées par poste (même information, lue directement)
print(round(sapply(1:3, function(k) tapply(ACP$ind$coord[, k], Tab$PosteSimple, mean)), 2))

# 2.e Graphiques : cercle des corrélations et individus colorés par poste
# Cercles des corrélations dessinés en R de base à partir de ACP$var$coord et
# ACP$quanti.sup$coord (mêmes coordonnées que plot.PCA). Les noms des variables
# sont traduits et rangés de chaque côté du cercle, écartés les uns des autres et
# reliés à leur flèche par un trait fin, pour qu'aucune étiquette n'en recouvre une autre.
lib2 <- c(lib, Minutes = "Minutes\njouées", Age = "Âge")
lib2[c("npxG90", "xAG90", "PrgP90", "PrgC90", "PrgR90", "Dribbles90", "Passes90",
       "PassesPct", "DuelsAer90")] <- c("Buts attendus", "Passes déc.\nattendues",
       "Passes\nprogressives", "Conduites\nprogressives", "Réceptions\nprogressives",
       "Dribbles\nréussis", "Passes\ntentées", "Passes\nréussies (%)", "Duels aériens\ngagnés")
cercle <- function(ax) {
  co <- rbind(ACP$var$coord[, ax], ACP$quanti.sup$coord[, ax])
  sup <- rownames(co) %in% rownames(ACP$quanti.sup$coord)
  pct <- function(k) sub(".", ",", sprintf("%.1f", ACP$eig[k, 2]), fixed = TRUE)
  plot(0, 0, type = "n", asp = 1, xlim = c(-2.25, 2.25), ylim = c(-1.45, 1.6),
       axes = FALSE, xlab = "", ylab = "",
       main = sprintf("Axe %d (%s %%) et axe %d (%s %%)", ax[1], pct(ax[1]), ax[2], pct(ax[2])),
       cex.main = 1)
  symbols(0, 0, circles = 1, inches = FALSE, add = TRUE, fg = "grey40")
  segments(c(-1, 0), c(0, -1), c(1, 0), c(0, 1), lty = 3, col = "grey60")  # axes limités au cercle
  col <- ifelse(sup, col_accent, col_princ)
  arrows(0, 0, co[, 1], co[, 2], length = 0.06, col = col, lwd = 1.3)
  # Étiquettes des variables actives : côté droit si la flèche pointe à droite, sinon
  # côté gauche ; sur chaque côté, ordre vertical des flèches, avec un écart minimal
  for (cote in c(-1, 1)) {
    i <- which(sign(co[, 1] + 1e-9) == cote & !sup)
    if (!length(i)) next
    i <- i[order(co[i, 2])]
    # écart minimal proportionnel au nombre de lignes des deux étiquettes voisines
    nl <- 1 + grepl("\n", lib2[rownames(co)[i]], fixed = TRUE)
    y <- co[i, 2]
    for (j in seq_along(y)[-1]) y[j] <- max(y[j], y[j - 1] + 0.11 * (nl[j - 1] + nl[j]) + 0.06)
    y <- y - (mean(y) - mean(co[i, 2]))   # recentrage : l'écart entre étiquettes est conservé
    x <- cote * 1.12
    segments(co[i, 1], co[i, 2], x - cote * 0.03, y, col = "grey75", lwd = 0.6)
    text(x, y, lib2[rownames(co)[i]], adj = c(if (cote > 0) 0 else 1, 0.5),
         cex = 0.8, col = col_princ)
  }
  # Variables supplémentaires (flèches très courtes) : rappel en bas à droite
  text(2.25, -1.45, "En orange : minutes jouées et âge\n(variables supplémentaires)",
       adj = c(1, 0), cex = 0.68, col = col_accent, font = 3)
}
for (ax in list(c(1, 2), c(1, 3))) {
  pdf(sprintf("figures/acp_var%d%d.pdf", ax[1], ax[2]), width = 4, height = 3.25)
  par(mar = c(0.3, 0.3, 1.6, 0.3), family = "sans")
  cercle(ax)
  invisible(dev.off())
}
pdf("figures/acp_ind.pdf", width = 7, height = 3.6)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.75)
for (ax in list(c(1, 2), c(1, 3))) {
  plot(ACP$ind$coord[, ax], pch = 19, cex = 0.35, col = col_poste[as.character(Tab$PosteSimple)],
       xlab = sprintf("Axe %d (%.1f %%)", ax[1], ACP$eig[ax[1], 2]),
       ylab = sprintf("Axe %d (%.1f %%)", ax[2], ACP$eig[ax[2], 2]),
       main = sprintf("Joueurs dans le plan %d-%d", ax[1], ax[2]))
  abline(h = 0, v = 0, col = "grey60", lty = 3)
  points(ACP$quali.sup$coord[c("DF", "MF", "FW"), ax], pch = 23, cex = 1.6,
         bg = col_poste, col = "black")
  legend("topright", lib_poste[c("DF", "MF", "FW")], col = col_poste, pch = 19, bty = "n",
         cex = 0.9)
}
invisible(dev.off())

## 4.3 ACP DES MILIEUX (pour le clustering des milieux, partie 5) ----
Milieux <- droplevels(subset(Multi, PosteSimple == "MF"))
print(dim(Milieux))   # attendu : 490 65
# Variables adaptées aux milieux : liste de Yani (10 variables) complétée par PrgR90
# (récupération, construction, progression, création, présence offensive)
cand_mil <- c("Tacles90", "Inter90", "Recup90", "Touches90", "PrgP90", "PassesPct",
              "PrgC90", "Dribbles90", "xAG90", "npxG90", "PrgR90")
Cm <- cor(Milieux[, cand_mil]); Cm[upper.tri(Cm, diag = TRUE)] <- NA
wm <- which(abs(Cm) > 0.8, arr.ind = TRUE)
print(data.frame(v1 = rownames(Cm)[wm[, 1]], v2 = colnames(Cm)[wm[, 2]], r = round(Cm[wm], 3)))
# Touches90 ~ PrgP90 (0,81) : on garde PrgP90, plus révélatrice du style
act_mil <- c("Tacles90", "Inter90", "Recup90",      # récupération
             "PrgP90", "PassesPct",                 # construction
             "PrgC90", "Dribbles90",                # progression balle au pied
             "xAG90", "npxG90", "PrgR90")           # création et présence offensive
p_mil <- length(act_mil); print(p_mil)   # attendu : 10
Cm2 <- cor(Milieux[, act_mil]); print(round(max(abs(Cm2[upper.tri(Cm2)])), 3))
TabM <- Milieux[, c(act_mil, "Minutes", "Age", "Poste", "Comp")]
TabM[, 1:p_mil] <- scale(TabM[, 1:p_mil])
ACPm <- PCA(TabM, scale.unit = TRUE, ncp = p_mil, quanti.sup = p_mil + 1:2,
            quali.sup = p_mil + 3:4, graph = FALSE)
print(round(ACPm$eig, 2))
print(round(ACPm$var$cor[, 1:4], 2))
print(round(ACPm$var$contrib[, 1:4], 1))
print(round(ACPm$quanti.sup$cor[, 1:4], 2))
pdf("figures/acpm_var12.pdf", width = 5.5, height = 5.5)
print(plot.PCA(ACPm, choix = "var", axes = c(1, 2), col.var = col_princ, col.quanti.sup = col_accent,
         title = "Milieux : cercle des corrélations (axes 1 et 2)", cex = 0.8))
invisible(dev.off())

sink()


########################################################################
# PARTIE 5 : CLUSTERING (chapitre 6) ----
# CAH (Ward) pour choisir k, puis k-means (50 initialisations) :
# analyse globale (1450 joueurs), puis zoom sur les 490 milieux.
# Sorties : resultats/05_clustering.txt, resultats/05_classes_*.txt, figures/clus_*.pdf
########################################################################

sink("resultats/05_clustering.txt", split = TRUE)
print(dim(Tab)); print(dim(TabM))   # attendu : 1450 16 et 490 14

col_classe <- c("#1F3A60", "#6A9BC3", "#D98E32", "#8C8C8C", "#B5533C")

## 5.0 OUTILS COMMUNS (classification, R2, choix de k) ----
# (eta2(), rapport de corrélation, est défini en partie 3.3)
# Taux d'accord entre deux partitions (classes appariées une à une par le maximum)
accord <- function(a, b) { t <- table(a, b); round(100 * sum(apply(t, 1, max)) / length(a), 1) }
# R2 d'une partition = inertie inter / inertie totale, calculé sur un tableau X
r2_partition <- function(X, cl) {
  X <- as.matrix(X)
  tot <- sum(scale(X, scale = FALSE)^2)
  intra <- sum(sapply(split(as.data.frame(X), cl), function(g) sum(scale(g, scale = FALSE)^2)))
  1 - intra / tot
}
# Étapes du cours sur un tableau X déjà centré-réduit : la CAH donne le nombre de
# classes k, puis on lance les k-means avec ce k (« compromis » du chapitre 6)
classification <- function(X, k, graine = 2026) {
  d <- dist(X, "euclidean")
  h <- hclust(d, "ward.D2")
  cah <- cutree(h, k)
  # Partition retenue : k-means répétés 50 fois au hasard (le résultat dépend de
  # l'initialisation) ; kmeans() garde la meilleure des 50 (plus petite inertie intra)
  set.seed(graine)
  km <- kmeans(X, k, nstart = 50, iter.max = 50)
  # Vérification (TP, question 1.d) : k-means lancés depuis les centres des classes de la CAH
  centres <- as.matrix(aggregate(as.data.frame(X), list(cah), mean)[, -1])
  km_cah <- kmeans(X, centres, iter.max = 50)
  # Numérotation : chaque classe du k-means reçoit le numéro de la classe correspondante
  # du k-means issu de la CAH (les classes suivent ainsi l'ordre de la CAH)
  num <- apply(table(km$cluster, km_cah$cluster), 1, which.max)
  if (anyDuplicated(num)) num <- seq_len(k)
  list(h = h, cah = cah, km = km, km_cah = km_cah, cl = unname(num[km$cluster]))
}
# Courbe du R2 des k-means en fonction de k (critère du cours)
courbe_r2 <- function(X, K = 1:10, graine = 2026) {
  set.seed(graine)
  sapply(K, function(k) if (k == 1) 0 else {
    km <- kmeans(X, k, nstart = 50, iter.max = 50); km$betweenss / km$totss })
}
# Figure : dendrogramme (avec les k classes encadrées) et courbe du R2
fig_choix_k <- function(fichier, h, r2, k, titre) {
  pdf(fichier, width = 7, height = 3.2)
  par(mfrow = c(1, 2), mar = c(2, 4, 2.5, 1), cex = 0.75)
  plot(h, labels = FALSE, hang = -1, main = paste("Dendrogramme :", titre),
       xlab = "", sub = "", ylab = "Hauteur (Ward)")
  rect.hclust(h, k, border = col_accent)
  par(mar = c(4, 4, 2.5, 1))
  plot(seq_along(r2), r2, type = "b", pch = 19, col = col_princ, ylim = c(0, max(r2)),
       xlab = "Nombre de classes k", ylab = "R2 = inertie inter / totale",
       main = "R2 des k-means selon k")
  points(k, r2[k], pch = 19, cex = 1.8, col = col_accent)
  invisible(dev.off())
}

## 5.A ANALYSE GLOBALE : 1450 JOUEURS DE CHAMP ----
X <- as.matrix(Tab[, 1:12])            # 12 variables actives centrées-réduites

# A.1 CAH : hauteurs des dernières fusions (un grand saut = classes bien séparées)
hA <- hclust(dist(X, "euclidean"), "ward.D2")
print(hautA <- round(rev(tail(hA$height, 8)), 1))   # fusion 2->1, 3->2, 4->3, ...
print(-diff(hautA))   # sauts entre fusions successives, calculés sur les hauteurs arrondies
# A.2 Courbe du R2 des k-means
r2A <- courbe_r2(X); print(round(r2A, 3))
print(round(diff(r2A), 3))                      # gain de R2 en passant de k à k+1
# Règle du cours : couper le dendrogramme où la hauteur des branches est élevée, et
# prendre le dernier saut important du R2 avec un minimum de classes. Le premier saut
# (k = 2) est le plus grand mais trop grossier ; le saut net suivant est à k = 4
# (fusion 4 -> 3 à 51,9 contre 36,8 pour 5 -> 4, soit 15,1, contre 7,1 pour k = 3),
# et le R2 gagne encore 0,087 de 3 à 4 classes, puis seulement 0,045.
kA <- 4
resA <- classification(X, kA)
clA <- resA$cl
fig_choix_k("figures/clus_choix_global.pdf", resA$h, r2A, kA, "joueurs de champ")

# A.3 R2 et accord CAH / k-means
print(round(c(R2_CAH = r2_partition(X, resA$cah),
        R2_kmeans = resA$km$betweenss / resA$km$totss), 3))
print(table(CAH = resA$cah, kmeans = clA))
print(round(100 * mean(resA$cah == clA), 1))   # % de joueurs classés pareil
# Vérification : k-means lancés depuis les centres de la CAH -> même partition ?
print(table(kmeans_nstart50 = clA, kmeans_centres_CAH = resA$km_cah$cluster))
print(round(100 * mean(clA == resA$km_cah$cluster), 1))
# Ce qu'on perd avec moins de classes : quelles classes fusionnent à k = 3 et k = 2 ?
print(table(CAH_k3 = cutree(resA$h, 3), classe_k4 = clA))
print(table(CAH_k2 = cutree(resA$h, 2), classe_k4 = clA))

# A.4 Vérification hors rapport : classification sur les 3 premiers axes de l'ACP
# (72,7 % d'inertie). Technique absente du cours : non reprise dans le rapport.
CoordA <- ACP$ind$coord[, 1:3]
resA_acp <- classification(CoordA, kA)
print(table(variables = clA, axes_ACP = resA_acp$cl))
print(accord(clA, resA_acp$cl))

# A.5 Portrait des classes (partition retenue : k-means sur les 12 variables)
print(table(clA))
moyA <- aggregate(Multi[, actives], list(classe = clA), mean)
print(round(moyA, 2))
print(round(aggregate(Tab[, 1:12], list(classe = clA), mean), 2))   # en écarts-types
print(round(sort(sapply(actives, function(v) eta2(Multi[[v]], clA)), decreasing = TRUE), 3))

# Noms donnés aux classes d'après leur portrait (moyennes ci-dessus)
nomsA <- c("Défenseurs de surface", "Constructeurs", "Avant-centres", "Créateurs")

# A.6 Classes x poste : profils et khi-deux
contA <- table(classe = clA, poste = Tab$PosteSimple)
print(addmargins(contA))
print(round(100 * prop.table(contA, 1), 1))   # profils lignes : poste dans chaque classe
print(round(100 * prop.table(contA, 2), 1))   # profils colonnes : classe de chaque poste
print(round(100 * prop.table(table(Tab$PosteSimple)), 1))
chiA <- chisq.test(contA)
print(round(chiA$expected, 1)); print(min(chiA$expected))
print(chiA$statistic); print(chiA$parameter); print(qchisq(0.95, chiA$parameter)); print(chiA$p.value)
# Part des joueurs dont la classe correspond au poste majoritaire de la classe
maj <- apply(contA, 1, function(l) names(which.max(l)))
print(round(100 * mean(Tab$PosteSimple == maj[clA]), 1))
# Projection dans le plan 1-2 de l'ACP
print(round(aggregate(ACP$ind$coord[, 1:3], list(classe = clA), mean), 2))

# Figure lisible : légendes au-dessus des panneaux (hors du nuage), points plus gros,
# noms des classes écrits en entier sous les barres
pdf("figures/clus_global.pdf", width = 7, height = 3.8)
virg <- function(x) sub(".", ",", sprintf("%.1f", x), fixed = TRUE)
layout(matrix(1:2, 1), widths = c(1, 1.05))
par(mar = c(4, 4, 4.8, 0.8), cex = 0.8)
plot(ACP$ind$coord[, 1:2], pch = 19, cex = 0.45, col = col_classe[clA],
     xlab = paste0("Axe 1 (", virg(ACP$eig[1, 2]), " %)"),
     ylab = paste0("Axe 2 (", virg(ACP$eig[2, 2]), " %)"))
abline(h = 0, v = 0, col = "grey60", lty = 3)
title("Classes dans le plan 1-2", line = 3.4)
legend("top", inset = c(0, -0.2), xpd = TRUE, legend = nomsA, col = col_classe[1:kA],
       pch = 19, pt.cex = 1.2, ncol = 2, bty = "n", cex = 0.85, x.intersp = 0.8)
# Barres horizontales : les noms des classes s'écrivent en entier à gauche
par(mar = c(4, 8.2, 4.8, 0.8))
barplot(100 * t(prop.table(contA, 1))[, kA:1], horiz = TRUE, col = col_poste, border = NA,
        names.arg = rev(nomsA), las = 1, cex.names = 0.85, xlim = c(0, 100),
        xlab = "% des joueurs de la classe")
title("Poste dans chaque classe", line = 3.4)
legend("top", inset = c(0, -0.2), xpd = TRUE, legend = lib_poste[colnames(contA)],
       fill = col_poste, border = NA, ncol = 3, bty = "n", cex = 0.85)
invisible(dev.off())

## 5.B ZOOM : LES 490 MILIEUX ----
XM <- as.matrix(TabM[, 1:p_mil])       # 10 variables actives centrées-réduites

# B.1 CAH et courbe du R2
hM <- hclust(dist(XM, "euclidean"), "ward.D2")
print(hautM <- round(rev(tail(hM$height, 8)), 1))
print(-diff(hautM))
r2M <- courbe_r2(XM); print(round(r2M, 3))
print(round(diff(r2M), 3))
# Même règle : après le saut k = 2, le saut net suivant du dendrogramme est à k = 4
# (fusion 4 -> 3 à 26,9 contre 17,4 pour 5 -> 4, soit 9,5, contre 2,8 pour k = 3),
# et le R2 gagne 0,069 de 3 à 4 classes, puis seulement 0,034.
kM <- 4
resM <- classification(XM, kM)
clM <- resM$cl
fig_choix_k("figures/clus_choix_milieux.pdf", resM$h, r2M, kM, "milieux")

# B.2 R2 et accord CAH / k-means
print(round(c(R2_CAH = r2_partition(XM, resM$cah),
        R2_kmeans = resM$km$betweenss / resM$km$totss), 3))
print(table(CAH = resM$cah, kmeans = clM))
print(round(100 * mean(resM$cah == clM), 1))
print(table(kmeans_nstart50 = clM, kmeans_centres_CAH = resM$km_cah$cluster))
print(round(100 * mean(clM == resM$km_cah$cluster), 1))
# Ce qu'on perd avec moins de classes
print(table(CAH_k3 = cutree(resM$h, 3), classe_k4 = clM))
print(table(CAH_k2 = cutree(resM$h, 2), classe_k4 = clM))

# B.3 Vérification hors rapport : classification sur les 3 premiers axes de l'ACP
# des milieux (70,3 % d'inertie). Technique absente du cours : non reprise au rapport.
CoordM <- ACPm$ind$coord[, 1:3]
resM_acp <- classification(CoordM, kM)
print(table(variables = clM, axes_ACP = resM_acp$cl))
print(accord(clM, resM_acp$cl))

# B.4 Portrait des classes de milieux
print(table(clM)); print(round(100 * prop.table(table(clM)), 1))
moyM <- aggregate(Milieux[, act_mil], list(classe = clM), mean)
print(round(moyM, 2))
print(round(colMeans(Milieux[, act_mil]), 2))                          # moyenne de tous les milieux
zM <- aggregate(TabM[, 1:p_mil], list(classe = clM), mean)      # en écarts-types
print(round(zM, 2))
print(round(sort(sapply(act_mil, function(v) eta2(Milieux[[v]], clM)), decreasing = TRUE), 3))
# Variables supplémentaires : âge, minutes, buts et passes décisives réels
print(round(aggregate(Milieux[, c("Age", "Minutes", "ButsHP90", "PD90", "Touches90", "DuelsAer90")],
                list(classe = clM), mean, na.rm = TRUE), 2))
print(round(c(eta2_age = eta2(Milieux$Age, clM), eta2_minutes = eta2(Milieux$Minutes, clM)), 3))

# Noms donnés aux classes de milieux d'après leur portrait
nomsM <- c("Organisateurs", "Milieux offensifs", "Récupérateurs", "Relayeurs")

# B.5 Classes x poste secondaire (MF, MF,DF, MF,FW) : profils et khi-deux
contM <- table(classe = clM, poste = TabM$Poste)
print(addmargins(contM))
print(round(100 * prop.table(contM, 1), 1))
print(round(100 * prop.table(contM, 2), 1))
chiM <- chisq.test(contM)
print(round(chiM$expected, 1)); print(min(chiM$expected))
print(chiM$statistic); print(chiM$parameter); print(qchisq(0.95, chiM$parameter)); print(chiM$p.value)
# Classes x championnat
contC <- table(classe = clM, comp = TabM$Comp)
print(round(100 * prop.table(contC, 2), 1))
chiC <- chisq.test(contC); print(min(chiC$expected))
print(chiC$statistic); print(chiC$parameter); print(qchisq(0.95, chiC$parameter))
# Classes des milieux x classes de l'analyse globale (même joueurs)
print(table(classe_milieu = clM, classe_globale = clA[match(rownames(TabM), rownames(Tab))]))
# Projection dans le plan 1-2 de l'ACP des milieux
print(round(aggregate(ACPm$ind$coord[, 1:3], list(classe = clM), mean), 2))

# Figures du zoom
pdf("figures/clus_milieux_profil.pdf", width = 7, height = 3.9)
par(mar = c(11, 4, 2, 1), cex = 0.75)
z <- t(as.matrix(zM[, -1])); colnames(z) <- paste("Classe", 1:kM)
barplot(t(z), beside = TRUE, col = col_classe[1:kM], border = NA, las = 2,
        names.arg = lib[act_mil], ylab = "Moyenne de la classe (en écarts-types)",
        main = "Profil des quatre classes de milieux", ylim = c(-1.6, 2.4))
abline(h = 0, col = "grey40")
legend("topleft", paste0(1:kM, ". ", nomsM), fill = col_classe[1:kM], bty = "n",
       ncol = 4, cex = 0.85)
invisible(dev.off())
pdf("figures/clus_milieux_plan.pdf", width = 7, height = 3.4)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 1), cex = 0.75)
for (ax in list(c(1, 2), c(1, 3))) {
  plot(ACPm$ind$coord[, ax], pch = 19, cex = 0.45, col = col_classe[clM],
       xlab = sprintf("Axe %d (%.1f %%)", ax[1], ACPm$eig[ax[1], 2]),
       ylab = sprintf("Axe %d (%.1f %%)", ax[2], ACPm$eig[ax[2], 2]),
       main = sprintf("Milieux : plan %d-%d", ax[1], ax[2]))
  abline(h = 0, v = 0, col = "grey60", lty = 3)
}
legend("topright", paste0(1:kM, ". ", nomsM), col = col_classe[1:kM], pch = 19,
       bty = "n", cex = 0.8)
invisible(dev.off())

sink()

# Listes des joueurs par classe (hors rapport)
sink("resultats/05_classes_global.txt")
for (k in 1:kA) { cat("\n--- Classe", k, "---\n"); print(table(Tab$PosteSimple[clA == k]))
  print(sort(rownames(Tab)[clA == k])) }
sink()
sink("resultats/05_classes_milieux.txt")
for (k in 1:kM) { cat("\n--- Classe", k, "---\n"); print(sort(rownames(TabM)[clM == k])) }
sink()


########################################################################
# PARTIE 6 : COMPLÉMENTS ----
# Robustesse (seuil de 1350 minutes), zooms défenseurs et attaquants,
# joueurs hors profil et troncature des postes.
# Sorties : resultats/06_complements.txt, resultats/06_hors_profil.txt, figures/zoom_def_att.pdf
########################################################################

sink("resultats/06_complements.txt", split = TRUE)

## 6.1 ROBUSTESSE : SEUIL DE 1350 MINUTES (15 matchs complets) ----
Multi2 <- subset(Foot, Minutes >= 1350 & PosteSimple != "GK")
print(dim(Multi2))                  # attendu : 1068 65
print(table(droplevels(Multi2$PosteSimple)))
X2 <- scale(Multi2[, actives])
h2 <- hclust(dist(X2, "euclidean"), "ward.D2")
print(haut <- round(rev(tail(h2$height, 6)), 1)); print(-diff(haut))   # hauteurs et sauts
r2_2 <- courbe_r2(X2); print(round(diff(r2_2), 3))
# Même critère qu'au seuil 900 : dernier saut important du R2 -> k = 4
res2 <- classification(X2, 4)
print(round(resA2 <- res2$km$betweenss / res2$km$totss, 3))
cont2 <- table(classe = res2$cl, poste = droplevels(Multi2$PosteSimple))
print(cont2); print(round(100 * prop.table(cont2, 2), 1))
# Concordance avec le seuil 900, sur les 1068 joueurs présents dans les deux analyses
cl900 <- clA[match(rownames(Multi2), rownames(Tab))]
print(table(seuil900 = cl900, seuil1350 = res2$cl))
print(accord(cl900, res2$cl))
# Milieux au seuil 1350
Mil2 <- droplevels(subset(Multi2, PosteSimple == "MF")); print(dim(Mil2))
XM2 <- scale(Mil2[, act_mil])
print(round(diff(courbe_r2(XM2)), 3))
resM2 <- classification(XM2, 4)
print(round(resM2$km$betweenss / resM2$km$totss, 3))
clM900 <- clM[match(rownames(Mil2), rownames(TabM))]
print(table(seuil900 = clM900, seuil1350 = resM2$cl))
print(accord(clM900, resM2$cl))

## 6.2 ZOOM DÉFENSEURS ----
Def <- droplevels(subset(Multi, PosteSimple == "DF"))
print(dim(Def))                     # attendu : 617 65
print(table(Def$Poste))             # DF seul, DF,MF, DF,FW (second poste)
act_def <- c("Tacles90", "Inter90", "Contres90", "Degag90", "DuelsAer90",   # défense
             "PrgP90", "PassesPct",                                         # relance
             "PrgC90", "PrgR90", "Dribbles90", "xAG90")                     # couloir, centres
print(round(max(abs(cor(Def[, act_def])[upper.tri(diag(length(act_def)))])), 3))   # < 0,8
XD <- scale(Def[, act_def])
hD <- hclust(dist(XD, "euclidean"), "ward.D2")
print(haut <- round(rev(tail(hD$height, 6)), 1)); print(-diff(haut))   # hauteurs et sauts
r2D <- courbe_r2(XD); print(round(r2D, 3)); print(round(diff(r2D), 3))
# Même règle que pour l'analyse globale et les milieux : après le saut k = 2, le saut
# net suivant du dendrogramme est à k = 3 (fusion 3 -> 2 à 27,4 contre 21,9 pour
# 4 -> 3, soit 5,5, contre 0,3 pour k = 4) ; le R2 gagne encore 0,068 à k = 3.
kD <- 3
resD <- classification(XD, kD)
clD <- resD$cl
# Ce qu'on perd à k = 2 : quelles classes fusionnent ?
print(table(CAH_k2 = cutree(resD$h, 2), classe_k3 = clD))
print(round(resD$km$betweenss / resD$km$totss, 3))
print(accord(resD$cah, clD))
print(table(clD)); print(round(100 * prop.table(table(clD)), 1))
print(round(aggregate(Def[, act_def], list(classe = clD), mean), 2))
print(round(colMeans(Def[, act_def]), 2))
print(round(sort(sapply(act_def, function(v) eta2(Def[[v]], clD)), decreasing = TRUE), 3))
# Second poste : DF seul / avec un second poste (regroupés : effectifs théoriques >= 5)
Def$Second <- factor(ifelse(Def$Poste == "DF", "DF seul", "DF + second poste"))
contD <- table(classe = clD, second = Def$Second); print(contD)
print(round(100 * prop.table(contD, 1), 1))
chiD <- chisq.test(contD); print(min(chiD$expected)); print(chiD$statistic); print(chiD$parameter)
print(qchisq(0.95, chiD$parameter))
print(table(classe_def = clD, classe_globale = clA[match(rownames(Def), rownames(Tab))]))
# Les 251 défenseurs classés avec les constructeurs (classe globale 2) : quel profil ?
clA_def <- clA[match(rownames(Def), rownames(Tab))]
print(table(clD[clA_def == 2])); print(round(100 * prop.table(table(clD[clA_def == 2])), 1))
# Noms déduits des moyennes (le fichier ne dit pas si un défenseur joue dans l'axe
# ou sur un côté) : 1 = axiaux de surface (dégagements, duels aériens),
# 2 = latéraux (réceptions et conduites progressives, xAG, souvent un second poste),
# 3 = axiaux relanceurs (passes progressives et taux de réussite élevés)
nomsD <- c("Axiaux de surface", "Latéraux", "Axiaux relanceurs")

## 6.3 ZOOM ATTAQUANTS ----
Att <- droplevels(subset(Multi, PosteSimple == "FW"))
print(dim(Att))                     # attendu : 343 65
print(table(Att$Poste))
cand_fw <- c("npxG90", "Tirs90", "SurfAdv90", "xAG90", "PassesCles90", "Dribbles90",
             "PrgC90", "PrgR90", "PrgP90", "DuelsAer90", "Tacles90", "PassesPct")
Cf <- cor(Att[, cand_fw]); Cf[upper.tri(Cf, diag = TRUE)] <- NA
wf <- which(abs(Cf) > 0.8, arr.ind = TRUE)
print(data.frame(v1 = rownames(Cf)[wf[, 1]], v2 = colnames(Cf)[wf[, 2]], r = round(Cf[wf], 3)))
# PassesCles90 ~ xAG90 -> xAG90 (comme dans l'ACP globale) ;
# PrgC90 ~ Dribbles90 -> Dribbles90 (plus typique du style d'un attaquant)
act_att <- setdiff(cand_fw, c("PassesCles90", "PrgC90"))
XF <- scale(Att[, act_att])
hF <- hclust(dist(XF, "euclidean"), "ward.D2")
print(haut <- round(rev(tail(hF$height, 6)), 1)); print(-diff(haut))   # hauteurs et sauts
r2F <- courbe_r2(XF); print(round(r2F, 3)); print(round(diff(r2F), 3))
# Choix k = 4 : saut du dendrogramme après 4 classes (24,1 -> 16,3) et dernier gain
# important du R2 (0,074 de 3 à 4 classes, puis 0,042).
kF <- 4
resF <- classification(XF, kF)
clF <- resF$cl
print(round(resF$km$betweenss / resF$km$totss, 3))
print(accord(resF$cah, clF))
print(table(clF))
print(round(aggregate(Att[, act_att], list(classe = clF), mean), 2))
print(round(colMeans(Att[, act_att]), 2))
print(round(sort(sapply(act_att, function(v) eta2(Att[[v]], clF)), decreasing = TRUE), 3))
print(round(aggregate(Att[, c("ButsHP90", "PD90", "Age")], list(classe = clF), mean, na.rm = TRUE), 2))
contF <- table(classe = clF, poste = Att$Poste); print(contF)
# FW,DF (6 joueurs) regroupé avec FW pour le khi-deux (effectifs théoriques >= 5)
Att$Second <- factor(ifelse(Att$Poste == "FW,MF", "FW,MF", "FW seul ou FW,DF"))
contF2 <- table(classe = clF, second = Att$Second); print(round(100 * prop.table(contF2, 1), 1))
chiF <- chisq.test(contF2); print(min(chiF$expected)); print(chiF$statistic); print(chiF$parameter)
print(qchisq(0.95, chiF$parameter))
# Noms déduits des moyennes : 1 = pivots (duels aériens), 2 = ailiers dribbleurs,
# 3 = attaquants de soutien (proches de la moyenne, souvent FW,MF), 4 = finisseurs
nomsF <- c("Pivots", "Ailiers dribbleurs", "Attaquants de soutien", "Finisseurs")
print(table(classe_att = clF, classe_globale = clA[match(rownames(Att), rownames(Tab))]))

# Figure : profils des classes de défenseurs et d'attaquants (en écarts-types)
profil <- function(X, cl, noms, titre, leg) {
  z <- t(as.matrix(aggregate(as.data.frame(X), list(cl), mean)[, -1]))
  barplot(t(z), beside = TRUE, col = col_classe[seq_along(noms)], border = NA, las = 2,
          names.arg = sub("90$", "", colnames(X)), ylab = "Écarts-types", main = titre,
          ylim = c(-1.6, 2.8), cex.names = 0.9)
  abline(h = 0, col = "grey40")
  legend(leg, paste0(seq_along(noms), ". ", noms), fill = col_classe[seq_along(noms)],
         bty = "n", cex = 0.8, ncol = 2)
}

## 6.4 JOUEURS « HORS PROFIL » ----
# Critère : (a) la classe globale du joueur a un poste majoritaire différent du sien ;
# (b) le joueur est bien représenté dans le plan 1-2 de l'ACP (cos2 > 0,5) ;
# (c) on classe ces joueurs par distance au centre de gravité de leur poste
#     (3 premiers axes de l'ACP) : plus elle est grande, plus le décalage est net.
hors <- as.character(Tab$PosteSimple) != maj[clA]
print(sum(hors)); print(round(100 * mean(hors), 1))
print(table(poste = Tab$PosteSimple[hors], classe = clA[hors]))
print(table(poste = Tab$PosteSimple[hors]))   # hors profil par poste
# Troncature des postes : on n'a gardé que le premier poste cité ("FW,MF" -> FW).
# Part des joueurs à double poste, par poste, puis chez les hors profil
double <- factor(ifelse(grepl(",", Multi$Poste), "double poste", "un seul poste"))
contP <- table(poste = Tab$PosteSimple, double); print(addmargins(contP))
print(round(100 * prop.table(contP, 1), 1))
print(round(100 * mean(double == "double poste"), 1))
# Hors profil x double poste : profils lignes et khi-deux
contH <- table(hors_profil = hors, double); print(addmargins(contH))
print(round(100 * prop.table(contH, 1), 1))
chiH <- chisq.test(contH); print(min(chiH$expected))
print(chiH$statistic); print(chiH$parameter); print(qchisq(0.95, chiH$parameter))
# Même croisement, poste par poste (hors profil : % de double poste)
print(round(100 * sapply(levels(Tab$PosteSimple), function(p) {
  s <- Tab$PosteSimple == p
  c(hors = mean(double[s & hors] == "double poste"),
    dans_profil = mean(double[s & !hors] == "double poste")) }), 1))
print(table(poste = Tab$PosteSimple, hors_profil = hors, double))
cos2_12 <- rowSums(ACP$ind$cos2[, 1:2])
centres_poste <- apply(ACP$ind$coord[, 1:3], 2, function(a) tapply(a, Tab$PosteSimple, mean))
dist_poste <- sqrt(rowSums((ACP$ind$coord[, 1:3] -
                            centres_poste[as.character(Tab$PosteSimple), ])^2))
# Seuil cos2 > 0,5 : choix de notre part (le cours dit seulement « proche de 1 »)
sel <- which(hors & cos2_12 > 0.5)
print(length(sel))
HP <- data.frame(Joueur = rownames(Tab)[sel], Club = Multi$Club[sel],
                 Poste = Multi$Poste[sel], Classe = nomsA[clA[sel]],
                 cos2 = round(cos2_12[sel], 2), dist = round(dist_poste[sel], 2),
                 Multi[sel, c("npxG90", "PrgR90", "PrgC90", "Passes90", "Degag90")])
HP <- HP[order(-HP$dist), ]
# Un seul exemple pour le rapport : le joueur le plus éloigné du centre de son poste
# parmi ceux qui n'ont QU'UN poste dans le fichier (un « MF,FW » classé avec les attaquants
# n'est pas un écart à son poste)
ex <- HP[!grepl(",", HP$Poste), ][1, ]
print(ex, row.names = FALSE)
# Ses réceptions et conduites progressives rapportées à la moyenne de son poste
moy_poste <- aggregate(Multi[, c("npxG90", "PrgR90", "PrgC90", "Passes90", "Degag90")],
                       list(poste = Tab$PosteSimple), mean)
moy_poste[, -1] <- round(moy_poste[, -1], 2); print(moy_poste)
print(round(c(PrgR = ex$PrgR90, PrgC = ex$PrgC90) /
      unlist(moy_poste[as.character(moy_poste$poste) == as.character(ex$Poste), c("PrgR90", "PrgC90")]), 1))

sink()

pdf("figures/zoom_def_att.pdf", width = 7, height = 3.4)
par(mfrow = c(1, 2), mar = c(5, 4, 2, 0.5), cex = 0.7)
profil(XD, clD, nomsD, "Défenseurs : 3 profils", "topleft")
profil(XF, clF, nomsF, "Attaquants : 4 profils", "topleft")
invisible(dev.off())

sink("resultats/06_hors_profil.txt")
cat("Joueurs hors profil (classe != poste majoritaire, cos2 plan 1-2 > 0,5),\n",
    "triés par distance au centre de leur poste\n")
print(HP, row.names = FALSE)
sink()

# Fin du script : toutes les sorties sont dans figures/ et resultats/.
