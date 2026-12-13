# Profils de joueurs de football et poste officiel

**Regroupés d'après leurs seules statistiques de jeu, 71 % des joueurs de champ se retrouvent avec ceux de leur poste officiel. Les 29 % restants sont surtout des latéraux et des milieux.**

*R · FactoMineR · ACP · CAH et k-means · régression · test du χ² · LaTeX*

**Question.** À partir des statistiques par 90 minutes des 1 450 joueurs de champ ayant joué au moins 900 minutes dans les cinq grands championnats européens en 2024-2025, peut-on identifier des profils de jeu, et dans quelle mesure recoupent-ils le poste officiel (défenseur, milieu, attaquant) ?

Projet du module Data Exploration (ING1 Génie Mathématique, CY Tech), mené à quatre en suivant la démarche du cours : analyse univariée, analyses bivariées, ACP, puis classification non supervisée. Le rapport complet, [rapport/rapport.pdf](rapport/rapport.pdf), fait 18 pages, annexe de code comprise.

## Résultats

1. **Quatre profils de jeu recoupent en partie le poste.** Défenseurs de surface, constructeurs, avant-centres et créateurs : 71,0 % des joueurs sont dans la classe dominée par leur poste, contre 42,6 % si l'on rangeait tout le monde dans le poste le plus fréquent. Classes et postes sont nettement liés (distance du χ² de 1 295 pour un seuil de 12,6).
2. **Les écarts viennent surtout des latéraux.** 251 défenseurs sont classés avec les milieux, dans la classe des constructeurs. Une classification refaite sur les seuls défenseurs montre que 78,5 % d'entre eux sont des latéraux, qui reçoivent et portent le ballon bien plus que le défenseur moyen.
3. **Un même poste de milieu cache quatre styles.** Sur les 490 milieux, la classification sépare des récupérateurs (40,6 %), des relayeurs (23,1 %), des organisateurs (18,8 %) et des milieux offensifs (17,6 %). Le second poste indiqué dans le fichier ne suffit pas à les retrouver.
4. **Le poste reste une information forte.** Il explique plus de la moitié de la variance du premier axe de l'ACP (η² = 0,572), qui oppose le jeu offensif au jeu défensif, mais presque rien du troisième, l'intensité au tacle (η² = 0,012).

![Les quatre classes dans le premier plan de l'ACP et la répartition des postes dans chaque classe](figures/clus_global.png)

*À gauche, les 1 450 joueurs dans le plan 1-2 de l'ACP, colorés selon leur classe. À droite, la part de chaque poste dans chaque classe. Les constructeurs mêlent défenseurs et milieux, les créateurs milieux et attaquants.*

## Méthode

- Préparation : le fichier compte 2 854 lignes, une par passage d'un joueur dans un club (un joueur transféré en cours de saison apparaît deux fois). Les statistiques de comptage sont ramenées à 90 minutes. Le seuil de 900 minutes, soit 10 matchs complets, écarte les taux absurdes des joueurs qui ont très peu joué. Les 120 gardiens sont exclus. Il reste 617 défenseurs, 490 milieux et 343 attaquants.
- Univariée et bivariée : boîtes de Tukey et valeurs atypiques, régression des buts sur les buts attendus (xG), rapport de corrélation η² entre statistiques et poste, test du χ² entre variables qualitatives.
- ACP sur 12 variables actives centrées-réduites, équilibrées entre attaque, création et défense. Dans chaque paire de variables corrélées à plus de 0,8, une seule est gardée. Trois axes retiennent 72,7 % de l'inertie.
- Classification : la CAH (critère de Ward) et la courbe du R² fixent le nombre de classes, jamais le nombre de postes. Viennent ensuite des k-means avec 50 initialisations. Les classes sont décrites par leurs moyennes et croisées avec le poste. La même démarche est refaite sur les milieux et les défenseurs.
- Robustesse : avec un seuil relevé à 1 350 minutes, 99,1 % des joueurs présents dans les deux analyses gardent leur classe.

## Données

Les données proviennent d'un jeu de données publié sur Kaggle : les statistiques individuelles des joueurs des cinq grands championnats (Premier League, Liga, Serie A, Bundesliga, Ligue 1) pour la saison 2024-2025. Nous ne savons pas si leurs conditions de réutilisation permettent de les redistribuer, et le fichier **n'est donc pas inclus dans ce dépôt**. Pour relancer l'analyse, téléchargez `players_data_light-2024_2025.csv` depuis Kaggle et placez-le dans `donnees/` (voir [donnees/LISEZMOI.md](donnees/LISEZMOI.md)).

Sans ce fichier, tout reste lisible : les sorties chiffrées sont dans `resultats/`, les graphiques dans `figures/` et le rapport dans `rapport/`.

## Reproduire les résultats

1. Installer **R** (testé avec R 4.6.1) et **FactoMineR** (version 2.18) : `install.packages("FactoMineR")`.
2. Placer le fichier de données dans `donnees/`.
3. Depuis la racine du dépôt : `Rscript scripts/projet_foot.R`, ou `source("scripts/projet_foot.R")` dans R. Il faut environ 15 secondes.

Le script unique `scripts/projet_foot.R` enchaîne les six parties de l'analyse. Il n'utilise que R de base et FactoMineR, et fixe une graine aléatoire avant chaque k-means. Il écrit ses chiffres dans 10 fichiers texte de `resultats/` et ses 23 graphiques en PDF dans `figures/`. Le rapport ne cite aucun chiffre qui n'en vienne. Pour recompiler le rapport, lancer `pdflatex rapport.tex` deux fois dans `rapport/`.

## Organisation du dépôt

```
├── README.md, LICENSE
├── scripts/       projet_foot.R (script unique, de la préparation au clustering)
├── donnees/       LISEZMOI.md (le fichier CSV est à télécharger)
├── resultats/     sorties texte de chaque partie
├── figures/       graphiques (PDF), figure du README (PNG)
├── rapport/       rapport.tex et rapport.pdf
└── soutenance/    soutenance.pdf (diaporama de la présentation orale)
```

## Limites

- **Les profils se recouvrent.** Le R² de la classification globale vaut 0,499 : la moitié de la dispersion reste à l'intérieur des classes, et un joueur proche d'une frontière pourrait changer de classe.
- **Les statistiques ne voient ni le placement ni le système de jeu.** Le fichier ne dit pas qui joue sur un côté ; les latéraux sont reconnus à leurs statistiques. Une autre sélection de variables actives donnerait d'autres profils.
- **Le seuil de 900 minutes écarte 45 % des individus**, dont les remplaçants et les jeunes joueurs. Les joueurs peu titularisés sont surtout des milieux et des attaquants. Leurs profils échappent à l'analyse.
- **Le poste est tronqué.** Pour un joueur à double poste (« FW,MF »), seul le premier est retenu. Cela explique une partie des joueurs classés hors de leur poste.
- **Une question reste ouverte.** Les relayeurs forment 36,5 % des milieux de Serie A, contre 8,0 % de ceux de Ligue 1. Cette classe décrit peut-être le jeu des équipes autant que celui des joueurs ; nos données ne permettent pas de le tester.

## Auteurs et outils

Semy El Karra, Yani Ouazza, Mathieu Pigeon et Rayane Djouadi, ING1 Génie Mathématique, CY Tech, module Data Exploration (décembre 2026).

**Outils** : R (FactoMineR), LaTeX, Git, Claude Code.

Code sous licence MIT (voir [LICENSE](LICENSE)). Les données ne sont pas redistribuées.

---

## Summary (English)

**Question.** Using per-90-minute statistics for the 1,450 outfield players who played at least 900 minutes in Europe's top five leagues in 2024-2025, can we identify playing profiles, and how closely do they match the official position (defender, midfielder, forward)?

**Data and method.** The source is a Kaggle dataset of player statistics (2,854 player-club rows), which is not redistributed here. We ran a PCA on 12 standardised variables covering attacking, chance creation and defending, then hierarchical clustering (Ward) followed by k-means. The number of clusters came from the dendrogram and the R² curve, never from the number of positions. The whole analysis uses base R and FactoMineR and follows the methods of our Data Exploration course.

**Findings.**
- Four profiles emerge: box defenders, builders, centre-forwards and creators. 71.0% of players fall in the cluster dominated by their own position, against 42.6% if everyone were put in the most common position.
- Most of the mismatches are full-backs: 251 defenders are grouped with midfielders, and 78.5% of them turn out to be full-backs when defenders are clustered on their own.
- The 490 midfielders split into four styles (ball-winners, connectors, playmakers, attacking midfielders) that the official label does not show.
- The clusters overlap (R² of 0.499), but they barely move when the minutes threshold is raised to 1,350: 99.1% of players keep their cluster.

The full report (in French, 18 pages) is in [rapport/rapport.pdf](rapport/rapport.pdf).
