# Observatoire Énergétique Territorial (2011–2025) — Tableau de bord R Shiny

Application interactive en **R Shiny** permettant d'explorer l'évolution et la répartition des consommations annuelles d'électricité et de gaz en France (2011–2025) selon les territoires, les secteurs d'activité et les filières, à partir des données ouvertes de l'**Agence ORE**.

* **Source des données** : [Consommation annuelle d'électricité et de gaz par département – Agence ORE (data.gouv.fr)](https://www.data.gouv.fr/datasets/consommation-annuelle-delectricite-et-gaz-par-departement)
* **Fichier exploité** : `DEP_conso_2011_ajd.csv`
* **Application en ligne `shinyapps.io`)** : https://touhami.shinyapps.io/dashboard_energie/

---

## 1. Démarche et préparation des données

**Question d'analyse :** *Comment la consommation énergétique varie-t-elle selon les territoires, les secteurs d'activité et les années ?*

### Exploration et nettoyage du jeu de données
Le fichier `DEP_conso_2011_ajd.csv` (2011–2025) a été inspecté avant de concevoir les visualisations :
* **Champs bien renseignés et exploitables** : `annee`, `FILIERE` (`Electricité`, `Gaz`), `CODE GRAND SECTEUR` (`INDUSTRIE`, `RESIDENTIEL`, `TERTIAIRE`, `AGRICULTURE`, `INCONNU`), `Nom Région`, `Code Département` / `Nom Département`, `Conso totale (MWh)`, `Conso moyenne (MWh)`, `Nb sites` et `nombre_de_mailles_secretisees`.
* **Champs partiels** : `CODE SECTEUR NAF2` (renseigné sur environ 80,9 % des lignes) et `Thermosensibilité totale (kWh DJU)` (renseignée sur environ 6,6 % des lignes), filtrés au cas par cas pour éviter de biaiser les moyennes ou totaux.
* **Champs exclus** : les variables liées au logement (superficies, ancienneté des résidences principales, taux de chauffage électrique, etc.) et aux DJU sont renseignées à moins de 1 % des lignes et ont été écartées des visualisations principales.

### Conception orientée utilisateur et interactivité
L'application a été pensée pour rester lisible y compris pour un public peu familier du vocabulaire énergétique :
* **Organisation en 4 onglets thématiques** : *Ce qu'il faut retenir*, *Qui consomme le plus ?*, *Quels territoires ?* et *Météo & données masquées*.
* **Filtres combinables** : curseur d'années (`2011–2025`), sélecteurs multi-sélection pour les énergies, les grands secteurs et les régions, option pour masquer la catégorie `INCONNU` et bouton de réinitialisation.
* **Indicateurs clés (KPI) et commentaires dynamiques** : 4 cartes KPI en tête de page et une phrase d'interprétation générée automatiquement sous chaque graphique en fonction des filtres actifs.

---

## 2. Règles d'intégrité graphique appliquées

Six règles issues des **25 règles d'or de la visualisation de données** ont été appliquées :

1. **Règle 17 — Échelle appropriée** : les axes des graphiques en barres ainsi que l'axe des ordonnées de l'évolution temporelle démarrent à **0** afin de ne pas exagérer visuellement les écarts.
2. **Règle 18 — Type de graphique** : courbes (`geom_line`) pour les séries annuelles, barres horizontales triées (`geom_col`) pour comparer secteurs, branches NAF2 et départements, et nuage de points (`geom_point`) en échelle logarithmique pour croiser nombre de sites et consommation moyenne par site.
3. **Règle 19 — Qualité de la palette continue** : dégradé séquentiel sobre (bleu clair vers bleu foncé) pour la thermosensibilité moyenne, sans palette arc-en-ciel.
4. **Règle 20 — Éviter les doubles axes** : chaque variable conserve sa propre échelle et son propre graphique plutôt que de superposer deux unités différentes sur un double axe.
5. **Règle 22 — Rapport hauteur/largeur cohérent** : hauteurs calibrées (`320px` à `380px`) et mise en page homogène pour préserver la lecture des pentes et des classements.
6. **Règle 24 — Cohérence des couleurs catégorielles** : couleurs fixes attribuées à chaque énergie (`Electricité` et `Gaz`) et à chaque grand secteur d'un onglet à l'autre.

---

## 3. Principaux résultats et interprétation

* **Évolution temporelle (2011–2025)** : la consommation de gaz recule nettement à partir de 2022–2023, tandis que l'électricité montre une trajectoire plus régulière sur la fin de période.
* **Mix énergétique selon les secteurs** : l'**Industrie** et le **Résidentiel** concentrent les volumes les plus importants, mais avec des structures contrastées : l'Industrie s'appuie davantage sur le gaz, alors que le Tertiaire et l'Agriculture présentent une part électrique plus marquée.
* **Profil des sites (volume vs intensité unitaire)** : croiser le nombre de sites et la consommation moyenne par site distingue les usages très diffus (nombreux sites résidentiels à consommation unitaire modérée) des usages concentrés (sites industriels à consommation moyenne élevée).
* **Lecture territoriale et secret statistique** : les classements départementaux mettent en avant de forts écarts entre territoires, tout en rappelant qu'un volume important de mailles est protégé par le secret statistique lorsque le nombre de sites est faible.

---

## 4. Structure du dépôt et instructions d'exécution

```text
.
├── app.R                      # Application R Shiny complète
├── DEP_conso_2011_ajd.csv     # Jeu de données Agence ORE
└── README.md                  # Documentation du projet
