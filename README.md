# Système de recommandation de films (MovieLens 32M)

Projet 15, Data Mining et Machine Learning, Master 2 Ingénierie Statistique et Économie, 2026-2027.

Application en ligne : https://abdoulrasmane.shinyapps.io/reco-movielens/

## Installation et exécution

1. Installer R 4.6 et ouvrir `reco-movielens.Rproj`.
2. Restaurer les packages : `renv::restore()`
3. Tout relancer : `source("run.R")`

`run.R` télécharge MovieLens 32M (239 Mo) s'il est absent, puis exécute les scripts 01 à 14. Le projet a été exécuté sur un ordinateur portable de 4 Go de RAM.

## Structure

| Fichier | Rôle |
|---|---|
| `01_echantillon.R` | Échantillon de 5 000 utilisateurs et date de coupure |
| `02` à `04` | Popularité, films voisins et comparaison |
| `05` à `08` | Factorisation, hybride avec les genres, graphe |
| `09` à `11` | Diversité, analyse des erreurs, démarrage à froid |
| `12_explication.R` | SHAP, importance et dépendances partielles |
| `13_test_final.R` | Évaluation finale sur la période de test |
| `14_preparer_app.R`, `app/` | Application Shiny |
| `journal_*.csv` | Journaux des essais |

## Protocole

Découpage temporel : les 70 % de notes les plus anciennes (dans MovieLens 32M) servent à l'apprentissage, puis les notes restantes de l'échantillon sont partagées en validation et test. Une note d'au moins 4 compte comme un film aimé. Les réglages sont choisis sur la validation ; les modèles réapprennent ensuite sur apprentissage et validation avant le test.

## Résultats sur le test

| Modèle | Recall@10 | NDCG@10 |
|---|---|---|
| Popularité | 0,031 | 0,127 |
| Films voisins | 0,047 | 0,167 |
| Factorisation | 0,052 | 0,186 |
| Hybride | 0,051 | 0,186 |
| Graphe | 0,050 | 0,172 |

La factorisation est meilleure que les films voisins. L'hybride n'apporte pas de gain démontré.

## Données

MovieLens 32M, GroupLens (https://grouplens.org/datasets/movielens/). Les données ne sont pas redistribuées dans ce dépôt ; voir leur licence dans le README de GroupLens. Référence : F. M. Harper et J. A. Konstan (2015), *The MovieLens Datasets: History and Context*, ACM TiiS.

## Usage de l'IA générative

Claude (Anthropic) a aidé à écrire et expliquer le code. La déclaration détaillée figure en annexe du rapport.
