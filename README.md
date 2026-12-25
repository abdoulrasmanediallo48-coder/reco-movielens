# Projet Data Mining – Système de recommandation MovieLens

## Objectif
Construire et évaluer un système de recommandation de films à partir du jeu de données MovieLens 32M.

## Données et échantillonnage
- Échantillon reproductible (set.seed(2026)) de 5 000 utilisateurs actifs.
- Critères : au moins 20 notes avant la coupure et activité dans l'année précédant la coupure.
- Taille finale : 1 515 658 notes (data/echantillon.csv).
- Coupure temporelle au quantile 70 % (data/coupure.rds) séparant passé (entraînement/validation) et futur (test) pour éviter toute fuite de données.

## Organisation des scripts
- 01_echantillon.R : préparation et échantillonnage.
- 02_popularite.R : modèle de référence (baseline popularité) + bootstrap.
- 03_voisins.R : filtrage collaboratif item-based (films voisins, k = 20, 50, 100).
- 04_comparaison.R : comparaison des modèles.
- 05_factorisation.R et 06_comparaison_factorisation.R : modèles de factorisation matricielle et comparaison.

## Résultats principaux (Recall@10 / NDCG@10)
| Modèle | Recall@10 | NDCG@10 |
|---|---:|---:|
| Baseline popularité | 0,0352 | 0,1023 |
| Films voisins (k = 20) | 0,0519 | 0,1404 |
| Films voisins (k = 50) | 0,0486 | 0,1382 |
| Films voisins (k = 100) | 0,0490 | 0,1398 |

Le modèle des films voisins avec k = 20 améliore le Recall@10 de +47 % et le NDCG@10 de +37 % par rapport à la popularité.

## Références
- Harper, F. M., & Konstan, J. A. (2015). The MovieLens Datasets: History and Context. ACM TiiS.
- Meng, Z. et al. (2020). Exploring Data Splitting Strategies for the Evaluation of Recommendation Models. RecSys.
- Herlocker, J. L. et al. (2004). Evaluating Collaborative Filtering Recommender Systems. ACM TOIS.
- Sarwar, B. et al. (2001). Item-based Collaborative Filtering Recommendation Algorithms. WWW.
- Koren, Y., Bell, R., & Volinsky, C. (2009). Matrix Factorization Techniques for Recommender Systems. Computer.
