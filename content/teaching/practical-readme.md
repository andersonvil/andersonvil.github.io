+++
title = "Utiliser les supports, les données et les programmes"
path = "teaching/practical-readme"
template = "practical-readme.html"
[extra]
lang = "fr"
+++

Ce dossier accompagne les cours et les TD. Les supports présentent le raisonnement ; les exercices permettent de l'appliquer ; les données, scripts et notebooks permettent de retrouver les calculs et les graphiques. Les simulateurs HTML permettent de faire varier une hypothèse directement dans le navigateur.

## Trouver le bon ensemble

Commencez par la [page Teaching](/teaching/), choisissez le cours puis sa séance ou sa partie. La page [Code & Data](/code-data/) reprend les mêmes fichiers et le même classement. Téléchargez le dossier complet de la séance pour conserver les chemins relatifs ; les liens individuels permettent de ne récupérer qu'un support ou un programme.

| Élément | Rôle et correspondance |
|---|---|
| `support/` | Cours auquel se rapportent les figures et les calculs des programmes. |
| `td/` | Série d'exercices ; les scripts dont le nom commence par `td` correspondent au corrigé et aux applications. |
| `donnees/` | Fichiers Stata utilisés par les exemples ; à conserver ensemble. |
| `code/` | Scripts Python, R, Stata et notebooks du cours et des exercices. Les notebooks se reconnaissent à l'extension `.ipynb`. |
| `simulateur/` ou `simulateurs/` | Applications HTML autonomes, à ouvrir dans un navigateur. |
| `code/tests/` dans les dossiers complets | Contrôles et comptes rendus accompagnant les matériaux fournis. |

Le dossier s'enrichit progressivement : les nouvelles séances reprennent cette organisation, sans changer la correspondance entre support, exercices, données et programmes.

## Parcours conseillé

1. Lire le support et repérer le nom ou l'identifiant du calcul.
2. Essayer l'exercice avant d'ouvrir le script de TD associé.
3. Extraire le dossier complet, puis ouvrir un terminal à sa racine.
4. Installer les dépendances du langage retenu et exécuter les blocs dans leur ordre.
5. Comparer les statistiques, coefficients et graphiques au support. Vérifier l'échantillon et les variables avant de comparer les dernières décimales.

## UCO Niort {#microeconomics}

[Student Access](/teaching/microeconomics-iii-niort/)

## Autres cours

- [Économétrie L3 à Cergy](/teaching/econometrics-l3/) : exercices par chapitre, collection de données avec dictionnaires et formats d'origine, puis anciens CC classés par année. Les documents « Answer key » sont les corrigés fournis ; leurs dates historiques restent celles de l'épreuve.
- [Data Analysis with Python](/teaching/data-analysis-l3/) : ouvrir le dossier du TD concerné, lire l'énoncé, puis exécuter son notebook dans l'ordre. Les imports et cellules d'installation précisent les dépendances et les modalités d'accès aux données propres au TD. Conserver les CSV et dictionnaires à leur place.
- [Homogeneity](/code-data/#homogeneity) : utiliser les [instructions Python/R propres à la note](/code-data/homogeneity-readme/), ainsi que les données de simulation et sorties associées.

## Résoudre les erreurs habituelles

- **Fichier introuvable** : vérifier le dossier courant et l'arborescence extraite.
- **Module absent** : installer le paquet dans le même environnement que celui qui exécute le programme ou le notebook.
- **Notebook R dans un noyau Python** : sélectionner le noyau R enregistré avec `IRkernel`.
- **Graphique non enregistré** : vérifier les droits d'écriture et le chemin de sortie indiqué dans le script.
- **Résultat différent** : vérifier les valeurs manquantes, l'échantillon, les unités, la version de la base et le caractère simulé du calcul.

Les exemples peuvent être adaptés à une autre base en modifiant explicitement les noms de variables, les formules et les chemins. Conservez une copie du programme et des données d'origine avant de modifier un exercice.
