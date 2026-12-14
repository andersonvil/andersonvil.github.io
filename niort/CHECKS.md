# Bilan Niort du 14 décembre 2026

**Situation publique inchangée.** L’origine GitHub Pages et les branches distantes n’ont reçu aucune modification. Le contrôle des anciens liens a été effectué avant toute migration. La preuve de retrait devra être obtenue après autorisation et déploiement.

## Recette locale

| Vérification | Résultat observé |
| --- | --- |
| Liste privée | Concordance intégrale du Markdown et des trois feuilles Excel. Deux imports temporaires identiques. 16 en micro, 9 dans les deux cours, 7 en micro seule. Aucun identifiant réel dans les tests. |
| Serveur | 13 tests réussis, contrôle privé compris. Format, doublons, divergence entre références, expiration, retrait, révocation, déconnexion, droits croisés, CSRF, quotas par source et globaux. |
| Courriel obligatoire | Relais SMTP simulé, adresse universitaire reconstruite, aucun envoi pour un matricule inconnu, refus sans configuration, liaison au navigateur, révocation, expiration, limite de quatre échecs et non-réutilisation. |
| Ressources | Deux synchronisations locales, 26 entrées Microeconomics III et 54 Econometrics. GET, HEAD et Range, contenu binaire comparé, contrôle des ZIP. Rejet d’un manifeste à classification interdite. |
| Types servis | 18 PDF, 16 DTA, 10 HTML, 10 Python, 8 notebooks, 7 ZIP, 5 R, 4 Stata DO et 2 guides texte. Les exécutables et notebooks restent des téléchargements. Aucun programme pédagogique n’est exécuté sur le serveur. |
| Chrome | 390 et 1 440 px, authentification au clavier, droits, liens directs, affichage et téléchargement de démonstration, sortie, retour à Teaching. Tests locaux des deux catalogues réels et des 10 HTML en mémoire, 120 questions parcourues par largeur, aucun débordement horizontal ou erreur de script. |
| Zola | 55 pages HTML, 1 762 liens internes et 52 entrées de sitemap. Aucun ancien chemin de document. Les deux pages publiques de cours ne livrent plus les fichiers. |
| Autres cours | Cinq pages identiques après normalisation des espaces de mise en page. 136 fichiers pédagogiques publics identiques aux originaux du site. Contrôle Chrome de six routes et onze téléchargements d’examens blancs publics. |
| Anciennes URL | 135 réponses HTTP 200 en ligne par HEAD. Les mêmes 135 chemins en local répondent 404 en GET, HEAD et GET avec Range. |
| Publications accidentelles | Échec attendu du contrôle sur un PDF renommé, une liste fictive imbriquée dans un ZIP, un export, une source map, une base SQLite et un ancien lien dans du JS. Aucune correspondance de matricule réel parmi les suites isolées de six chiffres dans les textes du build examiné. |
| Données de session | Contrôle du cookie HttpOnly, SameSite et Secure et de la réponse private/no-store. Aucun stockage Web dans le portail. Les scripts du serveur ne consignent pas les formulaires. Le proxy et les journaux d’hébergement restent à vérifier en situation réelle. |

Les tests d’ouverture vérifient le transport et la disposition HTTP des documents. Ils ne valident pas le rendu dans chaque logiciel spécialisé. La vérification visuelle et interactive porte sur le navigateur. Les tests de courriel emploient un destinataire simulé. Le certificat, Caddy, l’hébergement, la délivrabilité et une recette avec le réseau de l’établissement restent à valider.

## Inventaire de migration

Le CSV privé `Niort-private/before.csv` contient les 135 chemins, les URL absolues, les statuts et la présence par référence. Il couvre le répertoire `files/teaching/niort/`, les fichiers hors catalogue et les archives. Les 80 entrées affichées couvrent les documents destinés aux étudiants et incluent les deux guides. Les membres auxiliaires admis restent dans les archives. Les anciennes copies de travail, doublons et fichiers non explicitement inscrits au plan n’ont aucune route de diffusion.

| Référence distante observée | Fichiers actuels concernés |
| --- | --- |
| main, c05d5e2 | 135 sous static, 10 commits modifiant le répertoire |
| gh-pages, f63dd9b | 135 publiés, 7 commits modifiant le répertoire |
| archive/main-before-publication-20261016 | 0 fichier identique détecté |
| archive/public-site-before-20261016 | 0 fichier identique détecté |
| rollback/public-before-microeconomics-qcm-20261020 | 124 |
| rollback/public-before-teaching-update-20261018 | 124 |
| rollback/source-before-teaching-update-20261018 | 124 |

L’API GitHub a renvoyé quatre branches, trois tags, zéro release, zéro artefact Actions et zéro fork visible. Aucune autre copie strictement identique sous un autre chemin n’a été trouvée dans les arbres distants examinés. Les anciennes captures de catalogue dans docs et les comptes rendus historiques ne font pas partie du build. Les pages à recontrôler sont Teaching, les deux routes Niort, Code & Data et le guide pratique. Le moteur de recherche Zola est désactivé. Le sitemap conserve les pages publiques de présentation. Les index externes et caches tiers ne peuvent pas être recensés intégralement.

Sept anciens dossiers locaux contiennent des copies identiques. Ils ont été conservés à l’écart du nouveau build. Ne pas les mettre en ligne.

- `public-production`, `public-preview-final`, `public-preview`
- `tmp/niort-econometrics-public`
- `output/microeconomics-20261020-final`, `output/microeconomics-20261020`, `output/publish-approved-20261018`

La copie de précaution `Niort-private/pre-migration` est extérieure au dépôt. Le dossier source Niort et les sauvegardes existantes ont été préservés. Demander une décision séparée sur le traitement des tags, des anciens commits, des caches et des sauvegardes. Une fermeture des URL courantes n’efface aucune copie déjà obtenue.
