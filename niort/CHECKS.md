# Bilan Niort du 14 décembre 2026

**Contrôles préalables à la publication GitHub Pages.** Les statuts des anciens liens et des références Git ci-dessous ont été relevés avant migration. Le contrôle de retrait est à consigner séparément après la publication.

Sur PythonAnywhere Europe, le contrôle du paquet signé a validé 16 inscriptions et 104 ressources. Sur le même domaine HTTPS, une base indépendante contenant uniquement des données fictives a permis de vérifier les deux profils, le refus des accès croisés et la déconnexion. Après activation de la base signée, les matricules fictifs ont été refusés. Les demandes anonymes d’ouverture et de téléchargement ont reçu une réponse 401 pour un document de chaque cours. Les chemins de la clé, du paquet et de la base ont répondu 404. Le build avec le lien définitif a passé les contrôles sur 55 pages HTML, 1 758 liens et 52 entrées de sitemap.

## Recette locale

| Vérification | Résultat observé |
| --- | --- |
| Liste privée | Concordance intégrale du Markdown et des trois feuilles Excel. Deux imports temporaires identiques. 16 en micro, 9 dans les deux cours, 7 en micro seule. Aucun identifiant réel dans les tests. |
| Serveur | 16 tests réussis, contrôle privé compris. Format, doublons, divergence entre références, expiration, retrait, révocation, déconnexion, droits croisés, CSRF, quotas par source et globaux. |
| PythonAnywhere Europe | Chargement local du service WSGI, contrôle de la signature et refus d’une mauvaise clé. Refus du HTTP et des téléchargements inter-cours. Les 104 ressources ont été vérifiées avec les deux profils fictifs. L’instance distante reste à configurer. |
| Matricule seul | Accès direct avec les six chiffres, aucun service SMTP initialisé, aucun code temporaire créé et route de vérification absente. Les 16 comptes fictifs ont pu se connecter depuis la même adresse IP avec leurs droits respectifs. Le mode courriel facultatif reste testé par simulation. |
| Ressources | Deux synchronisations locales, 34 entrées Microeconomics III et 70 Econometrics. GET, HEAD et Range, contenu binaire comparé, contrôle des ZIP. Rejet d’un manifeste à classification interdite. |
| Types servis | 37 PDF, 16 DTA, 10 HTML, 10 Python, 8 notebooks, 12 ZIP, 5 R, 4 Stata DO et 2 guides texte. Les exécutables et notebooks restent des téléchargements. Aucun programme pédagogique n’est exécuté sur le serveur. |
| Chrome | 390 et 1 440 px, authentification au clavier, droits, liens directs, affichage et téléchargement de démonstration, sortie, retour à Teaching. Tests locaux des deux catalogues réels et des 10 HTML en mémoire, 120 questions parcourues par largeur, aucun débordement horizontal ou erreur de script. |
| Zola | 55 pages HTML, 1 762 liens internes et 52 entrées de sitemap. Aucun ancien chemin de document. Les deux pages publiques de cours ne livrent plus les fichiers. |
| Autres cours | Cinq pages identiques après normalisation des espaces de mise en page. 136 fichiers pédagogiques publics identiques aux originaux du site. Contrôle Chrome de six routes et onze téléchargements d’examens blancs publics. |
| Anciennes URL | 135 réponses HTTP 200 en ligne par HEAD. Les mêmes 135 chemins en local répondent 404 en GET, HEAD et GET avec Range. |
| Publications accidentelles | Échec attendu du contrôle sur un PDF renommé, une liste fictive imbriquée dans un ZIP, un export, une source map, une base SQLite et un ancien lien dans du JS. Aucune correspondance de matricule réel parmi les suites isolées de six chiffres dans les textes du build examiné. |
| Données de session | Contrôle du cookie HttpOnly, SameSite et Secure et de la réponse private/no-store. Aucun stockage Web dans le portail. Les scripts du serveur ne consignent pas les formulaires. Le proxy et les journaux d’hébergement restent à vérifier en situation réelle. |

Les 19 PDF ajoutés couvrent 436 pages. Les pages ont été rendues localement et les titres contrôlés. Les cinq nouvelles archives reprennent les supports, séries et corrigés de la partie IV et des séances 6 à 9. Les tests d’ouverture vérifient le transport et la disposition HTTP des documents. Ils ne valident pas le rendu dans chaque logiciel spécialisé. L’hébergement HTTPS et une recette avec le réseau de l’établissement restent à valider.

## Inventaire de migration

Le CSV privé `Niort-private/before.csv` contient les 135 chemins, les URL absolues, les statuts et la présence par référence. Il couvre le répertoire `files/teaching/niort/`, les fichiers hors catalogue et les archives. Les 104 entrées privées comprennent les deux guides. Les membres auxiliaires admis restent dans les archives. Les anciennes copies de travail, doublons et fichiers non explicitement inscrits au plan n’ont aucune route de diffusion.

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
