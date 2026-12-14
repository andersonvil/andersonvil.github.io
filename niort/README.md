# UCO Niort · Accès étudiant 2026–2027

**Portail du 14 décembre 2026** — [Student Access](https://avil.eu.pythonanywhere.com/) fonctionne sur PythonAnywhere Europe en HTTPS. Les deux cours renvoient à cette adresse via `extra.niort_url`. Si ce paramètre est vide, leurs pages indiquent que l’accès est fermé. Pour ce déploiement, suivre [la procédure PythonAnywhere](PYTHONANYWHERE.md) et renouveler le site gratuit chaque mois dans **Web**. La première échéance affichée est le 14 janvier 2027.

## 1. Essayer sous Windows

PowerShell, Python 3.13, Node avec npm et Zola 0.19.2. L’environnement isolé et les dépendances sont déjà installés sur ce poste. Les chemins ci-dessous sont ceux utilisés pour les essais.

```powershell
Set-Location C:\dev\andersonvil.github.io
$private = 'C:\dev\andersonvil-academic-os-sources\Niort-private'
$python = "$private\venv\Scripts\python.exe"
# Sur un poste neuf uniquement
python -m venv "$private\venv"
& $python -m pip install -r niort/requirements.txt
npm ci
```

La commande de build remplace son propre répertoire de sortie. Laisser les anciens aperçus et sauvegardes à part.

```powershell
./scripts/build-production.ps1 -OutputDirectory tmp/niort-build
& $python niort/preview.py
```

Ouvrir [Teaching](http://127.0.0.1:8118/teaching/) ou [Student Access](http://localhost:8119/). Si le serveur est déjà actif, ouvrir directement ces liens. Utiliser Chrome sur ce poste. Le portail local utilise le traitement de localhost par Chrome pour son cookie Secure. Le portail de production exige HTTPS. Arrêter une instance en premier plan par Ctrl+C. La prévisualisation écoute uniquement la boucle locale et crée sa propre base temporaire avec deux comptes et des documents de démonstration. Ne jamais exposer ces ports par un tunnel.

| Compte fictif | Droits |
| --- | --- |
| `000001` | Econometrics et Microeconomics III |
| `000002` | Microeconomics III uniquement |

Saisir uniquement les six chiffres du matricule fictif, puis choisir **Access course materials**. Le portail donne directement accès aux cours autorisés. Aucune adresse à saisir et aucun courriel envoyé.

Dans la démo, les liens Teaching pointent vers le service local. Les deux anciennes routes de cours y redirigent. Le build destiné à Pages reste indépendant de cette substitution. Les URL de documents n’acceptent aucun chemin de stockage.

## 2. Vérifier la liste privée et les ressources

Les deux listes doivent rester ensemble hors du dépôt. Le tableau Markdown fait référence. Le classeur de même nom contrôle chaque décision sur ses trois onglets. L’import ignore les noms, exige six chiffres ASCII stockés en texte, refuse les doublons, les colonnes de droits incohérentes et tout autre effectif que 16 en micro, 9 dans les deux et 7 en micro seule. Le contrôle utilise une clé aléatoire et une base temporaire, réalise deux imports puis ferme la base. Il ne montre aucun identifiant.

```powershell
$reference = "$HOME\Downloads\Niort_codes_etudiants.md"
& $python niort/admin.py check $reference
$env:NIORT_TEST_PLAN = "$private\plan.json"
& $python niort/test_portal.py -v
& $python niort/check_site.py "$private\before.csv"
```

Les tests privés utilisent les droits fictifs et une base temporaire. Sans `NIORT_TEST_PLAN`, la CI ignore le test des documents locaux. Les tests Chrome nécessitent le navigateur installé et Playwright dans le répertoire indiqué.

```powershell
$env:CODEX_NODE_MODULES = "$HOME\.cache\codex-runtimes\codex-primary-runtime\dependencies\node\node_modules"
node niort/browser.cjs
node scripts/verify-mock-exams.js http://127.0.0.1:8118
& $python niort/check_interactive.py "$private\plan.json"
```

Le dernier contrôle transmet en mémoire les réponses authentifiées au navigateur avec leurs politiques CSP. Les requêtes externes sont bloquées. Il vérifie les catalogues, le chargement des simulateurs et les deux QCM.

Le manifeste privé `plan.json` et les guides `metrics.txt`, `micro.txt` sont à jour dans le dossier privé. En conserver une sauvegarde séparée. Le script historique `migrate.py` reconstruit uniquement le catalogue initial du commit `c05d5e2`. Il ne remplace pas le manifeste actualisé.

## 3. Accès par matricule seul

**Option 1 retenue par le propriétaire.** Le serveur vérifie les six chiffres qui précèdent @ dans l’adresse universitaire, y compris les zéros initiaux. Un code inconnu ou mal formé produit le même refus générique. Le portail ouvre uniquement les cours de cette inscription. Quiconque connaît ou devine le matricule peut utiliser les mêmes droits. Réserver ce portail aux supports pédagogiques ordinaires et examens blancs destinés aux étudiants. Exclure les notes, données personnelles et examens confidentiels, y compris dans les archives.

**Option de courriel inactive.** La configuration par défaut est `NIORT_MODE=id`. Aucun service de messagerie n’est nécessaire. Le serveur ne prépare aucun code temporaire et n’expose pas la route de vérification. Pour une activation ultérieure sur décision distincte, configurer `NIORT_MODE=email`, `NIORT_MAIL_DOMAIN=etud.uco.fr` et les trois paramètres SMTP. Un changement de mode impose une nouvelle connexion. Révoquer les sessions avant toute bascule.

Le mode facultatif utilise un relais SMTP autorisé en TLS sur le port 465. Il envoie aux inscrits un code à huit chiffres limité à cinq minutes et quatre échecs. Seuls des essais simulés ont été réalisés. Avant toute future activation, tester la réception avec une boîte de recette autorisée et vérifier les règles de conservation des journaux.

Le serveur vérifie les droits à chaque liste, page, ouverture et téléchargement, y compris HEAD et Range. Les sessions aléatoires sont conservées sous empreinte serveur, avec un cookie `__Host-` Secure, HttpOnly et SameSite=Lax. Expiration après 30 minutes sans requête ou huit heures au total, avec fermeture de l’année au 1er septembre 2027 à 00 h UTC, date retenue à confirmer. Les requêtes POST exigent l’origine exacte. Les pages et fichiers portent `private, no-store`. Les HTML pédagogiques utilisent un bac à sable CSP sans accès à l’origine du portail. Les fichiers téléchargés restent copiables.

Le mode matricule autorise cinq échecs par adresse IP sur une minute. Les connexions réussies libèrent leur place dans ce quota pour les autres étudiants du même réseau. Les plafonds globaux incluent toutes les tentatives, avec 60 soumissions sur dix minutes et 360 sur 24 heures. En mode courriel, chaque soumission compte également dans la limite par IP. Les empreintes HMAC des sources sont purgées à la tentative suivante après 24 h. Une attaque peut épuiser le quota.

## 4. Préparer l’hébergement et la base privée

**Choix retenu pour Niort** — suivre le [guide PythonAnywhere Europe](PYTHONANYWHERE.md) pour le service WSGI à un seul processus. Le portail doit fonctionner avant le changement des liens publics. Les instructions ci-dessous concernent uniquement l’autre configuration possible, sur serveur dédié avec Caddy.

### Hébergement sur serveur dédié

Le site Zola conserve GitHub Pages. Le service Python Flask et Waitress fonctionne sur un hôte distinct, avec un [reverse proxy Caddy](https://caddyserver.com/docs/caddyfile/directives/reverse_proxy) et un volume SQLite persistant privé. Les fichiers, leur manifeste actif, les droits et les sessions sont stockés sur cette unique machine. Aucun bucket ni partage de fichiers public. Modèle adapté à la taille actuelle des cours, sans réplication ni haute disponibilité. Le service lit un document entier en mémoire avant de servir une plage.

Un hôte institutionnel existant peut suffire. Sinon, prévoir éventuellement des frais de serveur, de domaine ou de sauvegarde. Demander un devis et un accord avant tout achat. GitHub Pages reste réservé au site public.

1. Après accord, réserver un nom DNS dédié. Installer Python et les dépendances sous un compte de service. Limiter les ACL du volume local et des sauvegardes au compte de service et à l’administrateur. Activer le chiffrement du volume et des sauvegardes. SQLite seul ne chiffre pas le fichier.
2. Préparer le code `niort/` sur le serveur avec son dossier `templates`. Placer la base, les listes, les sources et le manifeste dans une arborescence privée **hors de l’arborescence de code**. Il est également possible de préparer la base localement, serveur arrêté, puis de transférer uniquement cette base par un canal administratif chiffré. Ne jamais placer la base, la clé ou le plan dans Git, une Action, un document partagé ou le dossier publié.
3. Utiliser les noms de variables de [l’exemple](.env.example). L’application lit l’environnement du processus. Le fichier exemple reste vide. Générer une clé aléatoire une seule fois, la conserver séparément dans un gestionnaire de secrets puis réinjecter cette même valeur dans l’administration et le service. Ne jamais transmettre la clé sur la ligne de commande. Pour une initialisation locale dans une session PowerShell privée, utiliser les commandes suivantes.

```powershell
$env:NIORT_DB = "$private\portal.sqlite3"
$env:NIORT_KEY = & $python -c "import secrets; print(secrets.token_hex(32))"
& $python niort/admin.py import $reference
& $python niort/admin.py sync "$private\plan.json"
```

4. Avant la synchronisation, contrôler les 104 entrées et les membres d’archives dans le plan. L’import des droits et la synchronisation sont transactionnels. Ne démarrer le service qu’après les deux confirmations. Un import remplace l’ensemble des droits à partir de la référence et révoque immédiatement les comptes modifiés ou retirés. Réimporter la même liste conserve les sessions inchangées.
5. Configurer `NIORT_ORIGIN` avec l’origine HTTPS exacte **sans** barre finale. Fixer `NIORT_MODE=id` et laisser les paramètres SMTP vides. Démarrer `& $python niort/server.py` comme service supervisé. Il écoute sur 127.0.0.1:8120. Ne permettre aucun accès direct à ce port.
6. Installer Caddy sur la même machine et adapter [le modèle](Caddyfile.example). Le proxy reçoit directement le trafic Internet, remplace l’en-tête IP du client et relaie toutes les routes vers Waitress. Aucun serveur de fichiers, CDN ou cache devant le portail. Exposer uniquement 80 et 443 pour le Web. Configurer DNS et pare-feu, vérifier le certificat, les en-têtes et l’absence de journaux de requêtes, de cookies, de corps ou de données personnelles, y compris dans les outils de supervision. Une autre topologie réseau nécessite de revoir la source IP de confiance.

## 5. Mettre à jour sans publier

Les commandes suivantes demandent le matricule en saisie masquée, sauf la révocation globale. Réutiliser la configuration de la base active et sa clé. Ne pas saisir de code dans une commande.

```powershell
& $python niort/admin.py grant-micro
& $python niort/admin.py grant-both
& $python niort/admin.py revoke
& $python niort/admin.py remove
& $python niort/admin.py revoke-all
```

Chaque ligne est une opération indépendante. `revoke` ferme les sessions et codes en attente sans retirer l’inscription. `remove` retire aussi l’accès. Reporter les changements dans les deux références privées avant le prochain import intégral. Si l’effectif officiel change, revoir explicitement les invariants et les tests avant cet import.

Pour une nouvelle ressource, la placer sous le cours correspondant dans `Niort/2026-27` ou `Niort/Mock-Exams`. Contrôler son contenu, les métadonnées et les sorties des notebooks. Ajouter au bon rang du plan une entrée sur le modèle de la même catégorie. Renseigner `course`, `part`, `category`, `label`, `name`, `classification` égale à `course-material`, `source` et `sha256`. Obtenir l’empreinte avec `(Get-FileHash -Algorithm SHA256 -LiteralPath $fichier).Hash.ToLowerInvariant()`. Pour un ZIP, énumérer ses `members` avec nom interne, source et empreinte. Actualiser aussi les membres lors d’un remplacement. Tout fichier nouveau reste absent tant qu’il n’est pas approuvé. Retirer une entrée et ses éventuelles copies ZIP pour la supprimer du portail.

Relancer `& $python niort/admin.py sync "$private\plan.json"` sur la base de destination. La commande ne fait aucun envoi réseau. Une empreinte incohérente, un fichier du mauvais cours ou un chemin interdit annule la mise à jour. Pour une maintenance distante, transférer les seules sources approuvées et le plan par canal privé ou faire une bascule contrôlée sur une nouvelle base avec révocation des sessions. Conserver la structure relative des dossiers.

Pour renouveler la clé, arrêter le service, révoquer toutes les sessions, sauvegarder la base hors ligne, changer la clé et réimporter la référence avant redémarrage. Pour la rentrée, créer une nouvelle base vide et une nouvelle clé, adapter l’année, la date de clôture, les effectifs, les chemins autorisés et les tests. Ne jamais réutiliser les droits de l’année passée.

## 6. Bascule après validation expresse et retour arrière

- Vérifier sur le portail HTTPS l’accès direct après saisie du matricule, les deux niveaux de droits, une session expirée et les téléchargements directs. Retirer les comptes fictifs avant ouverture. Obtenir l’autorisation de publier.
- Dans `config.toml`, renseigner `extra.niort_url` avec la même origine HTTPS **avec** barre finale. Refaire le build, le contrôle des liens et la vérification des deux boutons. Le workflow de publication ne s’exécute que sur main. Ne jamais lancer un ancien workflow sur une révision historique.
- Après validation du portail, intégrer la branche propre à main et vérifier le déploiement gh-pages. Les contrôles de la CI précèdent la publication. Le dossier statique, les archives, les scripts et les fichiers générés sont inspectés. Les empreintes de `legacy.sha256` servent à détecter les anciens documents et les ressources privées renommées. Elles ne concernent aucun matricule. Revoir tout ajout au dépôt avant envoi.
- Refaire l’inventaire après mise à jour des références Git. Donner un nouveau nom CSV à chaque passage. Le contrôle doit retrouver au moins les 135 URL et uniquement des statuts 404 ou 410. Vérifier aussi les pages Teaching, Code & Data, le guide, les liens Git bruts et les caches. Les anciennes URLs Git avec SHA, tags ou branches peuvent toujours fonctionner.

```powershell
git fetch origin --tags
& $python niort/inventory.py "$private\after.csv" --live --expect-removed
```

**Retour arrière sûr.** Si le service échoue, fermer son accès, remettre `niort_url` à vide et garder les exclusions et contrôles du nouveau site. Redéployer uniquement cette version fermée après autorisation. Restaurer hors ligne une base privée vérifiée, réappliquer les droits à jour et révoquer toutes les sessions avant réouverture. Ne pas rétablir les anciennes branches, les tags de rollback, les sorties locales historiques ou le répertoire pré-migration dans Pages.

Voir [le bilan des essais et des copies](CHECKS.md). Les documents déjà diffusés peuvent subsister dans l’historique, les clones, les caches, les forks ou les téléchargements. Un éventuel nettoyage des références et de l’historique requiert une décision séparée et une coordination avec GitHub et les détenteurs des copies. Voir [les limites du nettoyage GitHub](https://docs.github.com/en/authentication/keeping-your-account-and-data-secure/removing-sensitive-data-from-a-repository).
