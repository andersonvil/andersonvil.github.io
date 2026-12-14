# Portail privé sur PythonAnywhere Europe

**Portail actif** — [Accès étudiant](https://avil.eu.pythonanywhere.com/). L’application utilise Python 3.13 et un environnement virtuel nommé `niort`. Pour maintenir l’offre gratuite, utiliser **Run until 1 month from today** dans [Web](https://eu.pythonanywhere.com/user/avil/webapps/) avant la date limite affichée. Aucune ressource Niort, clé ou base privée ne doit être envoyée à GitHub.

## Paquet préparé sur Windows

Le dossier local `C:\dev\andersonvil-academic-os-sources\Niort-private\release-20261214` contient deux fichiers confidentiels. Le ZIP contient le code serveur, les documents et les droits sous forme d’empreintes HMAC. La clé binaire séparée `niort.key` correspond à cette version. Ne jamais l’afficher, la coller dans le navigateur, l’ajouter au ZIP ou la communiquer dans la conversation. La base ne contient ni le fichier administratif, ni les noms, ni les adresses. L’archive elle-même n’est pas chiffrée. Conserver les deux fichiers sur un disque privé.

Pour créer une version ultérieure après mise à jour et contrôle du plan, choisir un nouveau dossier à accès restreint. Le script refuse tout écrasement.

```powershell
Set-Location C:\dev\andersonvil.github.io
$private = 'C:\dev\andersonvil-academic-os-sources\Niort-private'
$python = "$private\venv\Scripts\python.exe"
$reference = "$HOME\Downloads\Niort_codes_etudiants.md"
& $python niort/admin.py check $reference
& $python niort/package_eu.py "$private\release-suivante" $reference "$private\plan.json"
```

Le paquet reprend les deux listes privées concordantes et le manifeste au moment de sa création. Les décisions administratives prises dans une autre base doivent d’abord être reportées dans ces listes. La nouvelle clé invalide l’ancienne paire de fichiers. Ne jamais assembler des versions différentes.

## Première installation privée

1. Créer le compte gratuit sur [PythonAnywhere Europe](https://eu.pythonanywhere.com/pricing/) et confirmer l’adresse du titulaire. Le nom du compte détermine le sous-domaine. Garder la session du propriétaire ouverte pour le paramétrage.
2. Dans **Files**, à la racine privée du compte, [transférer par HTTPS](https://help.pythonanywhere.com/pages/UploadingAndDownloadingFiles/) les deux fichiers séparément. N’ajouter aucun chemin public dans **Static files**. Ne pas importer le dépôt public, le dossier de sauvegarde ou les listes étudiantes.
3. Dans une console Bash du compte, vérifier qu’aucun dossier `niort-portal` ne préexiste. Exécuter les commandes suivantes pour une première installation. Si une étape échoue, interrompre la procédure avant toute bascule.

```bash
cd "$HOME"
umask 077
chmod 600 niort.key niort-portal.zip
unzip -n niort-portal.zip
chmod 700 niort-portal
chmod 600 niort-portal/portal.sqlite3 niort-portal/portal.mac
mkvirtualenv --python=/usr/bin/python3.13 niort
python -m pip install -r "$HOME/niort-portal/requirements.txt"
cd "$HOME/niort-portal"
python -c "from eu_host import load; load(); print('Private release loaded')"
```

4. Dans **Web**, choisir **Add a new web app**, le domaine gratuit, **Manual configuration** et la même version de Python que l’environnement virtuel. Renseigner le chemin complet `/home/UTILISATEUR/.virtualenvs/niort` dans **Virtualenv** en remplaçant le nom du compte. Activer **Force HTTPS** et vérifier l’absence de toute publication statique. Voir [Flask sur PythonAnywhere](https://help.pythonanywhere.com/pages/Flask/) et [Force HTTPS](https://help.pythonanywhere.com/pages/ForcingHTTPS/).
5. Dans le fichier WSGI de cette nouvelle application, remplacer l’exemple par ce point d’entrée puis choisir **Reload**.

```python
import sys
from pathlib import Path

sys.path.insert(0, str(Path.home() / "niort-portal"))
from eu_host import load
application = load()
```

6. Tester la redirection HTTP vers HTTPS, le certificat, le formulaire, le refus d’un code inconnu, les deux profils autorisés, les liens directs sans session, la déconnexion et le refus d’accès à la base et à la clé. Ne pas créer de compte de démonstration public donnant accès aux vrais fichiers. Vérifier les journaux côté hébergeur et le comportement de la connexion depuis le réseau universitaire. Le serveur lit l’adresse transmise par [le répartiteur de PythonAnywhere](https://help.pythonanywhere.com/pages/WebAppClientIPAddresses/).
7. Une fois le portail validé, renseigner dans `config.toml` l’URL exacte `https://UTILISATEUR.eu.pythonanywhere.com/` avec barre finale. Refaire le build, tester les liens, puis publier la branche validée. Recontrôler les 135 anciennes URL avec `inventory.py --live --expect-removed`. Les documents déjà distribués peuvent subsister dans l’historique Git, les caches et les téléchargements.

## Exploitation et limites

L’[offre gratuite](https://help.pythonanywhere.com/pages/FreeAccountsFeatures/) comprend une application avec un seul processus Web, 512 Mio de disque et une expiration au bout d’un mois. Prolonger l’application avant l’échéance indiquée sur l’onglet Web. Surveiller le quota disque avant chaque mise à jour.

PythonAnywhere [déconseille les écritures SQLite sur son système de fichiers réseau](https://help.pythonanywhere.com/pages/MySiteIsSlow/). Cette version ouvre donc une copie signée en lecture seule et charge la base en mémoire au démarrage. Aucun accès concurrent en écriture au fichier distant. Les sessions et compteurs sont propres à ce processus. Un rechargement les réinitialise. Garder un seul processus et réévaluer cette architecture en cas de montée en charge. La protection par matricule ne prouve pas l’identité de l’étudiant.

Pour révoquer toutes les sessions, recharger l’application. Pour changer les droits ou les documents, générer une nouvelle version en local. Vérifier la correspondance entre le paquet et sa clé, remplacer la paire dans l’espace privé puis recharger. Pour un retrait urgent, désactiver d’abord l’application. Conserver une copie locale protégée de la version précédente. Ne restaurer que des autorisations à jour. En cas d’indisponibilité, garder les documents hors de Pages.
