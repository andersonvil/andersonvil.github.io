"""Create a private offline release. No network, source rosters or key in the ZIP."""
from pathlib import Path
from tempfile import TemporaryDirectory
from zipfile import ZipFile, ZIP_DEFLATED
import argparse
import os
import secrets
import sys
from admin import cross_check
from eu_host import signature
from resources import sync
from store import initialize, private, replace_roster, transaction

HERE = Path(__file__).resolve().parent
CODE = ['server.py','store.py','eu_host.py','templates/portal.html']


def package(folder, reference, plan):
    folder = private(folder)
    folder.mkdir(mode=0o700,parents=True,exist_ok=True)
    release = folder/'niort-portal.zip'
    keypath = folder/'niort.key'
    if release.exists() or keypath.exists():
        raise FileExistsError('Use a new private release directory')
    key = secrets.token_bytes(32)
    rights = cross_check(private(reference),key)
    with TemporaryDirectory(dir=folder) as temp:
        dbpath = Path(temp)/'portal.sqlite3'
        initialize(dbpath)
        replace_roster(dbpath,rights)
        sync(dbpath, private(plan))
        with transaction(dbpath) as db:
            if db.execute('PRAGMA integrity_check').fetchone()[0] != 'ok':
                raise ValueError('Invalid database')
            if dict(db.execute('SELECT student,metrics FROM roster')) != rights:
                raise ValueError('Invalid access list')
            if any(db.execute('SELECT COUNT(*) FROM '+t).fetchone()[0]
                   for t in ('sessions','challenges','attempts')):
                raise ValueError('Release must contain no session state')
        draft = Path(temp)/release.name
        with ZipFile(draft, 'x', ZIP_DEFLATED) as archive:
            for name in CODE:
                archive.write(HERE/name, 'niort-portal/'+name)
            archive.write(dbpath,'niort-portal/portal.sqlite3')
            archive.writestr('niort-portal/portal.mac',signature(key,dbpath))
            lines = (HERE/'requirements.txt').read_text('ascii').splitlines()
            deps = [s for s in lines if s.split('==')[0].lower() in
                    ('flask','jinja2','werkzeug','blinker','click','itsdangerous','markupsafe')]
            archive.writestr('niort-portal/requirements.txt','\n'.join(deps)+'\n')
        with ZipFile(draft) as archive:
            if archive.testzip() is not None or len(archive.namelist()) != len(CODE)+3:
                raise ValueError('Invalid release archive')
        with keypath.open('xb') as f:
            f.write(key)
        draft.rename(release)
    print('Private release ready. Upload the ZIP and the separate key only to private storage.')


if __name__ == '__main__':
    os.umask(0o077)
    parser = argparse.ArgumentParser()
    parser.add_argument('folder',type=Path)
    parser.add_argument('reference',type=Path)
    parser.add_argument('plan',type=Path)
    args = parser.parse_args()
    try:
        package(args.folder, args.reference, args.plan)
    except Exception:
        sys.exit('Release refused. Check the two rosters, manifest, and output directory.')
