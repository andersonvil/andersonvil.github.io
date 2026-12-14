"""Offline administration. IDs never travel through command line arguments."""
import argparse
import getpass
import os
import secrets
import sys
import tempfile
import warnings
from pathlib import Path
from store import (YEAR, config, initialize, private, replace_roster, revoke,
                   student_key, transaction)


def cross_check(path, key):
    """The Markdown table is authoritative. Verify all grants against Excel."""
    if path.suffix.lower() != '.md':
        raise ValueError()
    lines = private(path).read_text('utf-8-sig').splitlines()
    header = '| Code étudiant | Prénom | Nom | Microeconomics III | Econometrics |'
    if YEAR not in lines[0] or lines.count(header) != 1:
        raise ValueError()
    rights = {}
    for line in lines[lines.index(header)+2:]:
        if not line.strip():
            continue
        left, code, _, _, micro, metrics, right = [c.strip() for c in line.split('|')]
        sid = student_key(key, code)
        if left or right or sid in rights or micro != 'Oui' or metrics not in ('Oui','Non'):
            raise ValueError()
        rights[sid] = int(metrics == 'Oui')
    if rights != read_roster(path.with_suffix('.xlsx'), key):
        raise ValueError()
    return rights


def read_roster(path, key):
    import openpyxl
    book = openpyxl.load_workbook(private(path), read_only=True, keep_links=False)
    try:
        if book.sheetnames != ['Autorisations', 'Micro III', 'Econometrie']:
            raise ValueError()
        rights = {}
        for index, sheet in enumerate(book):
            rows = sheet.iter_rows(values_only=True)
            title = next(rows)[0]
            if YEAR not in title:
                raise ValueError()
            next(rows)
            headings = next(rows)
            if headings[0] != 'Code étudiant' or (index == 0 and headings[3:] != ('Microeconomics III', 'Econometrics')):
                raise ValueError()
            seen = set()
            for row in rows:
                sid = student_key(key, row[0])
                if sid in seen:
                    raise ValueError()
                seen.add(sid)
                if index == 0:
                    if row[3] != 'Oui' or row[4] not in ('Oui', 'Non'):
                        raise ValueError()
                    rights[sid] = int(row[4] == 'Oui')
            if index and seen != {s for s, m in rights.items() if index == 1 or m}:
                raise ValueError()
        if len(rights) != 16 or sum(rights.values()) != 9:
            raise ValueError()
        return rights
    finally:
        book.close()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('action', choices=['check', 'import', 'sync', 'remove', 'grant-micro',
                                           'grant-both', 'revoke', 'revoke-all'])
    parser.add_argument('input', nargs='?', type=Path)
    args = parser.parse_args()
    action = args.action
    if (action in ('check','import','sync')) != bool(args.input):
        parser.error('Only check, import and sync take a file')
    if action == 'check':
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder)/'check.sqlite3'
            initialize(path)
            rights = cross_check(args.input, secrets.token_bytes(32))
            for _ in range(2):
                replace_roster(path, rights)
            with transaction(path) as db:
                if dict(db.execute('SELECT * FROM roster')) != rights:
                    raise ValueError()
        print('Validated twice: 16 micro, 9 both, 7 micro only.')
        return
    path, key = config()
    initialize(path)
    if action == 'import':
        replace_roster(path, cross_check(args.input, key))
    elif action == 'sync':
        from resources import sync
        sync(path, private(args.input))
    else:
        sid = None
        if action != 'revoke-all':
            warnings.simplefilter('error', getpass.GetPassWarning)
            sid = student_key(key, getpass.getpass('Student ID (hidden) '))
        with transaction(path) as db:
            revoke(db, sid)
            if action == 'remove':
                db.execute('DELETE FROM roster WHERE student=?', (sid,))
            elif action.startswith('grant-'):
                db.execute('INSERT OR REPLACE INTO roster VALUES (?,?)', (sid, action == 'grant-both'))
    print('Completed.')


if __name__ == '__main__':
    os.umask(0o077)
    try:
        main()
    except Exception:
        sys.exit('Operation refused. Check private configuration, source format and consistency.')
