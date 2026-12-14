"""A reviewed, external allowlist is the only input to sync. No directory uploads."""
from hashlib import sha256
from io import BytesIO
from pathlib import Path, PurePosixPath
from zipfile import ZipFile, ZipInfo, ZIP_DEFLATED
import json
import re
from store import COURSES, private, transaction

TYPES = {'.pdf', '.html', '.do', '.py', '.r', '.ipynb', '.dta', '.txt', '.md', '.csv'}
BLOCK = re.compile(r'confident|student.?id|etudiants|étudiants|roster|grades|bulletin|notes[_-]|\.env', re.I)


def safe(name):
    p = PurePosixPath(name)
    if (p.is_absolute() or '..' in p.parts or name != p.as_posix() or
            re.search(r'[\\:\x00-\x1f]', name) or BLOCK.search(name)):
        raise ValueError('Unsafe path')
    return p


def read(root, item, course, plan_dir):
    src = safe(item['source'])
    path = (root/src).resolve()
    folders = {
        'metrics': ('2026-27/Econométrie', 'Mock-Exams/Econométrie'),
        'micro': ('2026-27/Microéconomie III', 'Mock-Exams/Microéconomie L3'),
    }
    valid = (path == plan_dir/(course+'.txt') or any(
        path.is_relative_to(root/'Niort'/folder) for folder in folders[course]))
    if not valid or not path.is_relative_to(root) or path.suffix.lower() not in TYPES:
        raise ValueError('Invalid source')
    data = path.read_bytes()
    if sha256(data).hexdigest() != item['sha256']:
        raise ValueError('Unreviewed source change')
    if path.name == 'lab_microeconomie3.html':
        style = b'<style>@media(max-width:520px){.qtext .m{white-space:normal}}</style>'
        data = data.replace(b'</head>', style+b'</head>', 1)
    if path.suffix == '.html' and b'<html' not in data.lower():
        data = (b'<!doctype html><html lang="fr"><head><meta charset="utf-8">'
                b'<meta name="viewport" content="width=device-width, initial-scale=1">'+
                data.replace(b'</style>', b'</style></head><body>', 1)+b'</body></html>')
    return data


def prepare(plan):
    manifest = json.loads(plan.read_text('utf8'))
    root = private(plan.parent/manifest['root'])
    for item in manifest['resources']:
        course, name = item['course'], item['name']
        if (course not in COURSES or item['classification'] != 'course-material'
                or safe(name).name != name or not item['part'] or not item['label']):
            raise ValueError('Unapproved item')
        if name.endswith('.zip'):
            out = BytesIO()
            with ZipFile(out, 'w') as archive:
                for member in item['members']:
                    entry = safe(member['name'])
                    if entry.as_posix() in archive.namelist() or entry.suffix.lower() not in TYPES:
                        raise ValueError('Invalid ZIP entry')
                    archive.writestr(ZipInfo(entry.as_posix()), read(root, member, course, plan.parent), ZIP_DEFLATED)
            data = out.getvalue()
        else:
            if Path(name).suffix.lower() != Path(item['source']).suffix.lower():
                raise ValueError('Incorrect extension')
            data = read(root, item, course, plan.parent)
        file_id = sha256(json.dumps([course, item['part'], name]).encode()).hexdigest()[:32]
        yield file_id, course, item['part'], item['category'], item['label'], name, data


def sync(path, plan):
    rows = list(prepare(plan))
    if {r[1] for r in rows} != set(COURSES):
        raise ValueError('Incomplete plan')
    with transaction(path) as db:
        db.execute('DELETE FROM files')
        db.executemany('INSERT INTO files VALUES (?,?,?,?,?,?,?)', rows)
    print(f'{len(rows)} resources synchronized locally.')
