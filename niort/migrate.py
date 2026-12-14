"""One-time reconstruction from the pre-migration catalogue. Writes outside Git only."""
import json
import re
import sys
import subprocess
from pathlib import Path
from hashlib import sha256
from io import BytesIO
from zipfile import ZipFile
from store import SITE, private

BASE = 'c05d5e20b52a9e28e2828b955c74ada3e7974cc9'
HOME = private(sys.argv[1])
SOURCE = HOME.parent/'Niort'
MICRO = '2026-27/Microéconomie III/'
FOLDERS = {
    'session-01': '2026-27/Econométrie/seance01/seance01',
    'session-02': '2026-27/Econométrie/seance02/seance02',
    'part-3': MICRO+'partie3',
    'part-2': MICRO+'partie2',
}


def original(path):
    return subprocess.check_output(['git', 'show', BASE+':'+path], cwd=SITE)


def source(course, rel):
    part, _, rest = rel.partition('/')
    if part in ('mock-exams', 'qcm'):
        folder = 'Microéconomie L3' if course == 'micro' else 'Econométrie'
        path = SOURCE/'Mock-Exams'/folder/('QCM' if part == 'qcm' else 'CC')/rest
    elif part in FOLDERS:
        path = SOURCE/FOLDERS[part]/rest
    else:
        path = SOURCE/MICRO/{
            'session-01.pdf': 'partie1/Séance I.pdf',
            'sessions-02-04.pdf': 'partie2/support/Séances II-IV.pdf',
            'jeux-repetes-simulateur.html': 'partie2/simulateur/'+part,
            'pile-ou-face-simulateur.html': 'partie2/simulateur/'+part,
        }[part]
    return fingerprint(path)


def fingerprint(path):
    return dict(source=path.relative_to(HOME.parent).as_posix(), sha256=sha256(path.read_bytes()).hexdigest())


def make(course, part, category, r):
    url = r['file']
    item = dict(course=course, part=part, category=category, label=r['label'], classification='course-material')
    if url.startswith('/teaching/'):
        path = HOME/(course+'.txt')
        item.update(name=path.name, **fingerprint(path))
    else:
        rel = url.split('/', 5)[5]
        item['name'] = Path(rel).name
        if rel.endswith('.zip'):
            with ZipFile(BytesIO(original('static'+url))) as archive:
                item['members'] = [dict(name=name, **source(course, rel[:-4]+'/'+name))
                                   for name in archive.namelist()]
        else:
            item.update(source(course, rel))
    return item


def main():
    HOME.mkdir(parents=True, exist_ok=True)
    guide = original('content/teaching/practical-readme.md').decode('utf8')
    metrics, micro = guide[guide.index('## Économétrie'):guide.index('## Autres cours')].split('## Microéconomie')
    for course, text in [('metrics', metrics), ('micro', '## Microéconomie'+micro)]:
        with (HOME/(course+'.txt')).open('x', encoding='utf8') as fp:
            fp.write(re.sub(r'\[([^\]]+)\]\(/[^)]+\)', r'\1', text).replace(' {#microeconomics}', ''))
    groups = json.loads(original('data/course-resource-views.json'))['groups']
    resources = []
    for group in groups:
        if not group['id'].endswith('-niort'):
            continue
        course = 'micro' if group['id'].startswith('micro') else 'metrics'
        for card in group['cards']:
            for r in card['primary']:
                resources.append(make(course, card['title'], '', r))
            for section in card['sections']:
                for row in section['rows']:
                    for r in row['resources']:
                        resources.append(make(course, card['title'], section['title'], r))
    with (HOME/'plan.json').open('x', encoding='utf8') as fp:
        json.dump(dict(root='..', resources=resources), fp, indent=2, ensure_ascii=False)
    print(len(resources), 'entries for private review')


if __name__ == '__main__':
    main()
