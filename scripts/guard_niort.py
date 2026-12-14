"""Reject private inputs, including legacy documents repackaged under new names."""
import argparse
import hashlib
import io
from pathlib import Path
import re
import subprocess
import tomllib
from urllib.parse import unquote
from html import unescape
import zipfile

ROOT = Path(__file__).resolve().parents[1]
DENY = set((ROOT/'niort/legacy.sha256').read_text().split())
PRIVATE = re.compile(r'(^|/)(\.env[^/]*|niort(-private)?/|[^/]*(codes[_-]etudiants|roster|autorisations|student[_-]?(ids|codes))[^/]*)|'
                     r'\.(sqlite[^/]*|db|pem|key|xlsx|xlsm)$', re.I)
CONTENT = re.compile(rb'files/teaching/niort/|niort_codes_etudiants|NIORT_(KEY|SMTP_PASSWORD)\s*=\s*\S|'
                     rb'SQLite format 3|BEGIN (?:RSA |EC )?PRIVATE KEY|'
                     rb'(?:^|[\s",])\d{6}@|(?:^|\n)(?:\d{6}[,;\t][^\n]*\n){3}', re.I)
ERROR = 'Private teaching data or forbidden file in the publication pipeline.'


def inspect(name, data, depth=0):
    name = unquote(name).replace('\\', '/').lower()
    if (depth > 4 or PRIVATE.search(name) or name.endswith('.map') or
            ('niort' in name and name not in {'teaching/econometrics-niort/index.html',
                                              'teaching/microeconomics-iii-niort/index.html'}) or
            hashlib.sha256(data).hexdigest() in DENY or data.startswith(b'SQLite format 3')):
        raise ValueError(ERROR)
    if data.startswith(b'PK\x03\x04') or name.lower().endswith('.zip'):
        with zipfile.ZipFile(io.BytesIO(data)) as archive:
            for member in archive.infolist():
                inspect(member.filename, archive.read(member), depth+1)
    elif b'\0' not in data[:512] and not data.startswith((b'%PDF-',b'\xff\xd8\xff',b'\x89PNG')):
        text = unescape(unquote(data.decode('utf8', 'replace'))).replace('\\/', '/')
        if (CONTENT.search(text.encode()) or ('Autorisations' in text and 'Micro III' in text)
                or ('"classification"' in text and '"course-material"' in text)
                or re.search(r'(?:["\x27][0-9]{6}["\x27]\s*,\s*){3}',text)):
            raise ValueError(ERROR)


def audit(build):
    settings = tomllib.loads((ROOT/'config.toml').read_text('utf8'))
    url = settings['extra']['niort_url']
    if url and not re.fullmatch(r'https://[a-z0-9.-]+\.[a-z]+/', url):
        raise ValueError('Use a dedicated HTTPS origin with a trailing slash')
    if not build.is_dir():
        raise ValueError('Build directory missing')
    if (build/'files/teaching/niort').exists():
        raise ValueError(ERROR)
    for path in build.rglob('*'):
        if path.is_symlink():
            raise ValueError(ERROR)
        if path.is_file():
            inspect(path.relative_to(build).as_posix(), path.read_bytes())


def tracked():
    names = subprocess.check_output(['git', 'ls-files', '-z'], cwd=ROOT).decode().split('\0')
    for name in names:
        if not name or not (ROOT/name).is_file() or name == 'niort/.env.example':
            continue
        if (PRIVATE.search(name.removeprefix('niort/')) or re.fullmatch(r'niort/.*\.(json|csv)',name)
                or re.fullmatch(r'niort-portal.*\.zip', Path(name).name, re.I)):
            raise ValueError(ERROR)
        if Path(name).suffix.lower() in {'.pdf','.zip'}:
            if hashlib.sha256((ROOT/name).read_bytes()).hexdigest() in DENY:
                raise ValueError(ERROR)
        if not name.startswith('static/') and Path(name).suffix.lower() not in {
                '.png','.jpg','.webp','.avif','.pdf','.mp3','.m4a','.docx','.odt'}:
            data = (ROOT/name).read_bytes()
            if (re.search(rb'NIORT_(KEY|SMTP_PASSWORD)\s*=\s*["\x27]?[a-zA-Z0-9+/]{20,}',data)
                    or b'CONFIDENTIEL' in data and b'Code \xc3\xa9tudiant' in data
                    or re.search(rb'(?:^|\n)(?:\d{6}[,;\t][^\n]*\n){3}',data)):
                raise ValueError(ERROR)


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('directory',type=Path)
    parser.add_argument('--tracked',action='store_true')
    args = parser.parse_args()
    if args.tracked:
        tracked()
    audit(args.directory)
    print('Niort publication checks passed.')
