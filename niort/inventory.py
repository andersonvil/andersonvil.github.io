"""Local migration inventory. Never writes to the site or changes a Git ref."""
from collections import Counter, defaultdict
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from subprocess import check_output
from urllib.parse import quote
from urllib.request import Request, urlopen
from urllib.error import HTTPError
import argparse
import csv

ROOT = Path(__file__).resolve().parents[1]
BASE = 'https://andersonvil.github.io'
PREFIX = 'files/teaching/niort/'


def git(*args):
    return check_output(['git', '-c', 'core.quotepath=false', *args], cwd=ROOT).decode().splitlines()


def status(url):
    try:
        with urlopen(Request(url, method='HEAD'), timeout=12) as res:
            return res.status
    except HTTPError as exc:
        return exc.code
    except OSError:
        return 'unverified'


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('output', type=Path)
    parser.add_argument('--live', action='store_true')
    parser.add_argument('--expect-removed', action='store_true')
    args = parser.parse_args()
    if args.output.resolve().is_relative_to(ROOT):
        parser.error('Use a private directory outside the site')
    refs = git('for-each-ref', '--format=%(refname:short)', 'refs/remotes/origin/', 'refs/tags/rollback/')
    refs = [r for r in refs if r not in ('origin', 'origin/HEAD')]
    rows = defaultdict(set)
    blobs = set()
    for line in git('log', '--no-abbrev', '--raw', '--no-renames', '--format=', *refs, '--', PREFIX, 'static/'+PREFIX):
        if line.startswith(':'):
            attrs, path = line.split('\t', 1)
            blobs.update(attrs.split()[2:4])
            rows[path.removeprefix('static/')].add('history')
    blobs.discard('0'*40)
    for ref in refs:
        for line in git('ls-tree', '-r', ref):
            meta, path = line.split('\t', 1)
            if meta.split()[2] in blobs:
                rows[path.removeprefix('static/')].add(ref)
    urls = sorted(rows)
    links = [BASE+'/'+quote(p) if p.startswith('files/') else '' for p in urls]
    with ThreadPoolExecutor(max_workers=3) as pool:
        results = list(pool.map(lambda url: status(url) if url and args.live else '', links))
    with args.output.open('x', encoding='utf-8-sig', newline='') as fp:
        out = csv.writer(fp)
        out.writerow(['path', 'pages_url', 'HEAD', *refs, 'history'])
        for path, url, code in zip(urls, links, results):
            out.writerow([path, url, code, *(int(ref in rows[path]) for ref in [*refs, 'history'])])
    print(len(rows), Counter(results), Counter(ref for refs in rows.values() for ref in refs))
    print('Aliases:', [p for p in urls if not p.startswith(PREFIX)])
    if args.expect_removed and (not args.live or len(results)<135 or any(c not in (404,410) for c in results)):
        raise SystemExit('Removal not verified')


if __name__ == '__main__':
    main()
