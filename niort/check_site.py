"""Post-build local parity and removal test. No network access."""
from pathlib import Path
import subprocess
import csv
import sys
import re
from preview import public, BUILD
from store import SITE


def old(path):
    return subprocess.check_output(['git', 'show', 'origin/gh-pages:'+path], cwd=SITE)


def normalized(data):
    return re.sub(rb'>\s+<', b'><', data.replace(b'\r\n', b'\n'))


def run():
    client = public().test_client()
    with Path(sys.argv[1]).open(encoding='utf-8-sig') as inventory:
        links = [row['path'] for row in csv.DictReader(inventory) if row['pages_url']]
    assert links
    for name in links:
        for method,headers in [('GET',{}),('HEAD',{}),('GET',{'Range':'bytes=1-3'})]:
            r = client.open('/'+name, method=method, headers=headers,base_url='http://127.0.0.1:8118')
            assert r.status_code==404
    for slug in ['econometrics-l3','econometrics-m1','econometrics-m2','data-analysis-l3','microeconomics-l1']:
        path = 'teaching/'+slug+'/index.html'
        assert normalized((BUILD/path).read_bytes()) == normalized(old(path)), slug
    files = [p for p in (SITE/'static/files/teaching').rglob('*') if p.is_file()]
    for p in files:
        assert (BUILD/p.relative_to(SITE/'static')).read_bytes() == p.read_bytes()
    print(len(links),'legacy paths return 404 (GET, HEAD, Range).')
    print('Five other course pages match ignoring layout whitespace.',len(files),'unchanged teaching files.')


if __name__ == '__main__':
    run()
