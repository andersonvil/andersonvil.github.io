"""Pass authorized pages in memory to an offline browser. No real student data."""
import json
import re
from pathlib import Path
import subprocess
import sys
import tempfile
from preview import demo, ORIGIN
from resources import sync
from store import transaction, private


def main():
    with tempfile.TemporaryDirectory() as folder:
        dbpath = Path(folder)/'check.sqlite3'
        client = demo(dbpath).test_client()
        sync(dbpath, private(sys.argv[1]))
        r = client.post('/login', base_url=ORIGIN, headers={'Origin':ORIGIN}, data={'student':'000001'})
        pin = re.search(r'<code>([0-9]{8})</code>', r.get_data(as_text=True)).group(1)
        r = client.post('/verify', base_url=ORIGIN, headers={'Origin':ORIGIN}, data={'pin':pin})
        assert r.status_code == 303
        with transaction(dbpath) as db:
            ids = [row[0] for row in db.execute("SELECT id FROM files WHERE name LIKE '%.html'")]
        urls = ['/courses/micro', '/courses/metrics'] + ['/open/'+i for i in ids]
        pages = {}
        for url in urls:
            r = client.get(url, base_url=ORIGIN)
            assert r.status_code == 200
            pages[url] = {'body':r.get_data(as_text=True), 'headers':{
                'Content-Security-Policy':r.headers['Content-Security-Policy'],
                'Content-Type':r.headers['Content-Type']}}
        subprocess.run(['node', Path(__file__).with_suffix('.cjs')],
                       input=json.dumps(pages).encode(), check=True)


if __name__ == '__main__':
    main()
