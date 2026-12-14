"""Loopback only. No production settings, real accounts or real materials."""
from pathlib import Path
from tempfile import TemporaryDirectory
from threading import Thread
import secrets
import sys
import tomllib

from flask import Flask, abort, redirect, request, send_from_directory
from waitress import serve
from server import app_for
from store import SITE, initialize, replace_roster, student_key, transaction

ORIGIN = 'http://localhost:8119'
BUILD = SITE/'tmp/niort-build'


def demo(path):
    initialize(path)
    key = secrets.token_bytes(32)
    replace_roster(path, {student_key(key, '000001'): 1, student_key(key, '000002'): 0})
    with transaction(path) as db:
        for i, (course, part, title) in enumerate([
            ('micro','Part I — Foundations','Supply and demand'),
            ('micro','Part II — Strategic decisions and games','Game theory'),
            ('micro','Part III — Risk and information','Risk and insurance'),
            ('metrics','Session 1 — Covariance, correlation and regression','Correlation'),
            ('metrics','Session 2 — Sampling, probability and inference','Sampling'),
            ('micro','Part IV — Markets and asymmetric information','Asymmetric information'),
            ('metrics','Session 6 — Multiple regression, estimation and interpretation','Multiple regression'),
            ('metrics','Session 7 — Statistical properties of OLS in multiple regression','Ordinary least squares'),
            ('metrics','Session 8 — Inference, t-tests and confidence intervals','Confidence intervals'),
            ('metrics','Session 9 — Joint hypothesis tests and large samples','Joint tests'),
        ]):
            body = ('<!doctype html><meta name="viewport" content="width=device-width">'
                    '<h1>'+title+'</h1><p>Sample material for the local preview.</p>').encode()
            db.execute('INSERT INTO files VALUES (?,?,?,?,?,?,?)',
                       (str(i), course, part, 'Course supports', title, 'example.html', body))
    return app_for(path, key, ORIGIN, preview=True)


def public():
    app = Flask(__name__, static_folder=None)
    portal = tomllib.loads((SITE/'config.toml').read_text('utf8'))['extra']['niort_url']

    @app.get('/')
    @app.get('/<path:name>')
    def site(name=''):
        if request.host != '127.0.0.1:8118':
            abort(400)
        if not name or name.endswith('/'):
            name += 'index.html'
        if name == 'teaching/index.html':
            html = (BUILD/name).read_text('utf8')
            if portal:
                for url in (portal, portal.replace('/', '&#x2F;')):
                    html = html.replace('href="'+url+'"', 'href="'+ORIGIN+'/"')
            for slug in ['econometrics-niort', 'microeconomics-iii-niort']:
                html = html.replace('href="&#x2F;teaching&#x2F;'+slug+'&#x2F;"', 'href="'+ORIGIN+'/"')
            return html
        if name in ('teaching/econometrics-niort/index.html', 'teaching/microeconomics-iii-niort/index.html'):
            return redirect(ORIGIN+'/')
        return send_from_directory(BUILD, name)
    return app


if __name__ == '__main__':
    sys.path.insert(0,str(SITE/'scripts'))
    from guard_niort import audit
    audit(BUILD)
    if not (BUILD/'teaching/index.html').is_file() or (BUILD/'files/teaching/niort').exists():
        raise SystemExit('Build and audit tmp/niort-build first.')
    with TemporaryDirectory() as folder:
        Thread(target=serve, args=(public(),), kwargs=dict(host='127.0.0.1', port=8118), daemon=True).start()
        serve(demo(Path(folder)/'preview.sqlite3'), host='127.0.0.1', port=8119)
