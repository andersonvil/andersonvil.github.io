"""WSGI entry for one PythonAnywhere Europe worker. No static mappings."""
from pathlib import Path
import hashlib
import hmac
import ipaddress
import re
from flask import abort, request
from server import app_for
from store import WorkerSnapshot


def signature(key, path):
    with path.open('rb') as stream:
        return hashlib.file_digest(stream, lambda: hmac.new(key, digestmod='sha256')).digest()


def application_for(database, key, username):
    if not re.fullmatch('[a-z0-9][a-z0-9-]*', username) or len(key) != 32:
        raise ValueError('Check private configuration')
    origin = 'https://' + username + '.eu.pythonanywhere.com'
    snapshot = WorkerSnapshot(database)
    app = app_for(snapshot, key, origin, mode='id')

    @app.before_request
    def proxy():
        # Force HTTPS must also be on in the PythonAnywhere Web tab.
        if not request.is_secure:
            abort(403)
        if request.method == 'POST':
            try:
                addr = ipaddress.ip_address(request.headers.get('X-Real-IP', ''))
            except ValueError:
                abort(403)
            # Ignore a visitor-provided Caddy header even when it exists.
            request.environ['HTTP_X_NIORT_CLIENT'] = str(addr)

    @app.after_request
    def hsts(response):
        response.headers['Strict-Transport-Security'] = 'max-age=31536000'
        return response

    return app


def load(home=None):
    home = home or Path.home()
    release = home/'niort-portal'
    database = release/'portal.sqlite3'
    key = (home/'niort.key').read_bytes()
    if not hmac.compare_digest(signature(key, database), (release/'portal.mac').read_bytes()):
        raise ValueError('Release and key do not match')
    return application_for(database, key, home.name.lower())
