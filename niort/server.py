"""Single-origin course portal. No public object endpoint or static directory."""
from concurrent.futures import ThreadPoolExecutor
from email.message import EmailMessage
from io import BytesIO
from pathlib import Path
from urllib.parse import urlsplit
import hmac
import ipaddress
import os
import re
import secrets
import smtplib
import ssl
import time

from flask import Flask, abort, make_response, redirect, render_template, request, send_file

from store import COURSES, END, YEAR, config, digest, student_key, transaction

COOKIE = '__Host-niort'
PENDING = '__Host-challenge'
MAX_AGE, IDLE = 8*3600, 30*60
FAIL = 'Unable to verify access. Please try again later.'
OUTBOX = ThreadPoolExecutor(max_workers=2)


def mailer():
    host, user, password, domain = (os.environ.get('NIORT_'+k, '') for k in
                                    ('SMTP_HOST', 'SMTP_USER', 'SMTP_PASSWORD', 'MAIL_DOMAIN'))
    if domain != 'etud.uco.fr' or not all(v.strip() for v in (host, user, password)):
        raise ValueError('University domain and SMTP configuration required')

    def send(code, pin):
        msg = EmailMessage()
        msg['From'], msg['To'], msg['Subject'] = user, code+'@'+domain, 'UCO Niort · Student Access'
        msg.set_content(f'Your UCO Niort verification code is {pin}.\n\n'
                        'Enter it in the browser where you requested access. It expires in five minutes. '
                        'Never share this code. If you did not request it, ignore this message.')
        with smtplib.SMTP_SSL(host, 465, timeout=10, context=ssl.create_default_context()) as smtp:
            smtp.login(user, password)
            smtp.send_message(msg)
    # Keep network activity outside the request and do not log message contents.
    def enqueue(code, pin):
        OUTBOX.submit(send, code, pin)
    return enqueue


def permitted(db, source, now):
    db.execute('DELETE FROM attempts WHERE stamp<=?', (now-86400,))
    counts = db.execute('''SELECT count(*),sum(stamp>?),sum(source=? AND stamp>?)
                           FROM attempts''', (now-600, source, now-60)).fetchone()
    if any((n or 0) >= limit for n, limit in zip(counts, (360, 60, 5))):
        return False
    return db.execute('INSERT INTO attempts VALUES (?,?)', (source, now)).lastrowid


def set_cookie(response, name, token, age):
    response.set_cookie(name, token, max_age=age, secure=True, httponly=True,
                        samesite='Lax', path='/')


def app_for(path, key, origin, *, mode='id', send=None, preview=False, clock=time.time):
    if mode not in ('id', 'email'):
        raise ValueError('Invalid access mode')
    email = mode == 'email'
    if email and not callable(send):
        raise ValueError('Email mode requires a sender')
    session_scope = mode + '-session'
    app = Flask(__name__, static_folder=None)
    app.config.update(MAX_CONTENT_LENGTH=512, MAX_FORM_MEMORY_SIZE=512)
    host = urlsplit(origin).netloc
    teaching = 'http://127.0.0.1:8118/teaching/' if preview else 'https://andersonvil.github.io/teaching/'

    @app.before_request
    def check_request():
        if request.host != host or request.query_string or request.method not in ('GET','HEAD','POST'):
            abort(400)
        if request.method == 'POST':
            if request.headers.get('Origin') != origin or request.mimetype != 'application/x-www-form-urlencoded':
                abort(403)
            if request.headers.get('Sec-Fetch-Site', 'same-origin') != 'same-origin':
                abort(403)

    @app.after_request
    def protect(resp):
        resp.headers.update({
            'Cache-Control': 'private, no-store, max-age=0',
            'Pragma': 'no-cache', 'Referrer-Policy': 'same-origin',
            'X-Content-Type-Options': 'nosniff', 'X-Frame-Options': 'DENY',
            'Cross-Origin-Resource-Policy': 'same-origin',
            'X-Robots-Tag': 'noindex, noarchive',
            'Permissions-Policy': 'camera=(), microphone=(), geolocation=()',
        })
        resp.headers.setdefault('Content-Security-Policy',
            "default-src 'none'; base-uri 'none'; frame-ancestors 'none'; "
            "style-src 'unsafe-inline'; form-action 'self'; object-src 'none'")
        return resp

    @app.errorhandler(Exception)
    def failed(exc):
        from werkzeug.exceptions import HTTPException
        status = exc.code if isinstance(exc, HTTPException) else 503
        return 'Request unavailable.', status

    def page(**kwargs):
        return render_template('portal.html', teaching=teaching, year=YEAR, preview=preview,
                               email=email, **kwargs)

    def session_hash():
        return digest(key, session_scope, request.cookies.get(COOKIE, ''))

    def current(db):
        now = int(clock())
        token = session_hash()
        db.execute('DELETE FROM sessions WHERE started<=? OR seen<=?', (now-MAX_AGE, now-IDLE))
        row = db.execute('SELECT metrics FROM sessions JOIN roster USING(student) WHERE token=?',
                         (token,)).fetchone()
        if row is None or now >= END:
            return {}
        db.execute('UPDATE sessions SET seen=? WHERE token=?', (now, token))
        return {k: v for k,v in COURSES.items() if k == 'micro' or row['metrics']}

    @app.get('/')
    def index():
        with transaction(path) as db:
            if current(db):
                return redirect('/courses', 303)
        return page()

    def attempt(db, now):
        ip = request.headers.get('X-Niort-Client') if not preview else request.remote_addr
        source = digest(key, 'ip', str(ipaddress.ip_address(ip)))
        return permitted(db, source, now) if now < END else None

    def grant(db, sid, now):
        token = secrets.token_urlsafe(32)
        db.execute('DELETE FROM sessions WHERE token=?', (session_hash(),))
        db.execute('INSERT INTO sessions VALUES (?,?,?,?)',
                   (digest(key, session_scope, token), sid, now, now))
        resp = redirect('/courses', 303)
        set_cookie(resp, COOKIE, token, min(MAX_AGE, END-now))
        if email:
            set_cookie(resp, PENDING, '', 0)
        return resp

    @app.post('/login')
    def login():
        now = int(clock())
        with transaction(path) as db:
            attempt_id = attempt(db, now)
            if not attempt_id:
                return page(error=FAIL), 429, {'Retry-After': '60'}
            code = request.form.get('student', '')
            valid = bool(re.fullmatch('[0-9]{6}', code)) and len(request.form.getlist('student')) == 1
            candidate = student_key(key, code) if valid else digest(key, 'invalid', '')
            row = db.execute('SELECT student FROM roster WHERE student=?', (candidate,)).fetchone()
            sid = row['student'] if row else None
            if not email:
                if not sid:
                    return page(error=FAIL), 401
                # Keep the global count but don't penalize classmates sharing one IP.
                db.execute('UPDATE attempts SET source=NULL WHERE rowid=?', (attempt_id,))
                return grant(db, sid, now)

            pending = digest(key, 'challenge', request.cookies.get(PENDING, ''))
            db.execute('DELETE FROM challenges WHERE token=? OR expires<=?', (pending, now))
            raw = secrets.token_urlsafe(32)
            pending = digest(key, 'challenge', raw)
            pin = f'{secrets.randbelow(10**8):08d}'
            proof = digest(key, pending, pin)
            db.execute('INSERT INTO challenges VALUES (?,?,?,?,0)', (pending, sid, proof, now+300))
            if sid:
                send(code, pin)
            resp = make_response(page(verify=True))
            set_cookie(resp, PENDING, raw, 300)
            return resp

    def verify():
        now = int(clock())
        pending = digest(key, 'challenge', request.cookies.get(PENDING, ''))
        with transaction(path) as db:
            if not attempt(db, now):
                return page(error=FAIL), 429, {'Retry-After': '60'}
            db.execute('DELETE FROM challenges WHERE expires<=?', (now,))
            row = db.execute('SELECT * FROM challenges WHERE token=?', (pending,)).fetchone()
            pins = request.form.getlist('pin')
            valid = len(pins) == 1 and re.fullmatch('[0-9]{8}', pins[0])
            proof = digest(key, pending, pins[0] if valid else '')
            if not row or not hmac.compare_digest(row['proof'], proof) or not row['student']:
                if row and row['tries'] < 3:
                    db.execute('UPDATE challenges SET tries=tries+1 WHERE token=?', (pending,))
                    return page(verify=True, error=FAIL), 401
                db.execute('DELETE FROM challenges WHERE token=?', (pending,))
                resp = make_response(page(error=FAIL), 401)
                set_cookie(resp, PENDING, '', 0)
                return resp
            sid = row['student']
            db.execute('DELETE FROM challenges WHERE token=?', (pending,))
            return grant(db, sid, now)

    if email:
        app.add_url_rule('/verify', view_func=verify, methods=['POST'])

    @app.post('/logout')
    def logout():
        with transaction(path) as db:
            db.execute('DELETE FROM sessions WHERE token=?', (session_hash(),))
            db.execute('DELETE FROM challenges WHERE token=?',
                       (digest(key, 'challenge', request.cookies.get(PENDING, '')),))
        resp = redirect('/', 303)
        set_cookie(resp, COOKIE, '', 0)
        set_cookie(resp, PENDING, '', 0)
        return resp

    @app.get('/courses')
    @app.get('/courses/<course>')
    def courses(course=None):
        with transaction(path) as db:
            allowed = current(db)
            if not allowed:
                return redirect('/', 303)
            if course and course not in allowed:
                abort(404)
            parts = {}
            if course:
                for row in db.execute('''SELECT id,part,category,label,name FROM files
                                          WHERE course=? ORDER BY rowid''', (course,)):
                    parts.setdefault(row['part'], {}).setdefault(row['category'], []).append(row)
        return page(allowed=allowed, course=course, parts=parts)

    @app.get('/open/<file_id>')
    @app.get('/download/<file_id>')
    def resource(file_id):
        with transaction(path) as db:
            allowed = current(db)
            if not allowed:
                abort(401)
            placeholders = ','.join('?' for _ in allowed)
            row = db.execute(f'SELECT name,body FROM files WHERE id=? AND course IN ({placeholders})',
                             (file_id, *allowed)).fetchone()
            if not row:
                abort(404)
        ext = Path(row['name']).suffix.lower()
        mime = {'.pdf':'application/pdf', '.html':'text/html', '.txt':'text/plain',
                '.zip':'application/zip'}.get(ext, 'application/octet-stream')
        inline = request.path.startswith('/open/') and ext in ('.pdf','.html','.txt')
        resp = send_file(BytesIO(row['body']), download_name=row['name'], mimetype=mime,
                         as_attachment=not inline, conditional=True, etag=False)
        if ext == '.html':
            resp.headers['Content-Security-Policy'] = (
                "sandbox allow-scripts; default-src 'none'; script-src 'unsafe-inline'; "
                "style-src 'unsafe-inline'; img-src data:; form-action 'none'; "
                "base-uri 'none'; frame-ancestors 'none'")
        return resp
    return app


def production_app(path, key, origin):
    mode = os.environ.get('NIORT_MODE', 'id')
    return app_for(path, key, origin, mode=mode, send=mailer() if mode == 'email' else None)


if __name__ == '__main__':
    from waitress import serve
    os.umask(0o077)
    origin = os.environ['NIORT_ORIGIN']
    if not re.fullmatch(r'https://[a-z0-9.-]+', origin):
        raise SystemExit('HTTPS is required.')
    path, key = config()
    if not path.is_file():
        raise SystemExit('Initialize private storage first.')
    app = production_app(path, key, origin)
    serve(app, host='127.0.0.1', port=8120, max_request_body_size=512,
          max_request_header_size=8192, expose_tracebacks=False)
