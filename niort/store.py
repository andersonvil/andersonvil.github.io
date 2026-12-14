"""Private SQLite state. Run on a local persistent volume, outside the web root."""
from contextlib import contextmanager, closing
from pathlib import Path
import hashlib
import hmac
import os
import re
import sqlite3
import threading

SITE = Path(__file__).resolve().parents[1]
COURSES = {'metrics': 'Econometrics', 'micro': 'Microeconomics III'}
YEAR = '2026–2027'
END = 1819756800  # 2027-09-01 00:00 UTC

SCHEMA = """
CREATE TABLE IF NOT EXISTS roster (student TEXT PRIMARY KEY, metrics INTEGER NOT NULL);
CREATE TABLE IF NOT EXISTS sessions (
 token TEXT PRIMARY KEY, student TEXT REFERENCES roster ON DELETE CASCADE,
 started INTEGER, seen INTEGER
);
CREATE TABLE IF NOT EXISTS attempts (source TEXT, stamp INTEGER);
CREATE TABLE IF NOT EXISTS challenges (
 token TEXT PRIMARY KEY, student TEXT REFERENCES roster ON DELETE CASCADE,
 proof TEXT, expires INTEGER, tries INTEGER
);
CREATE TABLE IF NOT EXISTS files (
 id TEXT PRIMARY KEY, course TEXT, part TEXT, category TEXT, label TEXT,
 name TEXT, body BLOB NOT NULL
);
"""


def private(path):
    path = Path(path).resolve()
    if path.is_relative_to(SITE):
        raise ValueError('Private storage must be outside this repository')
    return path


def config():
    key = bytes.fromhex(os.environ['NIORT_KEY'])
    if len(key) != 32:
        raise ValueError('Use a random 32-byte key')
    return private(os.environ['NIORT_DB']), key


def digest(key, purpose, value):
    return hmac.new(key, f'{purpose}:{value}'.encode(), hashlib.sha256).hexdigest()


def student_key(key, code):
    if not isinstance(code, str) or not re.fullmatch('[0-9]{6}', code):
        raise ValueError('Invalid student ID format')
    return digest(key, YEAR, code)


class WorkerSnapshot:
    """Keep the one-worker WSGI service off the shared filesystem after startup."""
    def __init__(self, path):
        self.lock = threading.Lock()
        self.db = sqlite3.connect(':memory:', check_same_thread=False)
        uri = path.resolve().as_uri()+'?mode=ro&immutable=1'
        with closing(sqlite3.connect(uri, uri=True)) as source:
            source.backup(self.db)
        self.db.row_factory = sqlite3.Row
        self.db.execute('PRAGMA foreign_keys=ON')
        with self.db:
            revoke(self.db)
            self.db.execute('DELETE FROM attempts')


@contextmanager
def transaction(path):
    if isinstance(path, WorkerSnapshot):
        with path.lock, path.db:
            path.db.execute('BEGIN IMMEDIATE')
            yield path.db
        return
    with closing(sqlite3.connect(path, timeout=5)) as db:
        db.row_factory = sqlite3.Row
        db.execute('PRAGMA foreign_keys=ON')
        with db:
            db.execute('BEGIN IMMEDIATE')
            yield db


def initialize(path):
    path.parent.mkdir(parents=True, exist_ok=True)
    with transaction(path) as db:
        db.executescript(SCHEMA)


def replace_roster(path, rights):
    with transaction(path) as db:
        current = dict(db.execute('SELECT student,metrics FROM roster'))
        for sid, value in current.items():
            if rights.get(sid) != value:
                db.execute('DELETE FROM roster WHERE student=?', (sid,))
        db.executemany('INSERT OR IGNORE INTO roster VALUES (?,?)', rights.items())


def revoke(db, sid=None):
    for table in ('sessions', 'challenges'):
        if sid is None:
            db.execute('DELETE FROM '+table)
        else:
            db.execute('DELETE FROM '+table+' WHERE student=?', (sid,))
