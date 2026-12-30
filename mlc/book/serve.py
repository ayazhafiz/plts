"""Serve one shared workbook behind the thread's portal, with state outside the site."""

import json
import os
import re
import sqlite3
import sys
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

book = Path(__file__).resolve().parent
site = (book / '.vitepress/dist').resolve()
database = Path(sys.argv[1]).resolve()
if site in database.parents or not (site / 'index.html').is_file():
    sys.exit('Build the book first and choose a progress file outside dist.')

with sqlite3.connect(database) as db:
    db.execute('CREATE TABLE IF NOT EXISTS marks (id TEXT PRIMARY KEY, done INTEGER)')
    db.execute('CREATE TABLE IF NOT EXISTS answers (id TEXT PRIMARY KEY, answer TEXT NOT NULL)')

required = {exercise for chapter in book.glob('[0-9].md')
            for exercise in re.findall(r'<Defense exercise="(\d+[A-Z]\d*)"', chapter.read_text())}


class Reader(SimpleHTTPRequestHandler):
    def do_GET(self):
        if self.path not in ('/progress', '/answers'):
            return super().do_GET()
        with sqlite3.connect(database) as db:
            if self.path == '/answers':
                data = dict(db.execute('SELECT id, answer FROM answers'))
            else:
                data = {k: bool(v) for k, v in db.execute('SELECT id, done FROM marks')}
        body = json.dumps(data).encode()
        self.send_response(200)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Cache-Control', 'no-store')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_PUT(self):
        match = re.fullmatch(r'/(progress|answers)/(\d+[A-Z]\d*)', self.path)
        if not match or self.headers.get('Content-Type') != 'application/json':
            return self.send_error(400)
        kind, exercise = match.groups()
        try:
            size = int(self.headers.get('Content-Length', '0'))
            if not 0 < size <= 65536:
                return self.send_error(400)
            value = json.loads(self.rfile.read(size))
        except (ValueError, RecursionError):
            return self.send_error(400)
        with sqlite3.connect(database) as db:
            if kind == 'answers':
                if exercise not in required or not isinstance(value, str) or not value.strip():
                    return self.send_error(400)
                db.execute('INSERT OR REPLACE INTO answers VALUES (?, ?)', (exercise, value.strip()))
            else:
                if not isinstance(value, bool):
                    return self.send_error(400)
                if value and exercise in required and not db.execute(
                        'SELECT 1 FROM answers WHERE id = ?', (exercise,)).fetchone():
                    return self.send_error(409, 'Save your answer first')
                # An old browser's local mark must never undo an explicit uncheck.
                insert = ('INSERT OR IGNORE' if self.headers.get('If-None-Match') == '*'
                          else 'INSERT OR REPLACE')
                db.execute(f'{insert} INTO marks VALUES (?, ?)', (exercise, value))
        self.send_response(204)
        self.end_headers()


os.chdir(site)
ThreadingHTTPServer(('127.0.0.1', int(os.environ['PORT'])), Reader).serve_forever()
