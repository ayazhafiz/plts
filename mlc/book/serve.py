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


class Reader(SimpleHTTPRequestHandler):
    def do_GET(self):
        if self.path != '/progress':
            return super().do_GET()
        with sqlite3.connect(database) as db:
            marks = {k: bool(v) for k, v in db.execute('SELECT id, done FROM marks')}
        body = json.dumps(marks).encode()
        self.send_response(200)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Cache-Control', 'no-store')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_PUT(self):
        match = re.fullmatch(r'/progress/([0-9][A-Z])', self.path)
        if not match or self.headers.get('Content-Type') != 'application/json':
            return self.send_error(400)
        size = self.headers.get('Content-Length')
        if size not in ('4', '5'):
            return self.send_error(400)
        value = self.rfile.read(int(size))
        if value not in (b'true', b'false'):
            return self.send_error(400)
        # An old browser's local mark must never undo an explicit uncheck.
        insert = ('INSERT OR IGNORE' if self.headers.get('If-None-Match') == '*'
                  else 'INSERT OR REPLACE')
        with sqlite3.connect(database) as db:
            db.execute(f'{insert} INTO marks VALUES (?, ?)', (match[1], value == b'true'))
        self.send_response(204)
        self.end_headers()


os.chdir(site)
ThreadingHTTPServer(('127.0.0.1', int(os.environ['PORT'])), Reader).serve_forever()
