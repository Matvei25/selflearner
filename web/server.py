#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Mark-web: a mini chat in the browser. Standard library only, no pip dependencies.
Run:   cd ~/selflearner/web && python3 server.py
Then open http://localhost:8000

How it works:
  - keeps Mark (sbcl --script api-brain.lisp) alive as a process so he remembers the dialogue
  - GET  /       -> serves index.html
  - POST /chat   -> {"msg": "..."}           -> {"reply": "..."}
  - POST /learn  -> {"q": "...", "a": "..."} -> {"ok": true}

One Mark for all clients. Plugins (emacs and others) only talk to this server and
never start their own SBCL: two processes would overwrite memory.lisp over each other.
"""
import atexit
import json
import os
import signal
import subprocess
import sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)                         # ~/selflearner
MARK_SCRIPT = os.path.join(ROOT, "api-brain.lisp")
MARK_LOG = os.path.join(HERE, "mark-stderr.log")     # Mark's stderr (for debugging)
PORT = 8000

# Mark's stderr goes to a file rather than a PIPE: an unread PIPE overflows
# and deadlocks Mark's process for good (together with orphaned children).
STDERR_FILE = open(MARK_LOG, "a", encoding="utf-8", buffering=1)

MARK = None


def stop_mark():
    """Shut Mark down together with the server so no orphaned SBCL is left behind."""
    if MARK is not None and MARK.poll() is None:
        MARK.terminate()
        try:
            MARK.wait(timeout=3)
        except subprocess.TimeoutExpired:
            MARK.kill()


def start_mark():
    """Start Mark as a live process. The first line of stdout = READY."""
    p = subprocess.Popen(
        ["sbcl", "--script", MARK_SCRIPT],
        stdin=subprocess.PIPE, stdout=subprocess.PIPE,
        stderr=STDERR_FILE, text=True, bufsize=1,
    )
    ready = p.stdout.readline().strip()
    print("[mark] ready:", ready)
    return p


def _on_signal(signum, frame):
    stop_mark()
    sys.exit(0)


atexit.register(stop_mark)
signal.signal(signal.SIGTERM, _on_signal)
signal.signal(signal.SIGINT, _on_signal)

MARK = start_mark()


def ask_mark(msg: str) -> str:
    MARK.stdin.write(msg + "\n")
    MARK.stdin.flush()
    line = MARK.stdout.readline()
    if not line:
        raise RuntimeError("Mark is dead (restart the server)")
    # expand \n and \t back (we encoded them into a single line)
    return line.strip().replace("\\n", "\n").replace("\\t", "\t")


def learn_mark(q: str, a: str) -> bool:
    """Teach Mark a question → answer pair via the LEARN protocol (tab is the separator)."""
    q1 = q.replace("\t", " ").replace("\r", " ").replace("\n", "\\n")
    a1 = a.replace("\t", " ").replace("\r", " ").replace("\n", "\\n")
    MARK.stdin.write("LEARN\t" + q1 + "\t" + a1 + "\n")
    MARK.stdin.flush()
    line = MARK.stdout.readline()
    if not line:
        raise RuntimeError("Mark is dead (restart the server)")
    return line.strip() == "OK"


class Handler(BaseHTTPRequestHandler):
    def log_message(self, *a):   # keep the console quiet
        pass

    def _send_json(self, obj, code=200):
        out = json.dumps(obj, ensure_ascii=False).encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Access-Control-Allow-Origin", "*")
        self.end_headers()
        self.wfile.write(out)

    def do_GET(self):
        if self.path == "/":
            with open(os.path.join(HERE, "index.html"), encoding="utf-8") as f:
                body = f.read()
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.end_headers()
            self.wfile.write(body.encode("utf-8"))
            return
        self.send_response(404)
        self.end_headers()

    def do_POST(self):
        if self.path not in ("/chat", "/learn"):
            self.send_response(404)
            self.end_headers()
            return
        length = int(self.headers.get("Content-Length", 0))
        raw = self.rfile.read(length).decode("utf-8")
        try:
            data = json.loads(raw or "{}")
        except json.JSONDecodeError:
            data = {}
        try:
            if self.path == "/chat":
                self._send_json({"reply": ask_mark(data.get("msg", ""))})
            else:
                q = data.get("q", "")
                a = data.get("a", "")
                if not q.strip() or not a.strip():
                    self._send_json({"ok": False, "error": "q and a are required"}, 400)
                    return
                self._send_json({"ok": learn_mark(q, a)})
        except Exception as e:
            self._send_json({"error": str(e)}, 500)


if __name__ == "__main__":
    print("Mark-web at http://localhost:%d  (Ctrl+C to quit)" % PORT)
    try:
        ThreadingHTTPServer(("127.0.0.1", PORT), Handler).serve_forever()
    except KeyboardInterrupt:
        print("\nbye, Mark!")
    finally:
        stop_mark()
