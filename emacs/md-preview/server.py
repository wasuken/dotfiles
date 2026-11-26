#!/usr/bin/env python3
"""Markdownプレビュー用ローカルサーバ (127.0.0.1専用)。

usage: server.py PORT ROOT_DIR
- ROOT_DIR以下を配信 (画像の相対パスもそのまま効く)
- /__viewer__/ だけは、このスクリプトと同じ場所の viewer.html を返す
"""
import functools
import http.server
import os
import sys

port = int(sys.argv[1])
root = os.path.realpath(sys.argv[2])
here = os.path.dirname(os.path.realpath(__file__))


class Handler(http.server.SimpleHTTPRequestHandler):
    def translate_path(self, path):
        p = path.split("?", 1)[0].split("#", 1)[0]
        if p == "/__viewer__/":
            return os.path.join(here, "viewer.html")
        return super().translate_path(path)

    def end_headers(self):
        self.send_header("Cache-Control", "no-store")
        super().end_headers()

    def log_message(self, *args):
        pass


handler = functools.partial(Handler, directory=root)
with http.server.ThreadingHTTPServer(("127.0.0.1", port), handler) as srv:
    srv.serve_forever()
