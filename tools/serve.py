#!/usr/bin/env python3
"""Static server for Parolelm.

Serves ./static with the single-page-app fallback the URL scheme needs:
paths without an extension (deep links like /2026-12-22) resolve to
index.html instead of 404-ing. Binds to loopback only; the mesh gateway
publishes it as https://<port>.ports.at.ale.re.
"""

import http.server
import os
import sys

STATIC = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "static")


class Spafall(http.server.SimpleHTTPRequestHandler):
    def send_head(self):
        path = self.translate_path(self.path)
        if not os.path.exists(path) and not os.path.splitext(path)[1]:
            self.path = "/"
        return super().send_head()


if __name__ == "__main__":
    port = int(sys.argv[1]) if len(sys.argv) > 1 else 4242
    os.chdir(STATIC)
    http.server.ThreadingHTTPServer(("127.0.0.1", port), Spafall).serve_forever()
