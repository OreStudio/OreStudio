#!/usr/bin/env python3
# -*- mode: python; tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
"""A provider a test can sign in through, standing in for Google.

It answers the four things an OpenID Connect relying party reads, and it
approves everyone who asks, because the person at the browser in a test is not
the subject of the test. The token it mints is signed RS256 with a key it
generates at startup, and the key set it publishes carries the public half, so
the gateway verifies a token the way it verifies Google's.

Usage:
    test_oidc_provider.py [--port 20499] [--subject test-subject]
                          [--email person@example.com] [--unverified]
                          [--client-secret <secret>]

With --client-secret the token endpoint authenticates the client with
client_secret_basic and refuses a request that presents no secret or another
one, so a sign-in that succeeds proves the relying party resolved the value it
was given. Without it the provider accepts any client, which is what a public
client looks like.

It prints the issuer and the client id a provider row needs, then serves until
it is stopped.
"""

import argparse
import base64
import json
import subprocess
import sys
import tempfile
import threading
import time
import urllib.parse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path


def b64url(data: bytes) -> str:
    return base64.urlsafe_b64encode(data).rstrip(b"=").decode()


class signing_key:
    """An RSA key pair, made by openssl, that signs the ID token."""

    def __init__(self, kid: str):
        self.kid = kid
        self.dir = Path(tempfile.mkdtemp(prefix="test-oidc-"))
        self.private = self.dir / "private.pem"
        self.public = self.dir / "public.pem"
        subprocess.run(
            ["openssl", "genrsa", "-out", str(self.private), "2048"],
            check=True, capture_output=True,
        )
        subprocess.run(
            ["openssl", "rsa", "-in", str(self.private), "-pubout", "-out", str(self.public)],
            check=True, capture_output=True,
        )
        self.modulus, self.exponent = self._read_public_numbers()

    def _read_public_numbers(self):
        text = subprocess.run(
            ["openssl", "rsa", "-pubin", "-in", str(self.public), "-text", "-noout"],
            check=True, capture_output=True, text=True,
        ).stdout
        digits, exponent, in_modulus = [], 65537, False
        for line in text.splitlines():
            lowered = line.strip().lower()
            if lowered.startswith("modulus:"):
                in_modulus = True
                digits.append(line.split(":", 1)[1])
                continue
            if lowered.startswith(("publicexponent:", "exponent:")):
                in_modulus = False
                exponent = int(line.split(":", 1)[1].strip().split()[0])
                continue
            if in_modulus:
                digits.append(line)
        hex_modulus = "".join(d.strip().replace(":", "") for d in digits)
        modulus = int(hex_modulus, 16)
        return (
            modulus.to_bytes((modulus.bit_length() + 7) // 8, "big"),
            exponent.to_bytes((exponent.bit_length() + 7) // 8, "big"),
        )

    def jwks(self) -> dict:
        return {
            "keys": [
                {
                    "kty": "RSA",
                    "kid": self.kid,
                    "use": "sig",
                    "alg": "RS256",
                    "n": b64url(self.modulus),
                    "e": b64url(self.exponent),
                }
            ]
        }

    def sign(self, header: dict, payload: dict) -> str:
        signing_input = (
            b64url(json.dumps(header, separators=(",", ":")).encode())
            + "."
            + b64url(json.dumps(payload, separators=(",", ":")).encode())
        )
        signature = subprocess.run(
            ["openssl", "dgst", "-sha256", "-sign", str(self.private)],
            input=signing_input.encode(), check=True, capture_output=True,
        ).stdout
        return signing_input + "." + b64url(signature)


class provider:
    """What the four endpoints share: the key, the subject and the codes."""

    def __init__(self, args):
        self.args = args
        self.issuer = "http://127.0.0.1:%d" % args.port
        self.key = signing_key(args.kid)
        self.codes = {}
        self.lock = threading.Lock()

    def discovery(self) -> dict:
        return {
            "issuer": self.issuer,
            "authorization_endpoint": self.issuer + "/authorize",
            "token_endpoint": self.issuer + "/token",
            "jwks_uri": self.issuer + "/jwks",
            "response_types_supported": ["code"],
            "subject_types_supported": ["public"],
            "id_token_signing_alg_values_supported": ["RS256"],
        }

    def id_token(self, client_id: str, nonce: str) -> str:
        now = int(time.time())
        return self.key.sign(
            {"alg": "RS256", "typ": "JWT", "kid": self.key.kid},
            {
                "iss": self.issuer,
                "aud": client_id,
                "sub": self.args.subject,
                "email": self.args.email,
                "email_verified": not self.args.unverified,
                "name": "A Person",
                "nonce": nonce,
                "iat": now,
                "exp": now + 600,
            },
        )


def make_handler(state: provider):
    class handler(BaseHTTPRequestHandler):
        def log_message(self, fmt, *args):
            sys.stderr.write("provider: " + (fmt % args) + "\n")

        def _client_is_authenticated(self, state, form) -> bool:
            """Whether the caller presented the secret the provider expects.

            A secret reaches a token endpoint one of two ways: as the
            client_secret form field, or as the client_secret_basic pair in the
            Authorization header, base64 encoded. Both keep it out of the query
            string, and the provider accepts either rather than pinning a
            relying party to one.
            """
            presented = form.get("client_secret", [""])[0]
            if presented:
                return presented == state.args.client_secret
            header = self.headers.get("Authorization", "")
            if not header.startswith("Basic "):
                return False
            try:
                pair = base64.b64decode(header[len("Basic "):]).decode()
            except (ValueError, UnicodeDecodeError):
                return False
            _, _, basic_secret = pair.partition(":")
            return basic_secret == state.args.client_secret

        def _json(self, body: dict, status: int = 200):
            data = json.dumps(body).encode()
            self.send_response(status)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        def do_GET(self):
            parsed = urllib.parse.urlparse(self.path)
            query = urllib.parse.parse_qs(parsed.query)
            if parsed.path == "/.well-known/openid-configuration":
                return self._json(state.discovery())
            if parsed.path == "/jwks":
                return self._json(state.key.jwks())
            if parsed.path == "/authorize":
                redirect_uri = query.get("redirect_uri", [""])[0]
                if not redirect_uri:
                    return self._json({"error": "invalid_request"}, 400)
                code = base64.urlsafe_b64encode(tempfile.mktemp().encode()).decode()[:24]
                with state.lock:
                    state.codes[code] = {
                        "client_id": query.get("client_id", [""])[0],
                        "nonce": query.get("nonce", [""])[0],
                        "redirect_uri": redirect_uri,
                    }
                location = redirect_uri + "?" + urllib.parse.urlencode(
                    {"code": code, "state": query.get("state", [""])[0]}
                )
                self.send_response(302)
                self.send_header("Location", location)
                self.end_headers()
                return None
            return self._json({"error": "not_found"}, 404)

        def do_POST(self):
            parsed = urllib.parse.urlparse(self.path)
            length = int(self.headers.get("Content-Length", "0"))
            form = urllib.parse.parse_qs(self.rfile.read(length).decode())
            if parsed.path != "/token":
                return self._json({"error": "not_found"}, 404)
            if state.args.client_secret and not self._client_is_authenticated(state, form):
                return self._json({"error": "invalid_client"}, 401)
            code = form.get("code", [""])[0]
            with state.lock:
                held = state.codes.pop(code, None)
            if not held:
                return self._json({"error": "invalid_grant"}, 400)
            return self._json(
                {
                    "access_token": "not-a-real-access-token",
                    "token_type": "Bearer",
                    "id_token": state.id_token(held["client_id"], held["nonce"]),
                }
            )

    return handler


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--port", type=int, default=20499)
    parser.add_argument("--subject", default="test-subject")
    parser.add_argument("--email", default="person@example.com")
    parser.add_argument("--kid", default="test-provider-key")
    parser.add_argument("--unverified", action="store_true")
    parser.add_argument("--client-secret", default="")
    args = parser.parse_args()

    state = provider(args)
    server = ThreadingHTTPServer(("127.0.0.1", args.port), make_handler(state))
    print("issuer:  " + state.issuer, flush=True)
    print("client:  ores-test-client", flush=True)
    if args.client_secret:
        print("secret:  required, as the client_secret field or client_secret_basic", flush=True)
    print("subject: " + args.subject, flush=True)
    server.serve_forever()
    return 0


if __name__ == "__main__":
    sys.exit(main())
