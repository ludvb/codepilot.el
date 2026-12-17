#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Codepilot's optional, single-account ChatGPT subscription helper.

The Emacs interface receives JSON lines containing only displayable events.
Tokens, authorization codes and authorization URLs never cross that interface.
Completion requests arrive only on stdin, never in argv. Python 3.10+ / POSIX.
"""

from __future__ import annotations

import argparse
import base64
from contextlib import contextmanager
import hashlib
from http.client import IncompleteRead, RemoteDisconnected
from http.server import BaseHTTPRequestHandler, HTTPServer
import json
import math
import os
from pathlib import Path
import secrets
import signal
import stat
import sys
import tempfile
import time
from urllib.error import HTTPError, URLError
from urllib.parse import parse_qs, urlencode, urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener
import uuid


ISSUER = "https://auth.openai.com"
AUTHORIZE_URL = ISSUER + "/api/accounts/authorize"
TOKEN_URL = ISSUER + "/api/accounts/oauth/token"
DISCOVERY_URL = ISSUER + "/.well-known/openid-configuration"
RESOURCE = "https://api.openai.com/v1"
PLAN_SCOPE = "chatgpt.tokens.use.direct"
SCOPES = "openid profile email offline_access resource.invoke " + PLAN_SCOPE
INITIAL_CLIENT = "dynamic_agent_client"
MODEL = "gpt-6-luna"
CATALOG_TTL = 5 * 60
MAX_JSON = 1024 * 1024
MAX_STREAM = 2 * 1024 * 1024
MAX_ANSWER = 2048
MAX_COMPLETION_ANSWER = 65536
REASONING_EFFORTS = ("none", "low", "medium", "high", "xhigh", "max")


class Failure(Exception):
    """Only fixed, credential-free messages may be exposed by this exception."""

    def __init__(self, code, message):
        super().__init__(message)
        self.code = code
        self.details = {}


def emit(event, **fields):
    print(json.dumps({"event": event, **fields}, ensure_ascii=True), flush=True)


def require(condition, code, message):
    if not condition:
        raise Failure(code, message)


def text_field(value, limit=512):
    """Bound display strings and omit terminal/control characters."""
    return "".join(c for c in value if c.isprintable())[:limit] if isinstance(value, str) else ""


def nonempty(value):
    return isinstance(value, str) and bool(value) and len(value) <= 65536


def private_stat(info, directory=False):
    require((stat.S_ISDIR(info.st_mode) if directory else stat.S_ISREG(info.st_mode))
            and info.st_uid == os.getuid() and not (info.st_mode & 0o077)
            and (directory or info.st_nlink == 1),
            "storage_permissions", "ChatGPT storage must be owned by you, with directory mode 0700 and file mode 0600.")


class Store:
    """One host/registration record; atomic writes and an interprocess lock."""

    def __init__(self, directory):
        require(os.name == "posix", "platform", "ChatGPT login currently requires a POSIX system (Linux or macOS).")
        self.directory = Path(directory).expanduser().absolute()
        self.directory.mkdir(mode=0o700, parents=True, exist_ok=True)
        private_stat(self.directory.lstat(), directory=True)
        self.path = self.directory / "session.json"
        self.catalog_path = self.directory / "models.json"

    @contextmanager
    def locked(self, *, catalog=False):
        import fcntl

        # Only short cache-file operations use the blocking catalog lock.
        # Login/rotating refresh retain their nonblocking session lock; never
        # hold either lock while fetching a catalog or streaming inference.
        name = "models.lock" if catalog else "session.lock"
        fd = os.open(self.directory / name, os.O_RDWR | os.O_CREAT | os.O_NOFOLLOW, 0o600)
        try:
            private_stat(os.fstat(fd))
            try:
                fcntl.flock(fd, fcntl.LOCK_EX | (0 if catalog else fcntl.LOCK_NB))
            except BlockingIOError:
                raise Failure("busy", "Another ChatGPT login or token refresh is in progress. Try again when it finishes.") from None
            yield
        finally:
            # Closing releases the lock, including on cancellation or failure.
            os.close(fd)

    def read(self):
        try:
            fd = os.open(self.path, os.O_RDONLY | os.O_NOFOLLOW)
        except FileNotFoundError:
            return None
        with os.fdopen(fd, "r", encoding="utf-8") as source:
            private_stat(os.fstat(source.fileno()))
            data = source.read(MAX_JSON + 1)
        require(len(data) <= MAX_JSON, "storage_invalid", "ChatGPT storage is too large.")
        try:
            record = json.loads(data)
            host = uuid.UUID(record["ext_agent_host_id"].removeprefix("urn:uuid:"))
            valid = (record["version"] == 1 and host.version == 4
                     and record["ext_agent_host_id"] == "urn:uuid:" + str(host))
        except (ValueError, TypeError, KeyError, AttributeError):
            valid = False
        require(valid, "storage_invalid", "ChatGPT storage is invalid; restore its protected backup or use a new storage directory.")
        client = record.get("client_id")
        require(client is None or (nonempty(client) and client != INITIAL_CLIENT),
                "storage_invalid", "ChatGPT storage has an invalid issued client ID.")
        session = record.get("session")
        if session is not None:
            require(isinstance(session, dict) and nonempty(client)
                    and session.get("issuer") == ISSUER and nonempty(session.get("subject"))
                    and session.get("client_id") == client,
                    "storage_invalid", "ChatGPT storage has inconsistent account identity.")
        return record

    def write(self, record):
        self._write(self.path, record)

    def _write(self, destination, record):
        # The directory is private. Never follow a destination symlink, even
        # though replace itself would replace (rather than follow) that link.
        if destination.exists() or destination.is_symlink():
            private_stat(destination.lstat())
        fd, name = tempfile.mkstemp(prefix="." + destination.stem + "-", dir=self.directory)
        try:
            with os.fdopen(fd, "w", encoding="utf-8") as target:
                os.fchmod(target.fileno(), 0o600)
                json.dump(record, target, ensure_ascii=True)
                target.write("\n")
                target.flush()
                os.fsync(target.fileno())
            os.replace(name, destination)
            directory_fd = os.open(self.directory, os.O_RDONLY | os.O_DIRECTORY)
            try:
                os.fsync(directory_fd)
            finally:
                os.close(directory_fd)
        finally:
            if os.path.exists(name):
                os.unlink(name)

    def read_catalog(self, binding):
        """Read under the catalog lock; damaged or expired caches are misses."""
        try:
            fd = os.open(self.catalog_path, os.O_RDONLY | os.O_NOFOLLOW)
        except FileNotFoundError:
            return None
        try:
            with os.fdopen(fd, "r", encoding="utf-8") as source:
                private_stat(os.fstat(source.fileno()))
                data = source.read(MAX_JSON + 1)
            if len(data) > MAX_JSON:
                return None
            cache = json.loads(data)
            stamp, models = cache["fetched_at"], cache["models"]
            if (type(cache["version"]) is not int or cache["version"] != 1
                    or cache["binding"] != binding
                    or type(stamp) not in (int, float) or not math.isfinite(stamp)
                    or not 0 <= time.time() - stamp < CATALOG_TTL
                    or not isinstance(models, list)
                    or not all(isinstance(m, dict) and set(m) == {"slug", "display_name"}
                               and nonempty(m["slug"])
                               and isinstance(m["display_name"], str)
                               and m["display_name"] == text_field(m["display_name"])
                               for m in models)):
                return None
            return models
        except (ValueError, UnicodeError, TypeError, KeyError, OverflowError, RecursionError):
            return None

    def write_catalog(self, binding, models):
        self._write(self.catalog_path, {"version": 1, "binding": binding,
                                       "fetched_at": time.time(), "models": models})

    def discard_catalog(self):
        """Remove only expendable cache data; caller holds the catalog lock."""
        self.catalog_path.unlink(missing_ok=True)

    def initialize(self):
        record = self.read()
        if record is None:
            record = {"version": 1, "ext_agent_host_id": "urn:uuid:" + str(uuid.uuid4())}
            # Must persist before the first authorization, even if it fails.
            self.write(record)
        return record


class NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        # Never forward bearer credentials or OAuth POST bodies to a redirect.
        return None


def api_failure(status, payload=None, *, refreshing=False):
    """Map known server codes to useful errors, without echoing server text."""
    err = payload.get("error") if isinstance(payload, dict) else None
    code = (err.get("code") or err.get("type")) if isinstance(err, dict) else err
    documented = {
        "subscription_sharing_user_not_eligible": "ChatGPT plan usage is unavailable for this account, workspace or policy. Repeating sign-in will not remove this restriction.",
        "subscription_sharing_usage_limit_exceeded": "ChatGPT plan or app usage limit reached. Review https://chatgpt.com/settings/usage and try again later.",
        "subscription_sharing_usage_unavailable": "ChatGPT usage availability could not be checked. Credentials were kept; try again later.",
        "subscription_sharing_user_unavailable": "ChatGPT account or workspace information is temporarily unavailable. Credentials were kept; try again later.",
        "subscription_sharing_unsupported_capability": "The ChatGPT preview rejected a model or request capability. Check the supported Responses parameters before retrying.",
        "subscription_sharing_route_not_supported": "The ChatGPT plan route rejected this API request. Check the integration's public Responses endpoint.",
        "subscription_sharing_invalid_user": "ChatGPT subscriber context could not be validated. Check the account grant; sign in again if access was revoked.",
        "chatpass_v2_scope_not_authorized": "ChatGPT signed permission does not authorize this request. Check the saved client and granted plan scope.",
        "chatpass_v2_invalid_authorization_context": "ChatGPT signed permission context is invalid. Check the saved client and grant configuration.",
        "invalid_client": "OpenAI rejected the saved client ID. Check the registration configuration.",
    }
    if isinstance(code, str) and code in documented:
        return Failure(code, documented[code])
    if code in ("invalid_grant", "invalid_token", "invalid_refresh_token", "token_expired", "refresh_token_expired", "refresh_token_reused", "refresh_token_invalidated"):
        if refreshing:
            return Failure("refresh_expired", "ChatGPT session can no longer be renewed. Unusable tokens were cleared; run M-x codepilot-chatgpt-login again.")
        return Failure("invalid_grant", "Authorization code was rejected. Run M-x codepilot-chatgpt-login again; the issued client ID was retained.")
    if code == "access_denied":
        return Failure("access_denied", "ChatGPT sign-in or plan permission was denied. Run M-x codepilot-chatgpt-login to authorize it.")
    if code in ("model_not_found", "model_not_available", "unsupported_model"):
        return Failure("model_unavailable", "The configured model is unavailable for this ChatGPT account. Run M-x codepilot-chatgpt-diagnose to list available models.")
    if status == 429 or code in ("usage_limit_reached", "rate_limit_exceeded", "insufficient_quota", "plan_usage_limit_reached"):
        return Failure("usage_limit", "ChatGPT plan or app usage limit reached. Review ChatGPT Settings > Usage and try again later.")
    if status == 401:
        return Failure("reauth_required", "ChatGPT authorization was rejected. Run M-x codepilot-chatgpt-login again.")
    if status == 403 or code in ("insufficient_scope", "plan_not_eligible", "chatgpt_plan_not_eligible"):
        return Failure("not_eligible", "This ChatGPT account or workspace is not eligible or has not granted plan usage. Check ChatGPT permissions, then sign in again.")
    if status is not None and 500 <= status <= 599:
        return Failure("service_error", "OpenAI service error. Try again later.")
    if status is not None:
        return Failure("http_error", "OpenAI request failed (HTTP %d). Check account permissions and preview compatibility." % status)
    return Failure("stream_failed", "OpenAI reported a failed response. Partial text is not a successful completion.")


class HTTP:
    def __init__(self):
        self.opener = build_opener(NoRedirect())

    def open(self, url, *, token=None, form=None, body=None, refreshing=False):
        require(urlsplit(url).scheme == "https" and urlsplit(url).netloc in ("auth.openai.com", "api.openai.com"),
                "endpoint", "Refusing an untrusted OpenAI endpoint.")
        headers = {"Accept": "application/json", "User-Agent": "Codepilot-ChatGPT/1"}
        data = None
        if token is not None:
            require(url.startswith(RESOURCE + "/"), "endpoint", "Refusing to send a bearer token outside the OpenAI API.")
            headers["Authorization"] = "Bearer " + token
        if form is not None:
            data = urlencode(form).encode("utf-8")
            headers["Content-Type"] = "application/x-www-form-urlencoded"
        if body is not None:
            data = json.dumps(body).encode("utf-8")
            headers["Content-Type"] = "application/json"
            headers["Accept"] = "text/event-stream"
        try:
            return self.opener.open(Request(url, data=data, headers=headers), timeout=20)
        except HTTPError as error:
            try:
                payload = json.loads(error.read(MAX_JSON))
            except (ValueError, OSError):
                payload = None
            finally:
                error.close()
            failure = api_failure(error.code, payload, refreshing=refreshing)
            failure.details["http_status"] = error.code
            failure.details["response_shape"] = ("error" if isinstance(payload, dict) and "error" in payload
                                                  else "detail" if isinstance(payload, dict) and "detail" in payload else "other")
            # Request IDs are useful for support. Only accept the documented
            # opaque ID shape, never arbitrary response header text.
            request_id = error.headers.get("x-request-id", "")
            if (request_id.startswith("req_") and len(request_id) <= 256
                    and all(c.isascii() and (c.isalnum() or c in "_-") for c in request_id)):
                failure.details["request_id"] = request_id
            raise failure from None
        except (URLError, TimeoutError, OSError):
            raise Failure("network", "Could not reach OpenAI securely. Check the network and try again; a failed token renewal may require signing in again.") from None

    def json(self, url, **kwargs):
        with self.open(url, **kwargs) as response:
            data = response.read(MAX_JSON + 1)
        require(len(data) <= MAX_JSON, "response_size", "OpenAI returned an oversized response.")
        try:
            value = json.loads(data)
        except (ValueError, UnicodeError):
            raise Failure("response_format", "OpenAI returned invalid JSON.") from None
        require(isinstance(value, dict), "response_format", "OpenAI returned an unexpected response format.")
        return value


def dependency():
    try:
        import jwt
        import cryptography  # noqa: F401 -- RSA verification must be available.
    except ImportError:
        raise Failure("dependency", "Install scripts/requirements-chatgpt.txt into the Python selected by codepilot-chatgpt-python. See README.md.") from None
    return jwt


def verify_id_token(token, client_id, nonce, http, *, subject=None, refreshing=False):
    """Use PyJWT for RS256/JWKS and registered claims; bind OIDC identity."""
    jwt = dependency()
    require(nonempty(token), "id_token", "OpenAI did not return an ID token.")
    discovery = http.json(DISCOVERY_URL)
    jwks_url = discovery.get("jwks_uri", "")
    parts = urlsplit(jwks_url) if isinstance(jwks_url, str) else urlsplit("")
    require(discovery.get("issuer") == ISSUER
            and discovery.get("authorization_endpoint") == AUTHORIZE_URL
            and discovery.get("token_endpoint") == TOKEN_URL
            and parts.scheme == "https" and parts.netloc == "auth.openai.com"
            and not parts.fragment and not parts.query
            and "RS256" in discovery.get("id_token_signing_alg_values_supported", []),
            "discovery", "OpenAI identity discovery did not match the trusted issuer and endpoints.")
    jwks = http.json(jwks_url)
    try:
        header = jwt.get_unverified_header(token)
        require(header.get("alg") == "RS256" and nonempty(header.get("kid"))
                and not header.get("crit"), "id_token", "ID token has an unsupported signing header.")
        keys = [key for key in jwks.get("keys", []) if isinstance(key, dict)
                and key.get("kid") == header["kid"] and key.get("kty") == "RSA"
                and key.get("use", "sig") == "sig" and key.get("alg", "RS256") == "RS256"
                and "verify" in key.get("key_ops", ["verify"])]
        require(len(keys) == 1, "id_token", "ID token signing key was not found in OpenAI's current JWKS.")
        key = jwt.PyJWK.from_dict(keys[0], algorithm="RS256")
        claims = jwt.decode(token, key.key, algorithms=["RS256"], issuer=ISSUER,
                            audience=client_id,
                            options={"require": ["iss", "sub", "aud", "exp", "iat"]})
        require(all(isinstance(claims[k], (int, float)) and not isinstance(claims[k], bool)
                    and math.isfinite(claims[k]) for k in ("exp", "iat")),
                "id_token", "ID token has invalid timestamps.")
        require(nonempty(claims["sub"]), "id_token", "ID token has no account identity.")
        # OIDC requires azp validation for multiple audiences, and whenever
        # azp is supplied. PyJWT independently verifies audience membership.
        audience = claims["aud"]
        if "azp" in claims or (isinstance(audience, list) and len(audience) > 1):
            require(claims.get("azp") == client_id, "id_token", "ID token has a different authorized party.")
        if not refreshing or "nonce" in claims:
            actual = claims.get("nonce")
            require(nonempty(actual) and nonempty(nonce)
                    and secrets.compare_digest(actual.encode(), nonce.encode()),
                    "id_token", "ID token nonce did not match this sign-in.")
        if subject is not None:
            require(claims["sub"] == subject, "identity_changed", "The returned ChatGPT account differs from the saved account. Existing credentials were kept.")
        return claims
    except (jwt.PyJWTError, ValueError, TypeError, KeyError):
        raise Failure("id_token", "ID token signature, issuer, audience or expiry validation failed. Existing credentials were kept.") from None


def token_session(reply, client_id, nonce, http, previous=None, *, refreshing=False):
    require(nonempty(reply.get("access_token")) and reply.get("token_type", "").lower() == "bearer",
            "token_response", "OpenAI returned an invalid access token response.")
    lifetime = reply.get("expires_in")
    require(isinstance(lifetime, (int, float)) and not isinstance(lifetime, bool)
            and math.isfinite(lifetime) and lifetime > 0,
            "token_response", "OpenAI returned an invalid token expiry.")
    scope = reply.get("scope")
    if scope is None and refreshing and previous:
        scopes = previous["scopes"]
    else:
        require(isinstance(scope, str), "missing_scope", "Token response did not include the granted ChatGPT plan scope. Sign in again.")
        scopes = scope.split()
    refresh_token = reply.get("refresh_token", previous.get("refresh_token") if refreshing and previous else None)
    require(nonempty(refresh_token), "token_response", "OpenAI did not return a renewable session. Sign in again.")
    id_token = reply.get("id_token")
    if refreshing and id_token is None:
        claims = {"sub": previous["subject"], "email": previous.get("email", "")}
        id_token = previous["id_token"]
    else:
        claims = verify_id_token(id_token, client_id, nonce, http,
                                 subject=previous["subject"] if previous else None,
                                 refreshing=refreshing)
    now = time.time()
    return {"client_id": client_id, "issuer": ISSUER, "subject": claims["sub"],
            "email": claims.get("email", ""), "id_token": id_token,
            "access_token": reply["access_token"], "refresh_token": refresh_token,
            "token_type": "Bearer", "scopes": scopes, "nonce": nonce,
            "saved_at": now, "expires_at": now + lifetime}


class Authorization:
    def __init__(self, record, consent=False):
        self.client_id = record.get("client_id")
        self.state = secrets.token_urlsafe(32)
        self.nonce = secrets.token_urlsafe(32)
        self.verifier = secrets.token_urlsafe(48)
        self.start_path = "/auth/start/" + secrets.token_urlsafe(32)
        self.redirect_uri = None
        self.record = record
        self.consent = consent

    def url(self):
        challenge = base64.urlsafe_b64encode(hashlib.sha256(self.verifier.encode("ascii")).digest()).decode("ascii").rstrip("=")
        params = {"client_id": self.client_id or INITIAL_CLIENT,
                  "ext_agent_host_id": self.record["ext_agent_host_id"],
                  "response_type": "code", "redirect_uri": self.redirect_uri,
                  "scope": SCOPES, "resource": RESOURCE, "state": self.state,
                  "nonce": self.nonce, "code_challenge_method": "S256",
                  "code_challenge": challenge}
        if not self.client_id:
            params["agent_name_hint"] = "Codepilot"
        elif self.record.get("session", {}).get("id_token"):
            params["id_token_hint"] = self.record["session"]["id_token"]
        if self.consent:
            params["prompt"] = "consent"
        return AUTHORIZE_URL + "?" + urlencode(params)

    def callback(self, query):
        try:
            params = parse_qs(query, keep_blank_values=True, max_num_fields=20)
        except ValueError:
            raise Failure("callback", "Invalid ChatGPT callback parameters.") from None
        require(all(len(values) == 1 for values in params.values()), "callback", "Duplicate ChatGPT callback parameters.")
        params = {key: values[0] for key, values in params.items()}
        state = params.get("state", "")
        # Validate state even for access_denied; never show error_description.
        require(secrets.compare_digest(state.encode(), self.state.encode()),
                "state", "ChatGPT callback state did not match this sign-in.")
        if "error" in params:
            raise api_failure(None, {"error": params["error"]})
        client = params.get("client_id", self.client_id)
        require(nonempty(client) and client != INITIAL_CLIENT, "client_id", "Registration did not return an issued client ID. Start sign-in again.")
        require(self.client_id is None or client == self.client_id, "client_id", "Callback returned a different client ID. Existing registration was kept.")
        require(nonempty(params.get("code")), "callback", "ChatGPT callback did not include an authorization code.")
        return client, params["code"]


def callback_server(attempt):
    """Bind only loopback; the private start URL keeps ID hints out of argv."""
    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *_args):
            pass  # BaseHTTPRequestHandler otherwise logs codes and query URLs.

        def reply(self, status, body, location=None):
            data = body.encode("utf-8")
            self.send_response(status)
            self.send_header("Content-Type", "text/plain; charset=utf-8")
            self.send_header("Content-Length", str(len(data)))
            self.send_header("Cache-Control", "no-store")
            self.send_header("Referrer-Policy", "no-referrer")
            self.send_header("X-Content-Type-Options", "nosniff")
            if location:
                self.send_header("Location", location)
            self.end_headers()
            try:
                self.wfile.write(data)
            except (BrokenPipeError, ConnectionResetError):
                pass

        def do_GET(self):
            # Host checks also prevent DNS-rebinding requests to this listener.
            if self.headers.get("Host") != "127.0.0.1:%d" % self.server.server_port:
                self.reply(400, "Invalid callback host.")
                return
            parts = urlsplit(self.path)
            if parts.scheme or parts.netloc or parts.fragment:
                self.reply(400, "Invalid callback URL.")
            elif parts.path == attempt.start_path and not parts.query and not self.server.started:
                self.server.started = True
                self.reply(302, "Continue with ChatGPT in your browser.", attempt.url())
            elif parts.path == "/auth/callback" and self.server.result is None:
                try:
                    self.server.result = attempt.callback(parts.query)
                except Failure as error:
                    # Unrelated/bad-state requests must not cancel the real
                    # pending login. Authenticated denials do terminate it.
                    if error.code in ("state", "callback"):
                        self.reply(400, "Invalid callback. Return to Emacs if sign-in does not finish.")
                        return
                    self.server.result = error
                self.reply(200, "Callback received. Return to Emacs to see whether account validation succeeded.")
            else:
                self.reply(404, "Not found.")

    class Server(HTTPServer):
        def get_request(self):
            connection, address = super().get_request()
            connection.settimeout(2)
            return connection, address

        def handle_error(self, _request, _client_address):
            # Propagate cancellation/deadlines without printing a traceback.
            error = sys.exc_info()[1]
            if isinstance(error, Failure):
                raise error

    server = Server(("127.0.0.1", 0), Handler)
    server.result = None
    server.started = False
    server.timeout = 0.25
    attempt.redirect_uri = "http://127.0.0.1:%d/auth/callback" % server.server_port
    return server


def plan_enabled(session):
    scopes = session.get("scopes")
    return (isinstance(scopes, list) and all(isinstance(scope, str) for scope in scopes)
            and PLAN_SCOPE in scopes and "resource.invoke" in scopes)


def login(store, http, timeout, consent=False):
    dependency()  # Fail before opening the browser if setup is incomplete.
    with store.locked():
        record = store.initialize()
        attempt = Authorization(record, consent=consent)
        with callback_server(attempt) as server:
            # Only the non-credential loopback bootstrap crosses into Emacs.
            emit("browser", url="http://127.0.0.1:%d%s" % (server.server_port, attempt.start_path))
            deadline = time.monotonic() + timeout
            while server.result is None:
                require(time.monotonic() < deadline, "timeout", "ChatGPT sign-in timed out. Run M-x codepilot-chatgpt-login again.")
                server.handle_request()
            if isinstance(server.result, Failure):
                raise server.result
            client, code = server.result
        if not record.get("client_id"):
            record["client_id"] = client
            store.write(record)  # Retain issued registration even on invalid_grant.
        emit("status", message="Validating ChatGPT identity and plan permission…")
        reply = http.json(TOKEN_URL, form={"grant_type": "authorization_code", "client_id": client,
                                          "code": code, "code_verifier": attempt.verifier,
                                          "redirect_uri": attempt.redirect_uri, "resource": RESOURCE})
        session = token_session(reply, client, attempt.nonce, http, record.get("session"))
        store.write({**record, "session": session})
        require(plan_enabled(session), "missing_scope", "ChatGPT identity was verified and saved, but plan usage was not granted. Use C-u M-x codepilot-chatgpt-login to request consent again.")
        emit("login", email=text_field(session["email"]), message="ChatGPT sign-in verified; plan usage permission granted.")


def access_session(store, http):
    with store.locked():
        record = store.read()
        session = record.get("session") if record else None
        require(session is not None, "login_required", "Run M-x codepilot-chatgpt-login first.")
        require(plan_enabled(session), "missing_scope", "Saved identity has no ChatGPT plan usage permission. Use C-u M-x codepilot-chatgpt-login to request consent again.")
        require(not session.get("renewal_disabled"), "reauth_required", "The saved ChatGPT session expired or was revoked. Run M-x codepilot-chatgpt-login again.")
        require(nonempty(session.get("access_token")) and type(session.get("expires_at")) in (int, float)
                and math.isfinite(session["expires_at"]),
                "storage_invalid", "Saved session is incomplete. Sign in again.")
        if session["expires_at"] <= time.time() + 60:
            require(nonempty(session.get("refresh_token")), "reauth_required", "Saved session cannot be renewed. Sign in again.")
            emit("status", message="Renewing ChatGPT session…")
            try:
                reply = http.json(TOKEN_URL, refreshing=True,
                                  form={"grant_type": "refresh_token", "client_id": record["client_id"],
                                        "refresh_token": session["refresh_token"], "resource": RESOURCE})
            except Failure as error:
                if error.code == "refresh_expired":
                    # Keep the verified identity and issued client for reauth.
                    # The retained ID token is only an account hint, not access.
                    session = {key: value for key, value in session.items()
                               if key not in ("access_token", "refresh_token")}
                    store.write({**record, "session": {**session, "renewal_disabled": True}})
                raise
            session = token_session(reply, record["client_id"], session.get("nonce"), http,
                                    session, refreshing=True)
            store.write({**record, "session": session})
            require(plan_enabled(session), "missing_scope", "Renewed ChatGPT session has no plan usage permission. Use C-u M-x codepilot-chatgpt-login to request consent again.")
        return session


def sse_events(response):
    """Parse bounded SSE frames, including CRLF and multiline data fields.

    HTTPResponse.readline handles arbitrary socket/UTF-8 fragmentation. EOF
    does not dispatch an unterminated event: only a completed frame counts.
    """
    fields, size, event_name = [], 0, None
    while True:
        try:
            raw = response.readline(MAX_JSON + 1)
        except (IncompleteRead, RemoteDisconnected, ConnectionResetError):
            raise Failure("early_eof", "Connection ended before response.completed. Partial text is not a successful completion.") from None
        if not raw:
            return
        size += len(raw)
        require(len(raw) <= MAX_JSON and size <= MAX_STREAM, "stream_size", "ChatGPT stream exceeded its size limit; cancelled.")
        try:
            line = raw.decode("utf-8").rstrip("\r\n")
        except UnicodeError:
            raise Failure("stream_format", "OpenAI returned an invalid UTF-8 stream.") from None
        if not line:
            if fields:
                payload = "\n".join(fields)
                if payload == "[DONE]":
                    # This is not the Responses success event.
                    return
                try:
                    event = json.loads(payload)
                except ValueError:
                    raise Failure("stream_format", "OpenAI returned an invalid stream event.") from None
                require(isinstance(event, dict), "stream_format", "OpenAI returned an unexpected stream event.")
                if event_name:
                    require(event.get("type") == event_name, "stream_format", "OpenAI stream event type did not match its payload.")
                yield event
            fields, event_name = [], None
        elif line.startswith("data:"):
            value = line[5:]
            fields.append(value[1:] if value.startswith(" ") else value)
        elif line.startswith("event:"):
            event_name = line[6:].strip()


def account_models(session, http):
    """Fetch the selected account's current catalog using its inference token."""
    catalog = http.json(RESOURCE + "/models", token=session["access_token"])
    models = catalog.get("models")
    require(isinstance(models, list) and all(isinstance(m, dict) for m in models),
            "catalog", "OpenAI did not return the account-specific models array.")
    require(all(nonempty(m.get("slug")) for m in models if m.get("visibility") == "list"),
            "catalog", "OpenAI returned an invalid account-specific model entry.")
    return [{"slug": m["slug"], "display_name": text_field(m.get("display_name"))}
            for m in models if m.get("visibility") == "list"]


def catalog_binding(session):
    """Bind to verified identity, workspace/client registration and this grant.

    The issued client identifies the workspace binding. The login nonce changes
    on reauthorization and survives token rotation. Hash only these bindings
    and granted scopes, never email or bearer/refresh/ID tokens.
    """
    if (not isinstance(session, dict) or session.get("issuer") != ISSUER
            or not all(nonempty(session.get(key)) for key in ("subject", "client_id", "nonce", "access_token"))
            or session["client_id"] == INITIAL_CLIENT or session.get("renewal_disabled")
            or not plan_enabled(session)):
        return None
    fields = [session[key] for key in ("issuer", "subject", "client_id", "nonce")]
    return hashlib.sha256(json.dumps([*fields, sorted(session["scopes"])],
                                     ensure_ascii=True).encode("ascii")).hexdigest()


def cached_account_models(store, session, http, *, model=None, fresh=False):
    """Return (models, cache_hit), refreshing once for a missing selected model."""
    binding = catalog_binding(session)

    def check_current():
        record = store.read()
        require(binding is not None and record is not None
                and catalog_binding(record.get("session")) == binding,
                "session_changed", "The ChatGPT account or permission changed. Retry the request with the current session.")

    with store.locked(), store.locked(catalog=True):
        check_current()
        cached = store.read_catalog(binding)
        if not fresh and cached is not None and (model is None or any(m["slug"] == model for m in cached)):
            return cached, True
        # A failed explicit refresh must not leave an older positive result
        # available to the next completion (including after an auth failure).
        store.discard_catalog()

    models = account_models(session, http)
    with store.locked(), store.locked(catalog=True):
        check_current()
        # Re-read identity after the network call, without ever rewriting the
        # session: another process may have rotated its refresh token meanwhile.
        store.write_catalog(binding, models)
    return models, False


def account_answer(store, session, http, body, **kwargs):
    """Invalidate rejected catalog entries without retrying any inference."""
    try:
        return stream_answer(session, http, body, **kwargs)
    except Failure as error:
        if error.code in ("model_unavailable", "reauth_required", "invalid_grant", "not_eligible",
                          "access_denied", "subscription_sharing_user_not_eligible",
                          "subscription_sharing_invalid_user", "chatpass_v2_scope_not_authorized",
                          "chatpass_v2_invalid_authorization_context"):
            # This lock never waits for login/refresh or a network request.
            with store.locked(catalog=True):
                if store.read_catalog(catalog_binding(session)) is not None:
                    store.discard_catalog()
        raise


def stream_answer(session, http, body, *, answer_limit, require_text=False):
    """Emit only answer deltas; return only after verified response.completed.

    Failures after a delta remain failures. Never retry or replay inference.
    The caller emits the single terminal success event, including for an empty
    editor completion; the synthetic diagnostic additionally requires text.
    """
    answer_length = 0
    started = time.monotonic()
    metrics = {}
    with http.open(RESOURCE + "/responses", token=session["access_token"], body=body) as response:
        metrics["headers_ms"] = round((time.monotonic() - started) * 1000)
        content_type = response.headers.get("Content-Type", "").split(";", 1)[0].strip().lower()
        # The subscription route can return valid SSE without Content-Type.
        # Let the bounded parser verify that body; never accept an explicit
        # incompatible media type or weaken the required terminal event.
        require(content_type in ("", "text/event-stream"), "stream_format", "OpenAI did not return an event stream.")
        for event in sse_events(response):
            if "first_event_ms" not in metrics:
                metrics["first_event_ms"] = round((time.monotonic() - started) * 1000)
            kind = event.get("type")
            if kind == "response.output_text.delta":
                delta = event.get("delta")
                require(isinstance(delta, str), "stream_format", "OpenAI returned an invalid text delta.")
                answer_length += len(delta)
                require(answer_length <= answer_limit, "answer_size", "ChatGPT answer exceeded its size limit; cancelled. Partial text was discarded.")
                if delta and "first_text_ms" not in metrics:
                    metrics["first_text_ms"] = round((time.monotonic() - started) * 1000)
                emit("delta", text=delta)
            elif kind == "response.completed":
                result = event.get("response")
                require(isinstance(result, dict) and result.get("status") == "completed", "stream_format", "Completion event did not confirm a completed response.")
                require(not require_text or answer_length > 0, "empty_answer", "Response completed without a streamed text answer. The diagnostic did not verify text output.")
                metrics["stream_ms"] = round((time.monotonic() - started) * 1000)
                # Copy only numeric usage counters. Missing counters remain
                # unknown, not zero; never forward the response object itself.
                usage = result.get("usage")
                if isinstance(usage, dict):
                    counters = {key: usage.get(key) for key in ("input_tokens", "output_tokens")}
                    for field, keys in (("input_tokens_details", ("cached_tokens", "cache_write_tokens")),
                                        ("output_tokens_details", ("reasoning_tokens",))):
                        details = usage.get(field)
                        if isinstance(details, dict):
                            counters.update({key: details.get(key) for key in keys})
                    metrics.update({key: value for key, value in counters.items()
                                    if type(value) is int and 0 <= value <= 10**12})
                return metrics
            elif kind == "response.failed":
                raise api_failure(None, event.get("response"))
            elif kind == "response.incomplete":
                raise Failure("incomplete", "OpenAI returned response.incomplete. Partial text is not a successful completion.")
            elif kind == "error":
                raise api_failure(None, {"error": event.get("error", event)})
    raise Failure("early_eof", "Stream ended without response.completed. Partial text is not a successful completion.")


def diagnostic(store, http):
    session = access_session(store, http)
    emit("account", email=text_field(session.get("email")))
    models, _hit = cached_account_models(store, session, http, fresh=True)
    emit("models", models=[{**m, "slug": text_field(m["slug"])} for m in models])
    require(any(m["slug"] == MODEL for m in models), "model_unavailable", "gpt-6-luna is not listed for this ChatGPT account. No inference request was sent.")
    body = {"model": MODEL, "instructions": "Answer the synthetic connection test in one short line. Do not use tools.",
            "input": [{"role": "user", "content": "Say exactly: Codepilot connection OK."}],
            "reasoning": {"effort": "none"}, "store": False, "stream": True}
    emit("status", message="Testing gpt-6-luna with reasoning effort none…")
    account_answer(store, session, http, body, answer_limit=MAX_ANSWER, require_text=True)
    emit("completed", message="Verified response.completed from gpt-6-luna (reasoning effort none).")


def read_completion_request(source):
    """Read one bounded UTF-8 JSON request from a binary stdin, through EOF."""
    data = source.read(MAX_JSON + 1)
    require(len(data) <= MAX_JSON, "input_size", "ChatGPT completion input exceeded its size limit. Reduce Codepilot context or history.")
    try:
        return json.loads(data.decode("utf-8"))
    except (ValueError, UnicodeError):
        raise Failure("input_format", "Invalid ChatGPT completion request on stdin.") from None


def completion_body(request):
    """Validate the narrow editor protocol; no arbitrary API fields or URLs."""
    message = "Invalid ChatGPT completion request. Check Codepilot model, reasoning effort and answer limit settings."
    require(isinstance(request, dict) and set(request) == {"body", "max_answer_chars"}, "input_format", message)
    limit = request["max_answer_chars"]
    require(type(limit) is int and 1 <= limit <= MAX_COMPLETION_ANSWER, "input_format", message)
    body = request["body"]
    require(isinstance(body, dict) and set(body) == {"model", "instructions", "input", "reasoning", "store", "stream"}, "input_format", message)
    model = body["model"]
    require(isinstance(model, str) and 0 < len(model) <= 200
            and all(c.isascii() and (c.isalnum() or c in "-._") for c in model), "input_format", message)
    require(isinstance(body["instructions"], str) and bool(body["instructions"])
            and body["store"] is False and body["stream"] is True, "input_format", message)
    require(isinstance(body["reasoning"], dict) and set(body["reasoning"]) == {"effort"}
            and body["reasoning"]["effort"] in REASONING_EFFORTS, "input_format", message)
    items = body["input"]
    require(isinstance(items, list) and len(items) == 1 and isinstance(items[0], dict)
            and set(items[0]) == {"role", "content"} and items[0]["role"] == "user"
            and isinstance(items[0]["content"], str), "input_format", message)
    return body, limit


def complete(store, http, request):
    body, limit = completion_body(request)
    started = time.monotonic()
    session = access_session(store, http)
    auth_done = time.monotonic()
    models, cache_hit = cached_account_models(store, session, http, model=body["model"])
    catalog_done = time.monotonic()
    require(any(m["slug"] == body["model"] for m in models), "model_unavailable", "The configured model is not listed for this ChatGPT account. Run M-x codepilot-chatgpt-diagnose to list available models; no inference request was sent.")
    metrics = account_answer(store, session, http, body, answer_limit=limit)
    metrics.update(auth_ms=round((auth_done - started) * 1000),
                   catalog_ms=round((catalog_done - auth_done) * 1000),
                   catalog_cache_hit=int(cache_hit),
                   helper_total_ms=round((time.monotonic() - started) * 1000))
    emit("completed", message="Verified response.completed.", metrics=metrics)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("login", "diagnose", "complete"))
    parser.add_argument("--state-directory", required=True)
    parser.add_argument("--timeout", type=int, default=120)
    parser.add_argument("--consent", action="store_true", help="Explicitly request plan consent again during login.")
    args = parser.parse_args(argv)

    def timeout_handler(_signal, _frame):
        raise Failure("timeout", "ChatGPT operation timed out. Cancelled; run the command again to retry.")

    def cancel_handler(_signal, _frame):
        raise Failure("cancelled", "ChatGPT operation cancelled.")

    try:
        require(1 <= args.timeout <= 900, "timeout", "ChatGPT timeout must be between 1 and 900 seconds.")
        require(os.name == "posix", "platform", "ChatGPT login currently requires Linux or macOS.")
        signal.signal(signal.SIGALRM, timeout_handler)
        signal.signal(signal.SIGTERM, cancel_handler)
        signal.signal(signal.SIGHUP, cancel_handler)
        signal.signal(signal.SIGINT, cancel_handler)
        signal.setitimer(signal.ITIMER_REAL, args.timeout)
        request = read_completion_request(sys.stdin.buffer) if args.action == "complete" else None
        store, http = Store(args.state_directory), HTTP()
        if args.action == "login":
            login(store, http, args.timeout, consent=args.consent)
        elif args.action == "diagnose":
            diagnostic(store, http)
        else:
            complete(store, http, request)
        return 0
    except Failure as error:
        emit("error", code=error.code, message=str(error), **error.details)
        return 1
    except (OSError, ValueError, TypeError, KeyError):
        emit("error", code="local_error", message="ChatGPT operation failed due to a network, storage or response-format error. Check setup and retry; sign in again if token renewal was interrupted.")
        return 1
    except Exception:
        # Exceptions from TLS/JWT/HTTP implementations may contain credentials.
        # No repr, raw traceback, request, response body or URL is ever printed.
        emit("error", code="internal_error", message="ChatGPT helper failed. Check its Python dependencies and retry.")
        return 1
    finally:
        if os.name == "posix":
            signal.setitimer(signal.ITIMER_REAL, 0)


if __name__ == "__main__":
    sys.exit(main())
