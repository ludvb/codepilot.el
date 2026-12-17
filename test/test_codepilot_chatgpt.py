# SPDX-License-Identifier: GPL-3.0-or-later
"""Offline protocol/security tests; never use a real account or open a browser.

Run: <chatgpt-venv>/bin/python -m unittest discover -s test -p 'test_*.py'
"""

import base64
import hashlib
import http.client
import importlib.util
import io
import json
import os
from pathlib import Path
import socket
import stat
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from unittest.mock import patch
from urllib.error import HTTPError
from urllib.parse import parse_qs, urlencode, urlsplit

import jwt
from cryptography.hazmat.primitives.asymmetric import rsa


HELPER = Path(__file__).resolve().parents[1] / "scripts" / "codepilot_chatgpt.py"
SPEC = importlib.util.spec_from_file_location("codepilot_chatgpt", HELPER)
cp = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(cp)


class Response(io.BytesIO):
    def __init__(self, value, content_type="text/event-stream"):
        super().__init__(value)
        self.headers = {"Content-Type": content_type}


def frame(event, crlf=False):
    newline = "\r\n" if crlf else "\n"
    return ("event: " + event["type"] + newline + "data: "
            + json.dumps(event, ensure_ascii=False) + newline * 2).encode()


def delta(text):
    return {"type": "response.output_text.delta", "delta": text}


COMPLETED = {"type": "response.completed", "response": {"status": "completed"}}


class FakeHTTP:
    def __init__(self, owner):
        self.owner = owner
        self.calls = []
        self.reply = None
        self.content_type = "text/event-stream"
        self.stream = frame(delta("Codepilot connection OK.")) + frame(COMPLETED)
        self.catalog = {"models": [
            {"slug": "hidden-model", "display_name": "Hidden", "visibility": "hide"},
            {"slug": cp.MODEL, "display_name": "GPT-6 Luna", "visibility": "list"},
            {"slug": "another", "display_name": "Another", "visibility": "list"}]}
        self.discovery = {"issuer": cp.ISSUER, "authorization_endpoint": cp.AUTHORIZE_URL,
                          "token_endpoint": cp.TOKEN_URL, "jwks_uri": cp.ISSUER + "/jwks",
                          "id_token_signing_alg_values_supported": ["RS256"]}
        self.jwks = {"keys": [owner.jwk]}

    def json(self, url, **kwargs):
        self.calls.append((url, kwargs))
        if url == cp.DISCOVERY_URL:
            return self.discovery
        if url == self.discovery["jwks_uri"]:
            return self.jwks
        if url == cp.RESOURCE + "/models":
            return self.catalog
        if url == cp.TOKEN_URL:
            if isinstance(self.reply, Exception):
                raise self.reply
            return self.reply(kwargs) if callable(self.reply) else self.reply
        raise AssertionError("Unexpected request")

    def open(self, url, **kwargs):
        self.calls.append((url, kwargs))
        if url != cp.RESOURCE + "/responses":
            raise AssertionError("Unexpected request")
        response = Response(self.stream, self.content_type)
        if self.content_type is None:
            response.headers = {}
        return response


class ChatGPTTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.key = rsa.generate_private_key(public_exponent=65537, key_size=2048)
        cls.jwk = json.loads(jwt.algorithms.RSAAlgorithm.to_jwk(cls.key.public_key()))
        cls.jwk.update(kid="fixture", alg="RS256", use="sig")

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.store = cp.Store(Path(self.tmp.name) / "chatgpt")
        with self.store.locked():
            self.record = self.store.initialize()
        self.http = FakeHTTP(self)
        self.events = []
        self.emitter = patch.object(cp, "emit", lambda kind, **fields: self.events.append({"event": kind, **fields}))
        self.emitter.start()
        self.addCleanup(self.emitter.stop)

    def token(self, **overrides):
        claims = {"iss": cp.ISSUER, "aud": "issued-client", "sub": "account-1",
                  "iat": int(time.time()) - 10, "exp": int(time.time()) + 3600,
                  "nonce": "nonce-1", "email": "fixture@example.invalid"}
        claims.update(overrides)
        return jwt.encode(claims, self.key, algorithm="RS256", headers={"kid": "fixture"})

    def token_reply(self, **overrides):
        reply = {"access_token": "access-secret", "refresh_token": "refresh-secret",
                 "id_token": self.token(), "token_type": "Bearer", "expires_in": 3600,
                 "scope": cp.SCOPES}
        reply.update(overrides)
        return reply

    def saved_session(self, expired=False):
        session = cp.token_session(self.token_reply(), "issued-client", "nonce-1", self.http)
        if expired:
            session["expires_at"] = time.time() - 5
        self.record.update(client_id="issued-client", session=session)
        self.store.write(self.record)
        self.http.calls.clear()
        return session

    def fails(self, code, function, *args, **kwargs):
        with self.assertRaises(cp.Failure) as result:
            function(*args, **kwargs)
        self.assertEqual(code, result.exception.code)
        return result.exception

    def test_host_is_uuid4_persisted_and_stable(self):
        first = self.record["ext_agent_host_id"]
        self.assertRegex(first, r"^urn:uuid:[a-f0-9-]{14}4[a-f0-9-]{21}$")
        self.assertEqual(first, self.store.initialize()["ext_agent_host_id"])
        self.assertEqual(0o700, stat.S_IMODE(self.store.directory.stat().st_mode))
        self.assertEqual(0o600, stat.S_IMODE(self.store.path.stat().st_mode))
        self.assertEqual(0o600, stat.S_IMODE((self.store.directory / "session.lock").stat().st_mode))

    def test_atomic_failure_keeps_old_record_and_cleans_temporary(self):
        original = self.store.path.read_bytes()
        with patch.object(cp.os, "replace", side_effect=OSError("fixture")):
            with self.assertRaises(OSError):
                self.store.write({**self.record, "client_id": "replacement"})
        self.assertEqual(original, self.store.path.read_bytes())
        self.assertEqual([], list(self.store.directory.glob(".session-*")))

    def test_private_store_rejects_symlinks_and_broad_permissions(self):
        self.store.path.chmod(0o644)
        self.fails("storage_permissions", self.store.read)
        self.fails("storage_permissions", self.store.write, self.record)
        self.store.path.unlink()
        target = Path(self.tmp.name) / "outside"
        target.write_text("not credentials")
        self.store.path.symlink_to(target)
        with self.assertRaises(OSError):
            self.store.read()
        self.fails("storage_permissions", self.store.write, self.record)
        self.assertEqual("not credentials", target.read_text())
        link = Path(self.tmp.name) / "link"
        link.symlink_to(self.store.directory)
        self.fails("storage_permissions", cp.Store, link)

    def test_bad_storage_is_not_reinitialized(self):
        original_host = self.record["ext_agent_host_id"]
        for changes in ({"version": 2}, {"ext_agent_host_id": "not-a-uuid"},
                        {"client_id": cp.INITIAL_CLIENT},
                        {"client_id": "issued-client", "session": {"subject": "other"}}):
            self.store.write({**self.record, **changes})
            self.fails("storage_invalid", self.store.initialize)
        self.assertEqual(original_host, self.record["ext_agent_host_id"])

    def test_lock_excludes_another_process(self):
        with self.store.locked():
            result = subprocess.run([sys.executable, "-I", str(HELPER), "diagnose",
                                     "--state-directory", str(self.store.directory)],
                                    text=True, capture_output=True, timeout=10)
        self.assertEqual(1, result.returncode)
        self.assertEqual("busy", json.loads(result.stdout)["code"])
        self.assertEqual("", result.stderr)
        with self.store.locked():
            pass

    def test_fresh_pkce_state_nonce_and_initial_registration(self):
        a, b = cp.Authorization(self.record), cp.Authorization(self.record)
        a.redirect_uri = "http://127.0.0.1:12345/auth/callback"
        params = parse_qs(urlsplit(a.url()).query)
        self.assertEqual([cp.INITIAL_CLIENT], params["client_id"])
        self.assertEqual(["Codepilot"], params["agent_name_hint"])
        self.assertEqual([self.record["ext_agent_host_id"]], params["ext_agent_host_id"])
        self.assertEqual([cp.RESOURCE], params["resource"])
        self.assertEqual([cp.SCOPES], params["scope"])
        expected = base64.urlsafe_b64encode(hashlib.sha256(a.verifier.encode()).digest()).decode().rstrip("=")
        self.assertEqual([expected], params["code_challenge"])
        self.assertEqual(["S256"], params["code_challenge_method"])
        for field in ("state", "nonce", "verifier", "start_path"):
            self.assertNotEqual(getattr(a, field), getattr(b, field))
        self.assertNotIn(a.verifier, a.url())

    def test_callback_requires_state_even_for_denial(self):
        attempt = cp.Authorization(self.record)
        self.fails("state", attempt.callback, "error=access_denied&state=wrong")
        self.fails("access_denied", attempt.callback, urlencode({"error": "access_denied", "state": attempt.state}))
        self.fails("client_id", attempt.callback, urlencode({"code": "code", "state": attempt.state}))
        self.fails("client_id", attempt.callback, urlencode({"code": "code", "state": attempt.state, "client_id": cp.INITIAL_CLIENT}))
        self.fails("callback", attempt.callback, urlencode({"code": "code", "state": attempt.state, "client_id": "issued"}) + "&state=duplicate")

    def test_callback_reauth_may_omit_client_but_not_change_it(self):
        self.saved_session()
        attempt = cp.Authorization(self.record)
        params = parse_qs(urlsplit(attempt.url()).query)
        self.assertNotIn("agent_name_hint", params)
        self.assertEqual(["issued-client"], params["client_id"])
        self.assertEqual([self.record["session"]["id_token"]], params["id_token_hint"])
        self.assertEqual(("issued-client", "code"), attempt.callback(urlencode({"state": attempt.state, "code": "code"})))
        self.fails("client_id", attempt.callback, urlencode({"state": attempt.state, "code": "code", "client_id": "other"}))

    def test_verify_real_signature_and_all_identity_claims(self):
        self.assertEqual("account-1", cp.verify_id_token(self.token(), "issued-client", "nonce-1", self.http)["sub"])
        for overrides in ({"iss": "https://attacker.invalid"}, {"aud": "other-client"},
                          {"exp": time.time() - 1}, {"iat": time.time() + 100},
                          {"nonce": "wrong"}, {"sub": ""}, {"aud": ["issued-client", "other"]},
                          {"azp": "other"}, {"exp": "9999999999"}):
            with self.subTest(overrides=overrides):
                self.fails("id_token", cp.verify_id_token, self.token(**overrides), "issued-client", "nonce-1", self.http)
        token = self.token()
        segments = token.split(".")
        signature = bytearray(base64.urlsafe_b64decode(segments[2] + "=="))
        signature[0] ^= 1
        segments[2] = base64.urlsafe_b64encode(signature).decode().rstrip("=")
        self.fails("id_token", cp.verify_id_token, ".".join(segments), "issued-client", "nonce-1", self.http)

    def test_missing_claims_unsigned_and_symmetric_tokens_are_rejected(self):
        for claim in ("iss", "aud", "sub", "exp", "iat", "nonce"):
            claims = jwt.decode(self.token(), options={"verify_signature": False})
            del claims[claim]
            signed = jwt.encode(claims, self.key, algorithm="RS256", headers={"kid": "fixture"})
            self.fails("id_token", cp.verify_id_token, signed, "issued-client", "nonce-1", self.http)
        for algorithm, key in (("none", None), ("HS256", "x" * 32)):
            signed = jwt.encode({"sub": "account-1"}, key, algorithm=algorithm, headers={"kid": "fixture"})
            self.fails("id_token", cp.verify_id_token, signed, "issued-client", "nonce-1", self.http)

    def test_jwks_and_discovery_do_not_follow_untrusted_keys(self):
        self.http.discovery["jwks_uri"] = "https://evil.invalid/jwks"
        self.fails("discovery", cp.verify_id_token, self.token(), "issued-client", "nonce-1", self.http)
        self.assertEqual([cp.DISCOVERY_URL], [call[0] for call in self.http.calls])
        self.http = FakeHTTP(self)
        self.http.jwks = {"keys": [{**self.jwk, "kid": "other"}]}
        self.fails("id_token", cp.verify_id_token, self.token(), "issued-client", "nonce-1", self.http)
        self.http.jwks = {"keys": [self.jwk, self.jwk]}
        self.fails("id_token", cp.verify_id_token, self.token(), "issued-client", "nonce-1", self.http)

    def test_new_key_is_fetched_each_verification(self):
        cp.verify_id_token(self.token(), "issued-client", "nonce-1", self.http)
        new_key = rsa.generate_private_key(public_exponent=65537, key_size=2048)
        new_jwk = json.loads(jwt.algorithms.RSAAlgorithm.to_jwk(new_key.public_key()))
        new_jwk.update(kid="rotated", alg="RS256", use="sig")
        claims = jwt.decode(self.token(), options={"verify_signature": False})
        self.http.jwks = {"keys": [new_jwk]}
        signed = jwt.encode(claims, new_key, algorithm="RS256", headers={"kid": "rotated"})
        cp.verify_id_token(signed, "issued-client", "nonce-1", self.http)

    def test_identity_change_does_not_overwrite_stored_session(self):
        previous = self.saved_session()
        before = self.store.path.read_bytes()
        self.fails("identity_changed", cp.token_session,
                   self.token_reply(id_token=self.token(sub="other")), "issued-client", "nonce-1", self.http, previous)
        self.assertEqual(before, self.store.path.read_bytes())

    def test_plan_scope_is_taken_only_from_token_response(self):
        self.fails("missing_scope", cp.token_session, self.token_reply(scope=None), "issued-client", "nonce-1", self.http)
        for scope in ("openid profile email", "chatgpt.tokens.use.direct"):
            session = cp.token_session(self.token_reply(scope=scope), "issued-client", "nonce-1", self.http)
            self.assertFalse(cp.plan_enabled(session))
            self.assertEqual("account-1", session["subject"])
        for updates in ({"expires_in": -1}, {"expires_in": True}, {"token_type": "Basic"}, {"refresh_token": ""}):
            self.fails("token_response", cp.token_session, self.token_reply(**updates), "issued-client", "nonce-1", self.http)

    def run_login(self, returning=False, exchange_error=False, scope=cp.SCOPES):
        if returning:
            self.saved_session()
        observed, worker_errors, workers = {}, [], []

        def fake_browser(event, **fields):
            self.events.append({"event": event, **fields})
            if event != "browser":
                return
            self.assertEqual(self.record["ext_agent_host_id"], self.store.read()["ext_agent_host_id"])

            def browser():
                try:
                    start = urlsplit(fields["url"])
                    observed["start_url"] = fields["url"]
                    connection = http.client.HTTPConnection(start.hostname, start.port, timeout=5)
                    connection.request("GET", start.path)
                    response = connection.getresponse()
                    self.assertEqual(302, response.status)
                    self.assertEqual("no-store", response.getheader("Cache-Control"))
                    self.assertEqual("no-referrer", response.getheader("Referrer-Policy"))
                    authorization = urlsplit(response.getheader("Location"))
                    self.assertEqual(cp.AUTHORIZE_URL, authorization.scheme + "://" + authorization.netloc + authorization.path)
                    response.read()
                    observed["params"] = parse_qs(authorization.query)
                    params = observed["params"]
                    self.http.reply = (cp.Failure("invalid_grant", "Authorization code rejected.") if exchange_error
                                       else self.token_reply(id_token=self.token(nonce=params["nonce"][0]), scope=scope))
                    callback = urlsplit(params["redirect_uri"][0])
                    query = {"state": params["state"][0], "code": "code-secret", "client_id": "issued-client"}
                    connection.request("GET", callback.path + "?" + urlencode(query))
                    response = connection.getresponse()
                    self.assertEqual(200, response.status)
                    self.assertNotIn(b"code-secret", response.read())
                    connection.close()
                except BaseException as error:
                    worker_errors.append(error)

            worker = threading.Thread(target=browser, daemon=True)
            workers.append(worker)
            worker.start()

        with patch.object(cp, "emit", fake_browser):
            if exchange_error:
                self.fails("invalid_grant", cp.login, self.store, self.http, 5)
            elif cp.PLAN_SCOPE not in scope.split():
                self.fails("missing_scope", cp.login, self.store, self.http, 5)
            else:
                cp.login(self.store, self.http, 5)
        for worker in workers:
            worker.join(6)
            self.assertFalse(worker.is_alive())
        if worker_errors:
            raise worker_errors[0]
        return observed

    def test_first_login_exchanges_issued_client_and_exact_pkce_uri(self):
        observed = self.run_login()
        stored = self.store.read()
        self.assertEqual("issued-client", stored["client_id"])
        self.assertEqual("account-1", stored["session"]["subject"])
        token_calls = [call for call in self.http.calls if call[0] == cp.TOKEN_URL]
        self.assertEqual(1, len(token_calls))
        form = token_calls[0][1]["form"]
        self.assertEqual("authorization_code", form["grant_type"])
        self.assertEqual("issued-client", form["client_id"])
        self.assertEqual(observed["params"]["redirect_uri"][0], form["redirect_uri"])
        digest = base64.urlsafe_b64encode(hashlib.sha256(form["code_verifier"].encode()).digest()).decode().rstrip("=")
        self.assertEqual(observed["params"]["code_challenge"][0], digest)
        self.assertEqual(cp.RESOURCE, form["resource"])
        self.assertNotIn("client_secret", form)
        output = json.dumps(self.events)
        for secret in ("access-secret", "refresh-secret", "code-secret", form["code_verifier"], stored["session"]["id_token"]):
            self.assertNotIn(secret, output)
        with self.store.locked():
            pass

    def test_reauth_keeps_issued_client_and_hint_out_of_event_pipe(self):
        observed = self.run_login(returning=True)
        params = observed["params"]
        self.assertEqual(["issued-client"], params["client_id"])
        self.assertNotIn("agent_name_hint", params)
        self.assertIn("id_token_hint", params)
        self.assertNotIn(params["id_token_hint"][0], json.dumps(self.events))
        self.assertNotIn("auth.openai.com", observed["start_url"])

    def test_failed_initial_exchange_retains_issued_registration(self):
        self.run_login(exchange_error=True)
        self.assertEqual("issued-client", self.store.read()["client_id"])
        self.assertNotIn("session", self.store.read())

    def test_missing_grant_retains_verified_identity_but_blocks_diagnostic(self):
        self.run_login(scope="openid profile email")
        session = self.store.read()["session"]
        self.assertEqual("account-1", session["subject"])
        self.assertFalse(cp.plan_enabled(session))
        self.http.calls.clear()
        self.fails("missing_scope", cp.diagnostic, self.store, self.http)
        self.assertEqual([], self.http.calls)
        attempt = cp.Authorization(self.store.read())
        self.assertNotIn("prompt", parse_qs(urlsplit(attempt.url()).query))
        consent = cp.Authorization(self.store.read(), consent=True)
        self.assertEqual(["consent"], parse_qs(urlsplit(consent.url()).query)["prompt"])

    def test_listener_ignores_bad_state_and_rejects_wrong_host_and_path(self):
        attempt = cp.Authorization(self.record)
        with cp.callback_server(attempt) as server:
            self.assertEqual("127.0.0.1", server.server_address[0])
            for path, headers in (("/auth/callback?state=bad&error=access_denied", {}),
                                  ("/callback?state=" + attempt.state, {}),
                                  (attempt.start_path, {"Host": "attacker.invalid"})):
                worker = threading.Thread(target=server.handle_request)
                worker.start()
                connection = http.client.HTTPConnection("127.0.0.1", server.server_port, timeout=3)
                connection.request("GET", path, headers=headers)
                response = connection.getresponse()
                self.assertIn(response.status, (400, 404))
                response.read()
                connection.close()
                worker.join(3)
                self.assertIsNone(server.result)

    def test_login_timeout_releases_listener_and_lock(self):
        self.fails("timeout", cp.login, self.store, self.http, 0.01)
        url = urlsplit(self.events[0]["url"])
        with self.assertRaises(OSError):
            socket.create_connection((url.hostname, url.port), timeout=1)
        with self.store.locked():
            pass

    def test_refresh_atomically_rotates_and_omits_scope(self):
        previous = self.saved_session(expired=True)
        self.http.reply = {"access_token": "new-access", "refresh_token": "rotated-refresh",
                           "expires_in": 3600, "token_type": "Bearer"}
        session = cp.access_session(self.store, self.http)
        self.assertEqual("new-access", session["access_token"])
        self.assertEqual("rotated-refresh", self.store.read()["session"]["refresh_token"])
        self.assertEqual(previous["id_token"], session["id_token"])
        form = self.http.calls[0][1]["form"]
        self.assertEqual({"grant_type": "refresh_token", "client_id": "issued-client",
                          "refresh_token": "refresh-secret", "resource": cp.RESOURCE}, form)
        self.http.calls.clear()
        self.assertEqual(session, cp.access_session(self.store, self.http))
        self.assertEqual([], self.http.calls)

    def test_refresh_without_replacement_retains_refresh_token(self):
        self.saved_session(expired=True)
        self.http.reply = {"access_token": "new-access", "expires_in": 3600, "token_type": "Bearer"}
        self.assertEqual("refresh-secret", cp.access_session(self.store, self.http)["refresh_token"])

    def test_refresh_optional_id_token_validates_identity_and_nonce_if_present(self):
        self.saved_session(expired=True)
        claims = jwt.decode(self.token(), options={"verify_signature": False})
        del claims["nonce"]
        refreshed_id = jwt.encode(claims, self.key, algorithm="RS256", headers={"kid": "fixture"})
        self.http.reply = self.token_reply(id_token=refreshed_id)
        self.assertEqual(refreshed_id, cp.access_session(self.store, self.http)["id_token"])
        self.saved_session(expired=True)
        self.http.reply = self.token_reply(id_token=self.token(nonce="wrong"))
        before = self.store.path.read_bytes()
        self.fails("id_token", cp.access_session, self.store, self.http)
        self.assertEqual(before, self.store.path.read_bytes())

    def test_terminal_refresh_clears_unusable_tokens_but_keeps_identity(self):
        self.saved_session(expired=True)
        self.http.reply = cp.api_failure(400, {"error": "invalid_grant"}, refreshing=True)
        self.fails("refresh_expired", cp.access_session, self.store, self.http)
        session = self.store.read()["session"]
        self.assertNotIn("access_token", session)
        self.assertNotIn("refresh_token", session)
        self.assertEqual("account-1", session["subject"])
        self.assertEqual("issued-client", session["client_id"])
        self.fails("reauth_required", cp.access_session, self.store, self.http)

    def test_temporary_refresh_failure_keeps_credentials(self):
        self.saved_session(expired=True)
        before = self.store.path.read_bytes()
        self.http.reply = cp.api_failure(503)
        self.fails("service_error", cp.access_session, self.store, self.http)
        self.assertEqual(before, self.store.path.read_bytes())

    def test_refresh_revoked_scope_persists_rotation_but_blocks_inference(self):
        self.saved_session(expired=True)
        self.http.reply = self.token_reply(scope="openid")
        self.fails("missing_scope", cp.access_session, self.store, self.http)
        self.assertEqual(["openid"], self.store.read()["session"]["scopes"])

    def test_lock_prevents_rotating_refresh_race(self):
        self.saved_session(expired=True)
        with self.store.locked():
            self.fails("busy", cp.access_session, self.store, self.http)
        self.assertEqual([], self.http.calls)
        self.http.reply = self.token_reply(refresh_token="rotated")
        cp.access_session(self.store, self.http)
        self.assertEqual("rotated", self.store.read()["session"]["refresh_token"])

    def test_catalog_is_account_specific_and_body_is_preview_compatible(self):
        self.saved_session()
        cp.diagnostic(self.store, self.http)
        catalog, inference = self.http.calls
        self.assertEqual(cp.RESOURCE + "/models", catalog[0])
        self.assertEqual("access-secret", catalog[1]["token"])
        self.assertEqual(catalog[1]["token"], inference[1]["token"])
        models = next(event["models"] for event in self.events if event["event"] == "models")
        self.assertEqual([cp.MODEL, "another"], [m["slug"] for m in models])
        body = inference[1]["body"]
        self.assertEqual({"model", "instructions", "input", "reasoning", "store", "stream"}, set(body))
        self.assertEqual({"effort": "none"}, body["reasoning"])
        self.assertEqual(cp.MODEL, body["model"])
        self.assertFalse(body["store"])
        self.assertTrue(body["stream"])
        self.assertEqual([{"role": "user", "content": "Say exactly: Codepilot connection OK."}], body["input"])
        self.assertEqual("completed", self.events[-1]["event"])

    def test_missing_model_does_not_call_inference_or_fallback(self):
        self.saved_session()
        self.http.catalog = {"models": [{"slug": cp.MODEL, "visibility": "hide"}]}
        self.fails("model_unavailable", cp.diagnostic, self.store, self.http)
        self.assertEqual(1, len(self.http.calls))
        self.assertTrue(any(event["event"] == "models" for event in self.events))

    def test_valid_sse_without_content_type_is_accepted(self):
        self.saved_session()
        self.http.content_type = None
        cp.diagnostic(self.store, self.http)
        self.assertEqual("completed", self.events[-1]["event"])

    def test_missing_content_type_still_requires_valid_completed_stream(self):
        self.saved_session()
        self.http.content_type = None
        for stream in (b"<html>not a stream</html>",
                       b'{"error":{"message":"access-secret"}}',
                       frame(delta("partial"))):
            with self.subTest(stream=stream):
                self.events.clear()
                self.http.stream = stream
                self.fails("early_eof", cp.diagnostic, self.store, self.http)
                self.assertFalse(any(e["event"] == "completed" for e in self.events))

    def test_explicit_non_sse_content_type_is_rejected(self):
        self.saved_session()
        for content_type in ("application/json", "text/html"):
            with self.subTest(content_type=content_type):
                self.http.content_type = content_type
                self.fails("stream_format", cp.diagnostic, self.store, self.http)

    def test_regular_api_catalog_shape_is_rejected(self):
        self.saved_session()
        self.http.catalog = {"data": [{"id": cp.MODEL}]}
        self.fails("catalog", cp.diagnostic, self.store, self.http)

    def test_stream_only_text_deltas_not_reasoning_or_done_snapshots(self):
        self.saved_session()
        self.http.stream = (frame({"type": "response.reasoning_summary_text.delta", "delta": "private reasoning"})
                            + frame(delta("fine"), crlf=True)
                            + frame({"type": "response.output_text.done", "text": "duplicate"})
                            + frame(COMPLETED))
        cp.diagnostic(self.store, self.http)
        self.assertEqual(["fine"], [e["text"] for e in self.events if e["event"] == "delta"])

    def test_failure_after_text_is_not_completed(self):
        self.saved_session()
        failures = [("usage_limit", {"type": "response.failed", "response": {"error": {"code": "usage_limit_reached", "message": "access-secret"}}}),
                    ("incomplete", {"type": "response.incomplete", "response": {"status": "incomplete"}}),
                    ("not_eligible", {"type": "error", "code": "insufficient_scope", "message": "refresh-secret"}),
                    ("subscription_sharing_usage_limit_exceeded", {"type": "response.failed", "response": {"error": {"code": "subscription_sharing_usage_limit_exceeded"}}}),
                    ("subscription_sharing_usage_unavailable", {"type": "error", "code": "subscription_sharing_usage_unavailable"}),
                    ("subscription_sharing_user_not_eligible", {"type": "error", "code": "subscription_sharing_user_not_eligible"})]
        for code, event in failures:
            with self.subTest(code=code):
                self.events.clear()
                self.http.stream = frame(delta("partial")) + frame(event) + frame(COMPLETED)
                error = self.fails(code, cp.diagnostic, self.store, self.http)
                self.assertNotIn("secret", str(error))
                self.assertFalse(any(e["event"] == "completed" for e in self.events))

    def test_early_eof_done_marker_and_unterminated_completion_fail(self):
        self.saved_session()
        for ending in (b"", b"data: [DONE]\n\n", frame(COMPLETED).rstrip(b"\n")):
            self.http.stream = frame(delta("partial")) + ending
            self.fails("early_eof", cp.diagnostic, self.store, self.http)

    def test_completed_without_text_is_not_a_successful_text_test(self):
        self.saved_session()
        self.http.stream = frame(COMPLETED)
        self.fails("empty_answer", cp.diagnostic, self.store, self.http)

    def test_chunked_disconnect_is_reported_as_early_eof(self):
        response = Response(frame(delta("partial")))
        with patch.object(response, "readline", side_effect=http.client.IncompleteRead(b"secret")):
            error = self.fails("early_eof", list, cp.sse_events(response))
        self.assertNotIn("secret", str(error))

    def test_bounded_answer_and_stream(self):
        self.saved_session()
        self.http.stream = frame(delta("a" * (cp.MAX_ANSWER + 1))) + frame(COMPLETED)
        self.fails("answer_size", cp.diagnostic, self.store, self.http)
        self.fails("stream_size", list, cp.sse_events(Response(b"data: " + b"a" * cp.MAX_JSON)))
        self.fails("stream_format", list, cp.sse_events(Response(b"data: invalid\n\n")))

    def test_sse_fragmentation_utf8_crlf_multiline_and_comments(self):
        data = (b": keepalive\r\n\r\nevent: response.output_text.delta\r\n"
                b'data: {"type":"response.output_text.delta",\r\n'
                + 'data: "delta":"å"}\r\n\r\n'.encode())

        class Fragmented(io.RawIOBase):
            def __init__(self):
                self.input = io.BytesIO(data)

            def readable(self):
                return True

            def readinto(self, buffer):
                chunk = self.input.read(1)
                buffer[:len(chunk)] = chunk
                return len(chunk)

        with io.BufferedReader(Fragmented(), buffer_size=2) as response:
            self.assertEqual([delta("å")], list(cp.sse_events(response)))

    def test_http_forms_bearers_and_redirect_rejection(self):
        http = cp.HTTP()
        requests = []

        def open_request(request, **_kwargs):
            requests.append(request)
            return Response(b"{}", "application/json")

        with patch.object(http.opener, "open", open_request):
            http.json(cp.TOKEN_URL, form={"refresh_token": "secret &+", "grant_type": "refresh_token"})
            http.json(cp.RESOURCE + "/models", token="access-secret")
        self.assertEqual(["secret &+"], parse_qs(requests[0].data.decode())["refresh_token"])
        self.assertNotIn("secret", requests[0].full_url)
        self.assertEqual("application/x-www-form-urlencoded", requests[0].get_header("Content-type"))
        self.assertEqual("Bearer access-secret", requests[1].get_header("Authorization"))
        self.assertIsNone(cp.NoRedirect().redirect_request(requests[1], None, 302, "", {}, "https://evil.invalid"))
        self.fails("endpoint", http.open, "https://evil.invalid", token="secret")
        self.fails("endpoint", http.open, cp.TOKEN_URL, token="secret")

    def test_http_errors_report_meaning_without_echoing_server_body(self):
        for status, code in ((401, "reauth_required"), (403, "not_eligible"),
                             (429, "usage_limit"), (503, "service_error"), (400, "http_error")):
            http = cp.HTTP()
            error = HTTPError(cp.TOKEN_URL, status, "secret", {}, io.BytesIO(b'{"error":{"message":"refresh-secret"}}'))
            with patch.object(http.opener, "open", side_effect=error):
                result = self.fails(code, http.json, cp.TOKEN_URL, form={"code": "code-secret"})
            self.assertNotIn("secret", str(result))
            self.assertEqual(status, result.details["http_status"])
            self.assertEqual("error", result.details["response_shape"])

    def test_admission_detail_and_safe_request_id_are_reported(self):
        http = cp.HTTP()
        error = HTTPError(cp.RESOURCE + "/responses", 403, "secret", {"x-request-id": "req_fixture"},
                          io.BytesIO(b'{"detail":"access-secret"}'))
        with patch.object(http.opener, "open", side_effect=error):
            result = self.fails("not_eligible", http.open, cp.RESOURCE + "/responses", body={})
        self.assertEqual({"http_status": 403, "response_shape": "detail", "request_id": "req_fixture"}, result.details)

    def completion_request(self, **body_fields):
        body = {"model": cp.MODEL, "instructions": "Replace only <CURSOR>.",
                "input": [{"role": "user", "content": "history\nreturn <CURSOR>\n"}],
                "reasoning": {"effort": "none"}, "store": False, "stream": True}
        body.update(body_fields)
        return {"body": body, "max_answer_chars": 8192}

    def test_completion_stdin_schema_and_selected_catalog_model(self):
        self.saved_session()
        request = self.completion_request(model="another", reasoning={"effort": "low"})
        request["body"]["input"][0]["content"] = "å\nprivate buffer <CURSOR>"
        wire = json.dumps(request, ensure_ascii=False).encode("utf-8")
        parsed = cp.read_completion_request(io.BytesIO(wire))
        cp.complete(self.store, self.http, parsed)
        catalog, inference = self.http.calls
        self.assertEqual(cp.RESOURCE + "/models", catalog[0])
        self.assertEqual("access-secret", catalog[1]["token"])
        self.assertEqual(catalog[1]["token"], inference[1]["token"])
        self.assertEqual(cp.RESOURCE + "/responses", inference[0])
        self.assertEqual(request["body"], inference[1]["body"])
        self.assertEqual(["delta", "completed"], [e["event"] for e in self.events])
        self.assertNotIn("private buffer", json.dumps(self.events))
        self.assertNotIn("secret", json.dumps(self.events))
        self.assertNotIn("fixture@example", json.dumps(self.events))

    def test_completion_requires_auth_and_grant_without_browser(self):
        request = self.completion_request()
        self.fails("login_required", cp.complete, self.store, self.http, request)
        self.saved_session()
        self.record["session"]["scopes"] = ["openid"]
        self.store.write(self.record)
        self.fails("missing_scope", cp.complete, self.store, self.http, request)
        self.assertEqual([], self.http.calls)
        self.assertEqual([], self.events)

    def test_catalog_cache_survives_separate_completion_processes(self):
        self.saved_session()
        session_bytes = self.store.path.read_bytes()
        harness = (
            "import importlib.util, io, sys\n"
            "spec = importlib.util.spec_from_file_location('helper', sys.argv.pop(1))\n"
            "cp = importlib.util.module_from_spec(spec); spec.loader.exec_module(cp)\n"
            "warm = sys.argv.pop(1) == 'warm'\n"
            "def catalog(self, url, **kw):\n"
            "    assert not warm, 'warm helper must not fetch the catalog'\n"
            "    assert url == cp.RESOURCE + '/models'\n"
            "    return {'models': [{'slug': cp.MODEL, 'visibility': 'list'}]}\n"
            "def stream(self, url, **kw):\n"
            "    assert url == cp.RESOURCE + '/responses'\n"
            "    response = io.BytesIO(b'data: {\"type\":\"response.completed\","
            "\"response\":{\"status\":\"completed\"}}\\n\\n')\n"
            "    response.headers = {'Content-Type': 'text/event-stream'}\n"
            "    return response\n"
            "cp.HTTP.json = catalog; cp.HTTP.open = stream\n"
            "sys.exit(cp.main())\n")
        for phase, hit in (("cold", 0), ("warm", 1)):
            result = subprocess.run(
                [sys.executable, "-I", "-B", "-c", harness, str(HELPER), phase,
                 "complete", "--state-directory", str(self.store.directory)],
                input=json.dumps(self.completion_request()), text=True,
                capture_output=True, timeout=5)
            self.assertEqual(0, result.returncode, result.stdout + result.stderr)
            event = json.loads(result.stdout)
            self.assertEqual("completed", event["event"])
            self.assertEqual(hit, event["metrics"]["catalog_cache_hit"])
            self.assertEqual("", result.stderr)
        self.assertEqual(session_bytes, self.store.path.read_bytes())
        for file in (self.store.catalog_path, self.store.directory / "models.lock"):
            self.assertEqual(0o600, stat.S_IMODE(file.stat().st_mode))
        cache = self.store.catalog_path.read_text()
        for secret in ("access-secret", "refresh-secret", "account-1", "issued-client",
                       "nonce-1", "fixture@example", self.record["session"]["id_token"]):
            self.assertNotIn(secret, cache)

    def test_catalog_cache_expires_at_five_minutes(self):
        self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        original = self.store.catalog_path.read_text()
        stamp = json.loads(original)["fetched_at"]
        for elapsed, hit in ((0, 1), (cp.CATALOG_TTL - 0.001, 1), (cp.CATALOG_TTL, 0)):
            with self.subTest(elapsed=elapsed):
                self.store.catalog_path.write_text(original)
                self.http.calls.clear()
                with patch.object(cp.time, "time", return_value=stamp + elapsed):
                    cp.complete(self.store, self.http, self.completion_request())
                self.assertEqual(hit, self.events[-1]["metrics"]["catalog_cache_hit"])
                self.assertEqual(1 - hit, sum(url.endswith("/models") for url, _ in self.http.calls))

    def test_catalog_cache_corrupt_future_or_mismatched_data_is_refetched(self):
        self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        cache = json.loads(self.store.catalog_path.read_text())
        cases = [b"invalid json", b"\xff", b"x" * (cp.MAX_JSON + 1), b"[]", b"null",
                 b"[" * 2000 + b"]" * 2000]
        for changes in ({"version": True}, {"version": 2}, {"binding": "another-account"},
                        {"fetched_at": time.time() + 60}, {"fetched_at": float("nan")},
                        {"fetched_at": float("inf")}, {"fetched_at": 10**400},
                        {"fetched_at": True}, {"fetched_at": "now"},
                        {"models": {}}, {"models": [{"slug": cp.MODEL}]},
                        {"models": [{"slug": cp.MODEL, "display_name": "bad\nname"}]},
                        {"models": [{"slug": 1, "display_name": "name"}]},
                        {"models": [*cache["models"], None]}):
            cases.append(json.dumps({**cache, **changes}).encode())
        for data in cases:
            with self.subTest(data=data[:120]):
                self.store.catalog_path.write_bytes(data)
                self.http.calls.clear()
                cp.complete(self.store, self.http, self.completion_request())
                self.assertEqual(0, self.events[-1]["metrics"]["catalog_cache_hit"])
                self.assertEqual([cp.RESOURCE + "/models", cp.RESOURCE + "/responses"],
                                 [url for url, _ in self.http.calls])

    def test_catalog_cache_keeps_private_file_and_atomic_write_guards(self):
        session = self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        original = self.store.catalog_path.read_bytes()
        with patch.object(cp.os, "replace", side_effect=OSError("fixture")):
            with self.store.locked(catalog=True), self.assertRaises(OSError):
                self.store.write_catalog(cp.catalog_binding(session), [])
        self.assertEqual(original, self.store.catalog_path.read_bytes())
        self.assertEqual([], list(self.store.directory.glob(".models-*")))
        self.store.catalog_path.chmod(0o644)
        self.fails("storage_permissions", cp.complete, self.store, self.http, self.completion_request())
        self.store.catalog_path.unlink()
        target = Path(self.tmp.name) / "unrelated"
        target.write_text("preserve this")
        self.store.catalog_path.symlink_to(target)
        with self.assertRaises(OSError):
            cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual("preserve this", target.read_text())

    def test_catalog_cache_is_bound_to_identity_registration_and_grant(self):
        session = self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        cache = self.store.catalog_path.read_bytes()
        for changes in ({"subject": "different-account-same-email"},
                        {"client_id": "different-workspace-client"}, {"nonce": "reauthorized"},
                        {"scopes": [*session["scopes"], "different-grant"]}):
            with self.subTest(changes=changes):
                current = {**session, **changes}
                self.store.write({**self.record, "client_id": current["client_id"], "session": current})
                self.store.catalog_path.write_bytes(cache)
                self.http.calls.clear()
                cp.complete(self.store, self.http, self.completion_request())
                self.assertEqual(0, self.events[-1]["metrics"]["catalog_cache_hit"])
                self.assertEqual(cp.RESOURCE + "/models", self.http.calls[0][0])

    def test_catalog_cache_reauthorization_invalidates_same_account(self):
        self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        before = json.loads(self.store.catalog_path.read_text())["binding"]
        self.run_login()
        self.assertNotEqual(before, cp.catalog_binding(self.store.read()["session"]))
        self.http.calls.clear()
        cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual(0, self.events[-1]["metrics"]["catalog_cache_hit"])
        self.assertEqual(cp.RESOURCE + "/models", self.http.calls[0][0])

    def test_catalog_cache_cannot_bypass_missing_or_revoked_grants(self):
        session = self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        cases = [("missing_scope", {**session, "scopes": []}),
                 ("missing_scope", {**session, "scopes": cp.SCOPES}),
                 ("reauth_required", {**session, "renewal_disabled": True}),
                 ("storage_invalid", {**session, "access_token": None}),
                 ("storage_invalid", {**session, "expires_at": float("nan")}),
                 ("login_required", None)]
        for code, current in cases:
            with self.subTest(code=code, session_present=current is not None):
                self.store.write({**self.record, "session": current})
                self.http.calls.clear()
                self.fails(code, cp.complete, self.store, self.http, self.completion_request())
                self.assertEqual([], self.http.calls)

    def test_catalog_fetch_and_inference_do_not_hold_storage_locks(self):
        self.saved_session()
        catalog, inference = self.http.json, self.http.open

        def unlocked(function, *args, **kwargs):
            with self.store.locked(), self.store.locked(catalog=True):
                return function(*args, **kwargs)

        with patch.object(self.http, "json", side_effect=lambda *a, **kw: unlocked(catalog, *a, **kw)), \
                patch.object(self.http, "open", side_effect=lambda *a, **kw: unlocked(inference, *a, **kw)):
            cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual("completed", self.events[-1]["event"])

    def test_catalog_write_after_concurrent_refresh_preserves_rotated_session(self):
        session = self.saved_session()
        other_store, other_http = cp.Store(self.store.directory), FakeHTTP(self)
        other_http.reply = {"access_token": "new-access", "refresh_token": "rotated-refresh",
                            "expires_in": 3600, "token_type": "Bearer"}
        original_json = self.http.json
        rotated = []

        def refresh_during_catalog(url, **kwargs):
            with other_store.locked():
                record = other_store.read()
                other_store.write({**record, "session": {**session, "expires_at": time.time() - 5}})
            cp.access_session(other_store, other_http)
            rotated.append(other_store.path.read_bytes())
            return original_json(url, **kwargs)

        with patch.object(self.http, "json", side_effect=refresh_during_catalog):
            cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual(rotated[0], self.store.path.read_bytes())
        self.assertEqual("rotated-refresh", self.store.read()["session"]["refresh_token"])
        self.http.calls.clear()
        cp.complete(other_store, self.http, self.completion_request())
        self.assertEqual(1, self.events[-1]["metrics"]["catalog_cache_hit"])
        self.assertEqual("new-access", self.http.calls[0][1]["token"])

    def test_catalog_changed_account_or_grant_during_fetch_is_not_published(self):
        session = self.saved_session()
        original_json = self.http.json
        for changes in ({"subject": "another-account"}, {"nonce": "new-login"},
                        {"scopes": ["openid"]}, {"renewal_disabled": True}):
            with self.subTest(changes=changes):
                self.store.write({**self.record, "session": session})
                self.http.calls.clear()

                def change_account(url, **kwargs):
                    with self.store.locked():
                        self.store.write({**self.record, "session": {**session, **changes}})
                    return original_json(url, **kwargs)

                with patch.object(self.http, "json", side_effect=change_account):
                    self.fails("session_changed", cp.complete, self.store, self.http, self.completion_request())
                self.assertFalse(self.store.catalog_path.exists())
                self.assertEqual([cp.RESOURCE + "/models"], [url for url, _ in self.http.calls])

    def test_catalog_missing_cached_model_gets_one_fresh_lookup(self):
        self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        cache = self.store.catalog_path.read_bytes()
        for available in (True, False):
            with self.subTest(available=available):
                self.store.catalog_path.write_bytes(cache)
                self.http.catalog = {"models": [{"slug": "new-model", "visibility": "list"}] if available else []}
                self.http.calls.clear()
                request = self.completion_request(model="new-model")
                if available:
                    cp.complete(self.store, self.http, request)
                    self.assertEqual(0, self.events[-1]["metrics"]["catalog_cache_hit"])
                    self.assertEqual("new-model", self.http.calls[-1][1]["body"]["model"])
                else:
                    self.fails("model_unavailable", cp.complete, self.store, self.http, request)
                self.assertEqual(1, sum(url.endswith("/models") for url, _ in self.http.calls))
                self.assertEqual(int(available), sum(url.endswith("/responses") for url, _ in self.http.calls))

    def test_diagnostic_always_refreshes_and_updates_completion_cache(self):
        self.saved_session()
        cp.complete(self.store, self.http, self.completion_request())
        self.http.calls.clear()
        self.http.catalog["models"] = [{"slug": cp.MODEL, "display_name": "Updated", "visibility": "list"}]
        cp.diagnostic(self.store, self.http)
        self.assertEqual(cp.RESOURCE + "/models", self.http.calls[0][0])
        models = next(e["models"] for e in self.events if e["event"] == "models")
        self.assertEqual([{"slug": cp.MODEL, "display_name": "Updated"}], models)
        self.http.calls.clear()
        cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual(1, self.events[-1]["metrics"]["catalog_cache_hit"])
        self.assertEqual([cp.RESOURCE + "/responses"], [url for url, _ in self.http.calls])

    def test_failed_catalog_refresh_never_caches_errors_or_reuses_old_data(self):
        self.saved_session()
        for failure in (cp.api_failure(401), cp.api_failure(503), cp.Failure("network", "Failed."),
                        cp.Failure("response_format", "Invalid JSON.")):
            with self.subTest(code=failure.code):
                cp.complete(self.store, self.http, self.completion_request())
                self.http.calls.clear()
                with patch.object(self.http, "json", side_effect=failure):
                    self.fails(failure.code, cp.complete, self.store, self.http,
                               self.completion_request(model="missing"))
                self.assertFalse(self.store.catalog_path.exists())
                self.assertEqual([], self.http.calls)
        for catalog in ({"data": [{"id": cp.MODEL}]}, {"models": [None]},
                        {"models": [{"slug": cp.MODEL, "visibility": "list"}, None]},
                        {"models": [{"visibility": "list"}]}):
            with self.subTest(catalog=catalog):
                self.http.catalog = catalog
                self.fails("catalog", cp.complete, self.store, self.http, self.completion_request())
                self.assertFalse(self.store.catalog_path.exists())

    def test_rejected_cached_model_invalidates_without_replaying_even_after_text(self):
        self.saved_session()
        for after_text in (False, True):
            with self.subTest(after_text=after_text):
                cp.complete(self.store, self.http, self.completion_request())
                self.events.clear()
                self.http.calls.clear()
                error = cp.api_failure(404, {"error": {"code": "model_not_found"}})
                response = Response(frame(delta("partial")) + frame({
                    "type": "response.failed", "response": {"error": {"code": "model_not_found"}}}))
                with patch.object(self.http, "open", **({"return_value": response} if after_text
                                                        else {"side_effect": error})) as opener:
                    self.fails("model_unavailable", cp.complete, self.store, self.http, self.completion_request())
                self.assertEqual(1, opener.call_count)
                self.assertFalse(self.store.catalog_path.exists())
                self.assertFalse(any(e["event"] == "completed" for e in self.events))
                self.assertEqual([], self.http.calls)  # No catalog fetch or retry during inference failure.
                if after_text:
                    self.assertTrue(response.closed)
                    self.assertEqual([{"event": "delta", "text": "partial"}], self.events)
                else:
                    response.close()
                cp.complete(self.store, self.http, self.completion_request())
                self.assertEqual(0, self.events[-1]["metrics"]["catalog_cache_hit"])

    def test_rejected_authorization_invalidates_matching_catalog(self):
        self.saved_session()
        for status, payload in ((401, {}), (403, {}), (400, {"error": {"code": "chatpass_v2_scope_not_authorized"}})):
            cp.complete(self.store, self.http, self.completion_request())
            failure = cp.api_failure(status, payload)
            with patch.object(self.http, "open", side_effect=failure):
                self.fails(failure.code, cp.complete, self.store, self.http, self.completion_request())
            self.assertFalse(self.store.catalog_path.exists())

    def test_cancelled_catalog_http_closes_and_does_not_write_cache(self):
        self.saved_session()
        before = self.store.path.read_bytes()
        response = Response(b"", "application/json")
        http = cp.HTTP()
        with patch.object(http, "open", return_value=response), \
                patch.object(response, "read", side_effect=cp.Failure("cancelled", "Cancelled.")):
            self.fails("cancelled", cp.complete, self.store, http, self.completion_request())
        self.assertTrue(response.closed)
        self.assertFalse(self.store.catalog_path.exists())
        self.assertEqual(before, self.store.path.read_bytes())
        self.assertEqual([], self.events)
        with self.store.locked(), self.store.locked(catalog=True):
            pass

    def test_cancelled_catalog_write_cleans_temporary_and_releases_locks(self):
        self.saved_session()
        before = self.store.path.read_bytes()
        with patch.object(cp.os, "fsync", side_effect=cp.Failure("cancelled", "Cancelled.")):
            self.fails("cancelled", cp.complete, self.store, self.http, self.completion_request())
        self.assertFalse(self.store.catalog_path.exists())
        self.assertEqual([], list(self.store.directory.glob(".models-*")))
        self.assertEqual(before, self.store.path.read_bytes())
        self.assertEqual([cp.RESOURCE + "/models"], [url for url, _ in self.http.calls])
        with self.store.locked(), self.store.locked(catalog=True):
            pass

    def test_completion_metrics_report_timings_and_allowlisted_usage_only(self):
        self.saved_session()
        self.http.stream = frame(delta("answer")) + frame({
            "type": "response.completed", "response": {
                "status": "completed", "private": "access-secret",
                "usage": {"input_tokens": 2048, "output_tokens": 7,
                          "input_tokens_details": {"cached_tokens": 1536,
                                                   "cache_write_tokens": 128,
                                                   "private": "refresh-secret"},
                          "output_tokens_details": {"reasoning_tokens": 0},
                          "private": "private source code"}}})
        cp.complete(self.store, self.http, self.completion_request())
        metrics = self.events[-1]["metrics"]
        for key in ("auth_ms", "catalog_ms", "headers_ms", "first_event_ms",
                    "first_text_ms", "stream_ms", "helper_total_ms"):
            self.assertIs(type(metrics[key]), int)
            self.assertGreaterEqual(metrics[key], 0)
        self.assertEqual(1536, metrics["cached_tokens"])
        self.assertEqual(128, metrics["cache_write_tokens"])
        self.assertEqual(2048, metrics["input_tokens"])
        self.assertEqual(7, metrics["output_tokens"])
        self.assertEqual(0, metrics["reasoning_tokens"])
        for secret in ("access-secret", "refresh-secret", "private source code"):
            self.assertNotIn(secret, json.dumps(metrics))

    def test_completion_missing_or_invalid_usage_is_unknown_not_zero(self):
        self.saved_session()
        for usage in (None, {}, {"input_tokens": True, "output_tokens": -1,
                                 "input_tokens_details": {"cached_tokens": "secret"},
                                 "output_tokens_details": []}):
            with self.subTest(usage=usage):
                self.http.stream = frame({"type": "response.completed", "response": {
                    "status": "completed", "usage": usage}})
                cp.complete(self.store, self.http, self.completion_request())
                metrics = self.events[-1]["metrics"]
                for key in ("input_tokens", "cached_tokens", "output_tokens", "reasoning_tokens",
                            "first_text_ms"):
                    self.assertNotIn(key, metrics)

    def test_completion_checks_exact_unsanitized_model_without_fallback(self):
        self.saved_session()
        for catalog in ({"models": []},
                        {"data": [{"id": cp.MODEL}]},
                        {"models": [{"slug": cp.MODEL, "visibility": "hide"}]},
                        {"models": [{"slug": cp.MODEL + "\x00", "visibility": "list"}]}):
            with self.subTest(catalog=catalog):
                self.http.calls.clear()
                self.http.catalog = catalog
                code = "catalog" if "data" in catalog else "model_unavailable"
                self.fails(code, cp.complete, self.store, self.http, self.completion_request())
                self.assertEqual(1, len(self.http.calls))
        self.assertEqual([], self.events)

    def test_completion_invalid_input_is_bounded_and_not_echoed(self):
        for data in (b"", b"secret", b"{}", b"[]", b"\xff",
                     json.dumps(self.completion_request()).encode() + b"secret"):
            with self.subTest(data=data):
                if data in (b"{}", b"[]"):
                    function, argument = cp.completion_body, json.loads(data)
                else:
                    function, argument = cp.read_completion_request, io.BytesIO(data)
                error = self.fails("input_format", function, argument)
                self.assertNotIn("secret", str(error))
        self.fails("input_size", cp.read_completion_request,
                   io.BytesIO(b"x" * (cp.MAX_JSON + 1)))

    def test_completion_rejects_unsupported_fields_before_any_http(self):
        requests = [
            self.completion_request(**{key: value}) for key, value in (
                ("messages", []), ("temperature", 0), ("max_tokens", 256),
                ("max_output_tokens", 256), ("previous_response_id", "secret"),
                ("tools", []), ("endpoint", "https://untrusted.invalid"),
                ("store", True), ("stream", False), ("model", ""),
                ("model", "unsafe\nsecret"), ("instructions", None),
                ("reasoning", {"effort": "invalid"}),
                ("reasoning", {"effort": "none", "summary": "auto"}),
                ("input", "raw"), ("input", []),
                ("input", [{"role": "system", "content": "secret"}]),
                ("input", [{"role": "user", "content": ["secret"]}]))]
        for limit in (True, 0, -1, 65537, 1.5, "8192"):
            request = self.completion_request()
            request["max_answer_chars"] = limit
            requests.append(request)
        request = self.completion_request()
        request["api_key"] = "secret"
        requests.append(request)
        for request in requests:
            with self.subTest(request=request):
                error = self.fails("input_format", cp.complete, self.store, self.http, request)
                self.assertNotIn("secret", str(error))
        self.assertEqual([], self.http.calls)
        self.assertEqual([], self.events)

    def test_completion_empty_answer_and_ignored_events_are_valid(self):
        self.saved_session()
        self.http.stream = (frame({"type": "response.reasoning_text.delta", "delta": "secret"})
                            + frame({"type": "response.function_call_arguments.delta", "delta": "tool"})
                            + frame({"type": "response.output_text.done", "text": "snapshot"})
                            + frame(COMPLETED) + frame(delta("late"))
                            + frame(COMPLETED))
        cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual(["completed"], [event["event"] for event in self.events])
        self.assertEqual("Verified response.completed.", self.events[0]["message"])
        self.assertNotIn("first_text_ms", self.events[0]["metrics"])

    def test_completion_no_content_type_requires_valid_success_event(self):
        self.saved_session()
        self.http.content_type = None
        cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual("completed", self.events[-1]["event"])
        for stream in (b"{}", b"data: [DONE]\n\n", frame(delta("partial")),
                       frame(COMPLETED).rstrip(b"\n")):
            with self.subTest(stream=stream):
                self.events.clear()
                self.http.stream = stream
                self.fails("early_eof", cp.complete, self.store, self.http, self.completion_request())
                self.assertFalse(any(e["event"] == "completed" for e in self.events))

    def test_completion_after_text_failure_closes_http_and_never_replays(self):
        self.saved_session()
        cases = [
            ("usage_limit", {"type": "response.failed", "response": {"error": {"code": "usage_limit_reached", "message": "secret"}}}),
            ("subscription_sharing_usage_unavailable", {"type": "error", "code": "subscription_sharing_usage_unavailable"}),
            ("subscription_sharing_usage_limit_exceeded", {"type": "response.failed", "response": {"error": {"code": "subscription_sharing_usage_limit_exceeded"}}}),
            ("incomplete", {"type": "response.incomplete"}),
            ("stream_format", {"type": "response.completed", "response": {"status": "in_progress"}}),
            ("stream_format", {"type": "response.output_text.delta", "delta": None})]
        for code, terminal in cases:
            with self.subTest(code=code):
                self.events.clear()
                response = Response(frame(delta("partial")) + frame(terminal) + frame(COMPLETED))
                with patch.object(self.http, "open", return_value=response) as opener:
                    error = self.fails(code, cp.complete, self.store, self.http, self.completion_request())
                self.assertTrue(response.closed)
                self.assertEqual(1, opener.call_count)
                self.assertNotIn("secret", str(error))
                self.assertEqual([{"event": "delta", "text": "partial"}], self.events)

    def test_completion_output_guard_fails_after_partial_not_success(self):
        self.saved_session()
        request = self.completion_request()
        request["max_answer_chars"] = 3
        response = Response(frame(delta("å")) + frame(delta("long")) + frame(COMPLETED))
        with patch.object(self.http, "open", return_value=response):
            self.fails("answer_size", cp.complete, self.store, self.http, request)
        self.assertTrue(response.closed)
        self.assertEqual([{"event": "delta", "text": "å"}], self.events)
        self.events.clear()
        self.http.stream = frame(delta("åbc")) + frame(COMPLETED)
        cp.complete(self.store, self.http, request)
        self.assertEqual("completed", self.events[-1]["event"])

    def test_completion_refresh_is_serialized_and_busy_never_queues(self):
        self.saved_session(expired=True)
        with self.store.locked():
            self.fails("busy", cp.complete, self.store, self.http, self.completion_request())
        self.assertEqual([], self.http.calls)
        self.assertEqual([], self.events)
        self.http.reply = {"access_token": "rotated-access", "refresh_token": "rotated-refresh",
                           "expires_in": 3600, "token_type": "Bearer"}
        cp.complete(self.store, self.http, self.completion_request())
        self.assertEqual(cp.TOKEN_URL, self.http.calls[0][0])
        self.assertEqual("rotated-access", self.http.calls[1][1]["token"])
        self.assertEqual("rotated-access", self.http.calls[2][1]["token"])
        self.assertNotIn("secret", json.dumps(self.events))

    def test_completion_cli_reads_stdin_eof_and_redacts_invalid_requests(self):
        for source, code in ((json.dumps(self.completion_request()), "login_required"),
                             ("source-code-secret\n", "input_format")):
            result = subprocess.run(
                [sys.executable, "-I", str(HELPER), "complete",
                 "--state-directory", str(self.store.directory), "--timeout", "3"],
                input=source, text=True, capture_output=True, timeout=5)
            self.assertEqual(1, result.returncode)
            self.assertEqual(code, json.loads(result.stdout)["code"])
            self.assertNotIn("secret", result.stdout)
            self.assertEqual("", result.stderr)

    def test_completion_cli_cancel_closes_streaming_http_connection(self):
        self.saved_session()
        listener = socket.socket()
        listener.bind(("127.0.0.1", 0))
        listener.listen(1)
        listener.settimeout(5)
        self.addCleanup(listener.close)
        closed = threading.Event()
        server_errors = []

        def serve():
            try:
                with listener.accept()[0] as peer:
                    peer.settimeout(5)
                    request = b""
                    while b"\r\n\r\n" not in request:
                        request += peer.recv(4096)
                    peer.sendall(b"HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                 b"Connection: close\r\n\r\n" + frame(delta("partial")))
                    if peer.recv(1) == b"":
                        closed.set()
            except Exception as error:
                server_errors.append(error)

        worker = threading.Thread(target=serve, daemon=True)
        worker.start()
        harness = (
            "import importlib.util, sys, urllib.request\n"
            "spec = importlib.util.spec_from_file_location('helper', sys.argv.pop(1))\n"
            "cp = importlib.util.module_from_spec(spec); spec.loader.exec_module(cp)\n"
            "def catalog(self, url, **kw):\n"
            "    assert url == cp.RESOURCE + '/models'\n"
            "    return {'models':[{'slug': cp.MODEL, 'visibility':'list'}]}\n"
            "def stream(self, url, **kw):\n"
            "    assert url == cp.RESOURCE + '/responses'\n"
            "    return urllib.request.urlopen('http://127.0.0.1:%d', timeout=5)\n"
            "cp.HTTP.json = catalog; cp.HTTP.open = stream\n"
            "sys.exit(cp.main())\n" % listener.getsockname()[1])
        process = subprocess.Popen(
            [sys.executable, "-I", "-B", "-u", "-c", harness, str(HELPER), "complete",
             "--state-directory", str(self.store.directory), "--timeout", "10"],
            text=True, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        try:
            process.stdin.write(json.dumps(self.completion_request()))
            process.stdin.close()
            process.stdin = None
            self.assertEqual({"event": "delta", "text": "partial"},
                             json.loads(process.stdout.readline()))
            process.terminate()
            output, errors = process.communicate(timeout=5)
            self.assertEqual("cancelled", json.loads(output)["code"])
            self.assertNotIn("secret", output)
            self.assertEqual("", errors)
            worker.join(5)
            self.assertEqual([], server_errors)
            self.assertTrue(closed.is_set())
            with self.store.locked():
                pass
        finally:
            if process.poll() is None:
                process.kill()
                process.communicate()
            listener.close()
            worker.join(5)

    def test_cli_no_login_is_safe_and_has_no_traceback(self):
        result = subprocess.run([sys.executable, "-I", str(HELPER), "diagnose",
                                 "--state-directory", str(self.store.directory)],
                                text=True, capture_output=True, timeout=5)
        self.assertEqual(1, result.returncode)
        self.assertEqual("login_required", json.loads(result.stdout)["code"])
        self.assertEqual("", result.stderr)

    def test_cli_cancel_closes_listener_and_releases_lock(self):
        process = subprocess.Popen([sys.executable, "-I", "-u", str(HELPER), "login",
                                    "--state-directory", str(self.store.directory), "--timeout", "10"],
                                   text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        try:
            event = json.loads(process.stdout.readline())
            self.assertEqual("browser", event["event"])
            location = urlsplit(event["url"])
            process.terminate()
            output, errors = process.communicate(timeout=5)
            self.assertEqual("cancelled", json.loads(output)["code"])
            self.assertEqual("", errors)
            with self.assertRaises(OSError):
                socket.create_connection((location.hostname, location.port), timeout=1)
            with self.store.locked():
                pass
        finally:
            if process.poll() is None:
                process.kill()
                process.communicate()


if __name__ == "__main__":
    unittest.main()
