# Zotonic passkey integration review

This source review covers the Zotonic HTTP, session, identity, database and
template boundaries. It assumes trusted Erlang modules, an uncompromised
HTTPS origin and correct verification by the pinned WebAuthn library.
It does not certify authenticators or independently audit the cryptography.

## Controls checked

- The sensitive POST endpoint requires JSON, an exact HTTPS request origin,
  a configured origin and a custom header. It limits body size, JSON depth,
  duplicate keys, collection sizes and binary fields. Login errors hide
  credential lookup and signature failure details.
- The server chooses RP settings, user verification, challenge, algorithms
  and account restrictions. The verifier checks the signed origin against
  the actual request origin. Registration uses none attestation. Device
  provenance and hardware protection cannot be inferred.
- The site process binds pending operations to the authentication cookie,
  session ID, account and purpose. Taking an entry is atomic and consumes it
  before verification. A different session cannot drain the owner's entries.
  Restart loses pending operations. The state formatter redacts pending data.
- Discoverable login checks both handle and credential against the live RP.
  A password-bound assertion can omit the handle but must match the verified
  account, factors and current allow list. The TOTP substitute marker comes
  from the verifier. Login still goes through site prechecks or the previous
  password check, postchecks and the standard session issuer.
- A conditional database update rejects a revoked key or stale signature
  counter. A repeated positive count fails closed. Authenticators that keep
  zero counters rely on unique challenges and signatures for replay defense.
  Concurrent sign-ins with increasing counters may require a retry.
- Owner writes require fresh proof. Administrative bulk revocation requires
  a separate permission check, confirmation and administrator authentication.
  The public model omits key material. Labels are rendered as text.
  Account merges do not transfer the losing account's keys.

## Email signup

- Only the final verified email form offers the alternative. The signed
  form determines the method and challenge reference. Client fields cannot
  supply a target account or grant access to credential storage.
- The anonymous MQTT bridge does not carry the HTTP replay cookie. The
  separate signup purpose binds the issued challenge to the original
  Cotonic session, bridge client and email. The library checks client data,
  RP, allowed origin, attestation and user verification. The password
  identity has no hash. A failed key insert rolls back account creation.
- An existing key can authorize changes for passwordless accounts through
  a dedicated, one-use assertion. TOTP checks still apply. The verified
  mailbox remains a recovery route, so its security matters.

## Operational risks and decisions

- Keep all content on allowed origins trusted. Script injection can operate
  a session and request ceremonies. Check proxy forwarding and peer addresses,
  maintain the public suffix check for shared domains and use a single node.
  Apply edge request limits as well as the per-site admission limits.
- A password reset retains registered passkeys. If an attacker may have added
  one, explicitly revoke credentials. Owner removal alone does not terminate
  established sessions. The existing password reset controller signs the
  recovering browser in automatically. OWASP recommends a fresh login.
  Changing this affects all Zotonic password recovery clients.
- Anonymous discoverable challenges have no user to invalidate until a
  credential is presented. A retained valid key can still authenticate after
  recovery. Revocation checks the live credential at the database update.
  Session issuance and recovery are separate operations. This review does
  not establish atomicity across that boundary.
- Notification delivery depends on verified mail and the site mail queue.
  Inspect audit logs for failed enqueueing and counter anomalies. While
  disabled, the module cannot observe identity changes. Reconcile retained
  credentials before re-enabling after offline account maintenance.

## Reproduction and references

See [browser tests](test/browser/README.md) for prerequisites. Run
`bin/zotonic runtests` with both browser flags and `./rebar3 dialyzer`.
The race tests exercise real signatures, independent sessions, crossed
requests, counter updates, replay and selective invalidation. The tests
use disposable credentials and mock email enqueueing.

Review criteria include [WebAuthn registration and assertion verification](https://www.w3.org/TR/webauthn-3/#sctn-rp-operations),
[OWASP factor changes](https://cheatsheetseries.owasp.org/cheatsheets/Multifactor_Authentication_Cheat_Sheet.html)
and [OWASP recovery guidance](https://cheatsheetseries.owasp.org/cheatsheets/Forgot_Password_Cheat_Sheet.html).
