# Passkey browser test

The GitHub Actions Test workflow runs both browser suites as part of the
OTP 29 test job. OTP 27 and 28.5 run the Erlang tests only. The CI job uses
Debian Chromium and Firefox ESR as the unprivileged Zotonic user. Docker
blocks Chromium's namespace sandbox, so the job uses a dedicated launcher
with sandboxing disabled for these localhost tests only. Keep the default
browser sandbox enabled when running locally.

From the Zotonic checkout, with the local HTTPS testsandbox and its test
database configured, run

```sh
./rebar3 compile
ZOTONIC_PASSKEY_BROWSER=1 bin/zotonic runtests auth_passkey_tests
```

The test needs Node.js 20 or later and Chrome or Chromium. Set `CHROME_BIN`
to the executable path if it isn't the default macOS Google Chrome binary
or `chromium` on PATH. No npm dependencies are required.

The sandbox runner recreates its test database schema. The test only runs
against HTTPS on localhost. Each scenario creates a temporary account, starts a headless
browser with a disposable profile and uses a virtual CTAP2 authenticator via
the DevTools pipe. It checks access controls, registration, replay rejection,
renaming, username-free login, the session's authentication service, the
post-login redirect, removal and rejection of the revoked credential. The
second scenario enables TOTP, registers a passkey and submits the actual
password form. It checks that the session stays anonymous until a passkey
from the account's allow list completes the second factor. An administrator
switches to the owner and back, tries to clear TOTP with an incorrect
password, retries with the correct one and checks that only the owner
session closes. The Erlang tests
check the resulting database records. No physical key is needed.

Chrome recovery scenarios use separate browser contexts for the old
session and the recovery action. A third, anonymous context signs a login
assertion before password recovery. It submits the held assertion after
recovery and checks that the session remains anonymous.
The password reset test uses a disposable
link captured from the verified address’s mocked email, races two submissions,
checks that exactly one succeeds, rejects a later replay and signs
back in with the retained passkey. The test temporarily disables the
sandbox's external password leak check and restores its previous value.

The administrative test uses the testsandbox's default local administrator
account. It drops the session cookie to exercise remember-me authentication,
opens the revocation dialog on the edit page and checks explicit confirmation
and an incorrect password before a successful retry. The owner's session and
passkey stop working while the administrator keeps the same session type.
The signup test also exercises this dialog after a direct administrator login.

For Firefox, set `ZOTONIC_PASSKEY_FIREFOX=1` and optionally `FIREFOX_BIN`.
Use both environment variables to run Chrome and Firefox together. Firefox
uses a disposable profile, an ephemeral loopback Marionette port and its
built-in WebDriver virtual authenticator. Run only on a trusted test host.
The shared scenario exercises Zotonic's actual DOM, browser JSON conversion,
registration, replay, login and revocation. Chrome also runs the second
factor and two recovery scenarios. These tests do not cover hardware keys,
cloud sync, mobile browsers or Safari.

Include `auth_passkey_signup_tests` alongside `auth_passkey_tests` to test
email signup. The harness delivers the mocked email code through the Node
process pipe. Both browsers check that passkey creation follows the name
fields and precedes the password alternative. Chrome also switches to
password and back, checking that the name fields survive. Both browsers
create a key, complete signup, log in again, rename the key with a fresh
assertion and check the last-key guard.
Chrome then checks that a reauthenticated administrator can revoke this sole
key and that the old session and credential stop working. A separate Chrome
scenario switches back to password signup and checks that no key was
stored. Both of these Chrome scenarios start with a session-bound
`#signup_url{}` containing two addresses. The database checks confirm
that only the address matching the email code becomes verified and
retains its uniqueness setting. Firefox uses the ordinary email form.
Chrome checks password signup with WebAuthn unavailable and verifies
forced TOTP signup, including the anonymous
state before enrollment and a fresh assertion with the QR setup key's code.
Firefox enables only a test soft token and allows the self-signed sandbox
certificate for WebAuthn inside its disposable profile.
