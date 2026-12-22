{% if not is_signup and not is_show_passcode and not m.acl.user and not q.authuser and q.logon_view != "confirm" %}
    <div data-passkey-login data-api="{% url passkey_api %}">
        <div data-passkey-setup hidden>
            <p>{_ Scan this QR code or enter the setup key in your authenticator app. _}</p>
            <img width="200" height="200" alt="{_ Two-factor authentication QR code _}">
            <p><code></code></p>
        </div>
        <label hidden>
            {_ Two-factor passcode _}
            <input class="form-control" inputmode="numeric" autocomplete="one-time-code" maxlength="32">
        </label>
        <button type="button" class="btn btn-default btn-block" data-passkey-submit>{_ Log in with a passkey _}</button>
        <p role="alert" class="text-danger"
           data-unsupported="{_ This browser does not support passkey login. _}"
           data-need_passcode="{_ Enter your two-factor passcode and use your passkey again. _}"
           data-set_passcode="{_ Enter the code from your authenticator app and use your passkey again to finish setup. _}"
           data-set_passcode_error="{_ Check the code and try again. If setup has expired, reload this page. _}"
           data-ratelimit="{_ Too many attempts. Please try again later. _}"
           data-cancelled="{_ Passkey login was cancelled or timed out. _}"
           data-failed="{_ Could not log in with this passkey. Try again or use your password. _}"></p>
    </div>
{% endif %}
