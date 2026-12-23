{% if q.options.second_factor and not m.acl.user and not q.authuser and q.logon_view != "confirm" %}
    <div class="form-group" data-passkey-login data-api="{% url passkey_api %}"
         data-second-factor="{{ q.options.second_factor|escape }}">
        <button type="button" class="btn btn-default btn-block" data-passkey-submit>{_ Use a passkey instead of a passcode _}</button>
        <p role="alert" class="text-danger"
           data-unsupported="{_ This browser does not support passkeys. Enter your passcode instead. _}"
           data-cancelled="{_ Passkey verification was cancelled or timed out. _}"
           data-failed="{_ Could not verify this passkey. Enter your passcode or start login again. _}"></p>
    </div>
{% endif %}
