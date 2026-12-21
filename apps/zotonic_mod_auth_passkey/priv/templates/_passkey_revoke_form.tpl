{% if target and m.auth_passkey.can_revoke[target] %}
    <p>{_ Account _} <strong>{{ m.rsc[target].title|escape }}</strong> (#{{ target }})
        {% if m.identity[target].username as username %} · {{ username|escape }}{% endif %}
    </p>
    <p class="alert alert-warning">{_ This permanently revokes all passkeys for this account, signs the user out on every device and cancels outstanding password reset links. This can lock the user out if they have no working password. Their password and two-factor settings remain unchanged. _}</p>
    <form id="passkey-recovery" {% if in_dialog %}data-dialog{% endif %} class="well" data-user="{{ target }}" data-api="{% url passkey_api %}" method="post" action="{% url passkey_api %}">
        <div class="form-group">
            <label for="recovery-password">{_ Your administrator password _}</label>
            <input type="password" class="form-control" id="recovery-password" autocomplete="current-password" required>
        </div>
        {% if m.auth2fa.is_totp_enabled %}
            <div class="form-group">
                <label for="recovery-code">{_ Your two-factor passcode _}</label>
                <input class="form-control" id="recovery-code" inputmode="numeric" autocomplete="one-time-code" required>
            </div>
        {% endif %}
        <div class="checkbox">
            <label><input id="recovery-confirm" type="checkbox" required> {_ Revoke all passkeys and sign this user out _}</label>
        </div>
        <p id="recovery-error" role="alert" class="text-danger"
           data-reauthenticate="{_ Check your administrator password and two-factor passcode. _}"
           data-ratelimit="{_ Too many attempts. Please try again later. _}"
           data-failed="{_ Could not revoke passkeys. Check your permissions and try again. _}"></p>
        {% if in_dialog %}
            {% button type="button" class="btn btn-default" text=_"Cancel" action={dialog_close} %}
        {% endif %}
        <button class="btn btn-danger" type="submit">{_ Revoke all passkeys _}</button>
    </form>
    <p id="recovery-done" class="alert alert-success" role="status" hidden>{_ All passkeys have been revoked and the user has been signed out. _}</p>
{% else %}
    <p>{_ No passkeys are available for you to revoke. _}</p>
{% endif %}
