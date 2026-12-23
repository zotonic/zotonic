<section id="passkey-manager" class="row" data-api="{% url passkey_api %}">
    <div class="{% if in_dialog %}col-12 col-xs-12{% else %}col-md-7{% endif %}">
        <p>{_ A passkey lets you use your device’s screen lock or a security key to verify your identity. _}</p>
        <div class="list-group mb-3">
            {% for key in m.auth_passkey.list %}
                <div class="list-group-item" data-id="{{ key.id }}">
                    <h3 class="list-group-item-heading">{{ key.name|escape }}</h3>
                    <p>{_ Added _} {{ key.created|date:"Y-m-d" }}
                        {% if key.last_used %} · {_ Last used _} {{ key.last_used|date:"Y-m-d" }}{% endif %}
                    </p>
                    <button class="btn btn-default" type="button" data-action="rename">{_ Rename _}</button>
                    <button class="btn btn-danger" type="button" data-action="remove">{_ Remove _}</button>
                </div>
            {% empty %}
                <p class="text-muted">{_ You have no passkeys yet. _}</p>
            {% endfor %}
        </div>
        <button id="passkey-add" type="button" class="btn btn-primary mb-3" data-action="add" disabled>{_ Add a passkey _}</button>
        <p id="passkey-unsupported" class="help-block">{_ Adding passkeys requires a compatible browser and a secure connection. _}</p>
        <noscript>{_ Enable JavaScript to manage passkeys. _}</noscript>
    </div>
    <div class="{% if in_dialog %}col-12 col-xs-12{% else %}col-md-5{% endif %}">
        <form id="passkey-form" class="well" hidden method="post" action="{% url passkey_api %}">
            <h2 class="h4" id="passkey-title"></h2>
            <p id="passkey-warning" hidden>{_ Removing this passkey prevents its use here. You may also need to delete it from your device or password manager. _}</p>
            <div class="form-group">
                <label for="passkey-name">{_ Passkey name _}</label>
                <input class="form-control" id="passkey-name" type="text" maxlength="128" required autocomplete="off">
            </div>
            {% if m.auth_passkey.passwordless %}
                <p>{_ Confirm this change with an existing passkey. _}</p>
            {% else %}
                <p>{_ Confirm this change with your current password. _}</p>
                <input hidden autocomplete="username" value="{{ m.identity[m.acl.user].username|escape }}">
                <div class="form-group">
                    <label for="passkey-password">{_ Current password _}</label>
                    <input class="form-control" id="passkey-password" type="password" required autocomplete="current-password">
                </div>
            {% endif %}
            {% if m.auth2fa.is_totp_enabled %}
                <div class="form-group">
                    <label for="passkey-code">{_ Two-factor passcode _}</label>
                    <input class="form-control" id="passkey-code" inputmode="numeric" autocomplete="one-time-code" required>
                </div>
            {% endif %}
            <p role="alert" class="text-danger" id="passkey-error"
               data-reauthenticate="{_ Check your password and two-factor passcode. _}"
               data-required_method="{_ Restore a working password before removing your last passkey. _}"
               data-ratelimit="{_ Too many attempts. Please try again later. _}"
               data-limit="{_ You have reached the passkey limit. _}"
               data-duplicate_credential="{_ This passkey is already registered. _}"
               data-invalid_name="{_ Enter a name of at most 128 UTF-8 bytes. _}"
               data-invalid_challenge="{_ Registration expired. Please start again. _}"
               data-cancelled="{_ Registration was cancelled or timed out. _}"
               data-failed="{_ Could not update your passkeys. Please try signing in again. _}"></p>
            <button type="submit" class="btn btn-primary">{_ Confirm _}</button>
            <button type="button" class="btn btn-default" id="passkey-cancel">{_ Cancel _}</button>
        </form>
    </div>
</section>
