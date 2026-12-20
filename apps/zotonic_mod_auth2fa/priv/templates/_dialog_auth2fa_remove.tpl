{% if m.auth2fa[id].is_allowed_reset %}
    {% wire id=#rmcode
            type="submit"
            postback={auth2fa_remove
                id=id
                onerror=[
                    {script script="$('#passcode').select();"},
                    {show target=#error}
                ]
            }
            delegate=`mod_auth2fa`
    %}
    <form data-auth2fa-remove method="post" action="postback" id="{{ #rmcode }}">
        {% if id != m.acl.user %}
            <p>{_ Confirm your own credentials to remove two-factor authentication from this account. _}</p>
            <div class="form-group">
                <label for="{{ #password }}">{_ Your administrator password _}</label>
                <input class="form-control" type="password" id="{{ #password }}" name="password"
                       autocomplete="current-password" required>
            </div>
        {% endif %}
        {% if id == m.acl.user or m.auth2fa.is_totp_enabled %}
            <div class="form-group">
                <label for="passcode">{_ Your two-factor authentication code _}</label>
                <input class="form-control" type="text" id="passcode" name="passcode"
                       required autocomplete="one-time-code" inputmode="numeric" pattern="[0-9]+">
            </div>
        {% endif %}
        <p class="text-danger" id="{{ #error }}" style="display: none">
            {_ Could not confirm your credentials. Please try again. _}
        </p>

        <div class="modal-footer">
            {% button tag="a" class="btn btn-default" text=_"Cancel" action={dialog_close} %}
            <button type="submit" class="btn btn-primary">{_ Remove two-factor authentication _}</button>
        </div>
    </form>
{% else %}
    <p class="alert alert-info">
        {_ Only the user themselves or an admin can remove the two-factor authentication. _}
    </p>

    <div class="modal-footer">
        {% button tag="a" class="btn btn-primary" text=_"Close" action={dialog_close} %}
    </div>
{% endif %}
