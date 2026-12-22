{% if m.acl.is_admin %}
    {% with m.admin_identity.can_manage_identities[id] as can_manage %}
    <div class="table-responsive">
        <table class="table table-striped">
            <thead>
                <tr>
                    <th>{_ Type _}</th><th>{_ Identifier _}</th><th>{_ Verified _}</th>
                    <th>{_ Modified _}</th><th>{_ Expires _}</th><th>{_ Actions _}</th>
                </tr>
            </thead>
            <tbody>
                {% for identity in m.identity[id].all|sort:[`type`, `key`] %}
                    <tr data-identity-type="{{ identity.type|escape }}">
                        <td data-label="{_ Type _}">{{ identity.type|escape }}</td>
                        <td data-label="{_ Identifier _}">
                            {% if identity.type == 'username_pw' or identity.type == 'email' or identity.type == 'mod_oauth2' %}
                                {{ identity.key|escape }}
                            {% else %}
                                <span class="text-muted">{_ hidden _}</span>
                            {% endif %}
                        </td>
                        <td data-label="{_ Verified _}">{% if identity.is_verified %}{_ Yes _}{% else %}&mdash;{% endif %}</td>
                        <td data-label="{_ Modified _}">{{ identity.modified|date:_"Y-m-d H:i" }}</td>
                        <td data-label="{_ Expires _}">{{ identity.expires|date:_"Y-m-d H:i" }}</td>
                        <td data-label="{_ Actions _}">
                            {% if can_manage %}
                                {% if id != 1 or identity.type != 'username_pw' %}
                                    {% if identity.type == 'username_pw' %}
                                        {% button class="btn btn-danger btn-xs" text=_"Delete…"
                                            action={dialog_delete_username id=id on_success={redirect dispatch="admin_edit_rsc" id=id}} %}
                                    {% elseif identity.type == 'auth2fa_totp' %}
                                        {% if m.modules.active.mod_auth2fa and m.auth2fa[id].is_allowed_reset %}
                                            {% button class="btn btn-danger btn-xs" text=_"Delete…"
                                                postback={auth2fa_remove_confirm id=id} delegate=`mod_auth2fa` %}
                                        {% endif %}
                                    {% else %}
                                        {% button class="btn btn-danger btn-xs account-delete-identity" text=_"Delete…"
                                            action={confirm is_danger text=_"Delete this identity and sign the user out?" ok=_"Delete"
                                                postback={account_delete_identity id=id idn_id=identity.id} delegate=`mod_admin_identity`} %}
                                    {% endif %}
                                {% endif %}
                                {% all include "_admin_account_identity_actions.tpl" id=id identity=identity %}
                            {% endif %}
                        </td>
                    </tr>
                {% endfor %}
            </tbody>
        </table>
    </div>
    {% endwith %}
{% endif %}
