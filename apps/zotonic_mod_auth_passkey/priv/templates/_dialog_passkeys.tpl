<div id="passkey-dialog">
    {% if m.auth_passkey.can_manage %}
        {% include "_passkey_list.tpl" in_dialog %}
        {% wire name="passkey-refresh" action={replace target="passkey-dialog" template="_dialog_passkeys.tpl"} %}
        {% javascript %}
            document.dispatchEvent(new Event("zotonic:passkey-dialog"));
        {% endjavascript %}
    {% else %}
        <p>{_ Sign in with your password to manage passkeys for your own account. _}</p>
    {% endif %}
    <div class="modal-footer">
        {% button class="btn btn-default" text=_"Close" action={dialog_close} %}
    </div>
</div>
