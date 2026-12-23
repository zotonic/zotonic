{# Used by the action dialog_delete_username #}
<p>{_ Are you sure you want to delete the username from _} “{{ m.rsc[id].title }}”?</p>

<p>{_ This can't be undone. The username and password will be lost forever. _}</p>
{% if m.modules.active.mod_auth_passkey %}
    <p class="text-danger">{_ Removing the username also revokes the account’s passkeys and signs the user out. _}</p>
{% endif %}

<div class="modal-footer">
    {% button class="btn btn-default" text=_"Cancel" action={dialog_close} tag="a" %}
    {% button class="btn btn-danger" text=_"Delete username" action={delete_username id=id on_success=on_success} action={dialog_close} %}
</div>
