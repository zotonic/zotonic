{% include "_passkey_revoke_form.tpl" target=target_id in_dialog %}
{% javascript %}
    document.dispatchEvent(new Event("zotonic:passkey-recovery"));
{% endjavascript %}
