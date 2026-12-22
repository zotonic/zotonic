<a id="{{ #manage }}" class="btn btn-default" href="{% url passkey_manage %}">{_ Manage passkeys _}</a>
{% wire id=#manage action={dialog_open title=_"Manage passkeys" template="_dialog_passkeys.tpl"} %}
{% lib "js/zotonic.passkey.js" %}
