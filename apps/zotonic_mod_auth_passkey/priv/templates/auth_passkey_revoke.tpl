{% extends "base_simple.tpl" %}

{% block title %}{_ Revoke all passkeys _}{% endblock %}
{% block content %}
<main class="container">
    <h1>{_ Revoke all passkeys _}</h1>
    {% with m.rsc[q.id].id as target %}
        {% include "_passkey_revoke_form.tpl" %}
        {% lib "js/zotonic.passkey.js" %}
    {% endwith %}
</main>
{% endblock %}
