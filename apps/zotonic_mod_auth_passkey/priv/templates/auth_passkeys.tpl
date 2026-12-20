{% extends "base_simple.tpl" %}

{% block title %}{_ Manage passkeys _}{% endblock %}
{% block content %}
<main class="container">
    <p><a href="{% url sessions_user %}">&larr; {_ Sessions overview _}</a></p>
    <h1>{_ Passkeys _}</h1>
    {% if m.auth_passkey.can_manage %}
        {% include "_passkey_list.tpl" %}
        {% lib "js/zotonic.passkey.js" %}
    {% else %}
        <p>{_ Sign in with your password to manage passkeys for your own account. _}</p>
    {% endif %}
</main>
{% endblock %}
